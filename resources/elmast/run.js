// Runner for the elm-syntax helper.
//
//   node run.js <file.elm>    one JSON object out
//   node run.js --batch       file paths on stdin, one per line; one JSON
//                             object per path out, one per line, same order
//
// The write callback is load-bearing. stdout to a pipe is ASYNCHRONOUS in
// node, so `console.log(big); process.exit(0)` truncates the tail: measured
// on a 595-line Elm file, whose JSON came back cut mid-string. Exiting only
// once the write has drained is the whole fix, and the failure it prevents is
// silent, size-dependent corruption rather than an error.
const fs = require('fs');

function write(obj) {
  return new Promise((done) => process.stdout.write(JSON.stringify(obj) + "\n", done));
}

// elm-syntax counts columns in CODE POINTS; every reader of this tree slices
// strings in UTF-16 units. The two differ after a character outside the BMP
// (an emoji), so ranges on such a line are moved here, the one place that
// holds both the source and the tree. Any other source is left alone.
function utf16Columns(src, tree) {
  if (!/[\uD800-\uDBFF]/.test(src)) return tree;
  const lines = src.split("\n");
  const col = (l, c) => {
    const s = lines[l - 1];
    if (s === undefined || !/[\uD800-\uDBFF]/.test(s)) return c;
    return Array.from(s).slice(0, c - 1).join("").length + 1;
  };
  const walk = (x) => {
    if (Array.isArray(x)) return x.forEach(walk);
    if (x === null || typeof x !== 'object') return;
    for (const k of Object.keys(x)) {
      const v = x[k];
      if ((k === 'range' || k === 'open') && Array.isArray(v) && v.length === 4)
        x[k] = [v[0], col(v[0], v[1]), v[2], col(v[2], v[3])];
      else walk(v);
    }
  };
  walk(tree);
  return tree;
}

// One file's answer. A file that cannot be read, or that throws inside the
// parser, costs its own answer and never the batch.
function answer(path) {
  let src;
  try {
    src = fs.readFileSync(path, 'utf8');
  } catch (e) {
    return Promise.resolve({ error: "could not read " + path + ": " + e.message });
  }
  return new Promise((done) => {
    try {
      const { Elm } = require('./elmast.js');
      const app = Elm.Main.init({ flags: src });
      app.ports.out.subscribe((a) => done(utf16Columns(src, a)));
    } catch (e) {
      done({ error: "elm-syntax threw: " + e.message });
    }
  });
}

async function main() {
  const arg = process.argv[2];
  if (!arg) {
    await write({ error: "usage: node run.js <file.elm> | --batch" });
  } else if (arg === '--batch') {
    const paths = fs.readFileSync(0, 'utf8').split("\n").filter((p) => p.length > 0);
    for (const p of paths) await write(await answer(p));
  } else {
    await write(await answer(arg));
  }
  process.exit(0);
}

main();
