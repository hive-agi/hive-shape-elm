# hive-shape-elm

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape-elm.svg)](https://clojars.org/io.github.hive-agi/hive-shape-elm)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape-elm)](https://cljdoc.org/d/io.github.hive-agi/hive-shape-elm/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape-elm/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape-elm/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

The **Elm language tier** for [hive-shape](https://github.com/hive-agi/hive-shape): a form vocabulary
derived from `stil4m/elm-syntax`'s own type declarations, malli value objects,
and a renderer verified against `elm-format` as an oracle.

Registers into hive-shape's tier registry as the `hive.shape.elm` addon. A
consumer reaches Elm through hive-shape, never by naming this library.

    hive.shape.elm  ->  hive.shape  ->  hive.carto

## Install

```clojure
io.github.hive-agi/hive-shape-elm {:mvn/version "0.2.1"}
```

## What it does

| entry | answers |
|---|---|
| `render` / `render-file` | node -> Elm source |
| `parse` | Elm source -> node, byte-faithful |
| `extent` | a declaration's `{:start-line :end-line}`, read from the AST |
| `edit/*` | replace, replace-with, insert-after, delete, each `{:source ...}` |
| `verify` | the source, or a refusal |
| `imports` | `import` declarations, inserted in sorted position |
| `index` | modules, declarations and constructors; imports, calls, usage and tests as `:edges` |
| `refs` | every site of one declaration, resolved, each with its confidence |
| `check` | `elm-format --validate`, then `elm make`, in cost order |
| `pattern` | a snippet with `__holes`, for structural rewrite |

## How this tier differs from its siblings

Three tiers, three shapes, each decided by measuring the formatter first.

| | zig fmt | rustfmt | elm-format |
|---|---|---|---|
| aligns a run? | no | no | no |
| function of the source alone? | yes | **no** | yes |
| reads a config file? | no | yes, up the tree | no |
| ports needed | 1 | 3 | 2 |

Because elm-format takes no config and reads stdin, `verify` needs no
provenance in its answer, unlike the Rust tier where every answer must name
the oracle it measured under.

Two places this tier is **stronger** than the Zig and Rust ones:

- **`extent` is read from the AST**, not guessed by counting delimiters. Elm is
  indentation-significant and has no statement terminator, so there is nothing
  to count; elm-syntax reports each declaration's exact range. A line in a
  declaration's HEAD (doc comment, signature, name line) resolves to the whole
  span; a body line answers `:extent/body-line` with `:starts-line`, unless
  `:within? true` is passed.
- **`refs` and the call graph are resolved, not matched by name** (next
  section). A name inside a string or a comment is never a hit.

## What a name means: one resolution for `index` and `refs`

Elm has no overloading of user names, states its imports and keeps one module
per file, so a name can be resolved from the source. `calc/scope.clj` holds the
rules, each checked against `elm make` 0.19.3: local before imported (a local
that hides an own top-level name is a compile error), own before
imported; an alias replaces the module's name and may be shared by several
imports; a name two imports supply is an error, explicit or not; the default
imports always apply. Which FILE an import means is read off the `elm.json` that
owns the importing file, so two projects under one root keep their own `Main`.
What a package exposes is read from the compiler's `docs.json` in `ELM_HOME`;
nothing is downloaded.

**Nodes.** A module (`Store/*module*`, `Module`), a declaration (`Store/save`),
a constructor (`Store/Outcome.Saved`, `:parent "Outcome"`; `Function` when it
takes arguments, `Constant` when not).

**Edges.** All between two nodes of the answer:

| `:rel` | from | to |
|---|---|---|
| `:imports` | a module | a module under the root |
| `:calls` | a declaration | what it applies: the head of an application, the function side of a pipe, both sides of a composition, an operator, a constructor with arguments |
| `:usage` | a declaration | what it names otherwise: a function passed on, a constructor in a pattern, a type in an annotation |
| `:tests` | an elm-test `Test` value | each value outside the test directory it names |

There is **no `:inherits` and no `:defines-method`**: Elm has no subtypes and no
methods. Type class-like behaviour (`comparable`, `number`) is built in.

**Grades.**

| `:confidence` | meaning |
|---|---|
| 1.0 | the module's own declaration, or an import read through the `elm.json` that owns the file |
| 0.9 | the same, beside an `exposing (..)` of a module that could not be read (the compiler rejects the name if both expose it); or no `elm.json` owns the file and the module lies in the same source directory |
| 0.5 | no `elm.json` owns the file and one file under the root has that module name. In `refs` only: a name two imports supply, which does not compile |

A name that cannot be resolved has no edge. `:stats` counts every call site
once: `:calls-joined`, `:calls-external` (a package), `:calls-local` (a
parameter or a `let`), `:calls-no-name` (a record field, a lambda or the result
of another call), `:calls-unread-module`, `:calls-ambiguous`, `:calls-not-found`.

**`refs`** answers values, ports, types, constructors and operators. Beside the
resolved uses it lists the signature, the `exposing` entries and the module
comment's `@docs`, which a rename must change too. A module is refused
(`:refs/not-a-declaration`): its name is its file's path. carto's rename admits
identifiers only, so an operator is not renamed through it.

**Constructors are Elm's one kind of member.** `parse` lists them with
`:container`; read, replace, insert after and delete work on the constructor's
line or name. One named like a top-level declaration (`type Id = Id Int`) is
addressed as `Id.Id`. The only constructor of a type cannot be deleted
(`:edit/only-constructor`).

**A rewrite pattern is one declaration with `__holes`**, each standing for a
whole part: a name, a parameter, the body, the annotation. Bodies are source
text here, so an expression pattern is refused (`:pattern/not-a-declaration`)
rather than answered with no hits.

### Measured (2026-12-23, elm 0.19.3)

| | concourse `web/elm` | elm-ui 1.1.8 |
|---|---|---|
| files, lines | 176, 69,412 | 13, 11,487 |
| call sites, counted off the tree by a separate walk | 48,188 | 4,192 |
| joined / package / local / no name | 12,324 / 34,391 / 1,220 / 253 | 1,873 / 2,235 / 50 / 34 |
| unresolved names | 0 | 0 |
| 50 call edges drawn with seed 1223, each read against its target by the agent that wrote this, wrong | 0 | 0 |
| full index, seconds | 4.5 | 1.2 |
| peak heap of the JVM (35 MB before), beside 124 MB for node | 464 MB | 205 MB |

`dev/compiler_judge.clj` renames a definition alone and follows `elm make` from
error to error. On 55 declarations of the two code bases (elm-ui without
`Internal/Grid.elm`, which ships but does not compile) the compiler's sites
and callers were the ones `refs` and `index` give; `refs` had 4 more sites, all
`@docs` lines, which `elm make` does not check in an application.
`dev/measure.clj` holds the other numbers, `dev/carto_probe.clj` runs the tier
through hive-carto.


## The helper needs only node

`resources/elmast/elmast.js` is **committed**. It is portable JavaScript
compiled from `resources/elmast/src/Main.elm`, not a host-specific binary, so
the runtime dependency is `node` alone. `elm` is needed only to regenerate it:

    dev/build-helper.sh

The Elm program is thirty lines: `Elm.Parser.parseToFile` plus
`Elm.Syntax.File.encode`, which elm-syntax already ships. `run.js --batch` reads
a whole root in one node process. It also moves elm-syntax's columns, which
count code points, to the UTF-16 columns every splice uses; without that a site
to the right of an emoji is off by one. Everything else, declarations,
references, ids, extents, is a pure calculation in Clojure over that JSON.

## elm-format is usually not on PATH

It is normally installed per project under `node_modules/.bin`, so a bare PATH
lookup finds nothing on a machine where it is perfectly well installed. The
tier resolves it through `hive-shape.lang.toolchain`, which is shared by every
tier, in this order:

    *command*                                 a test binds it
    config.edn [:formatters :elm-format :binary]   the operator's answer
    HIVE_SHAPE_ELM_FORMAT                     the machine's answer
    the deriver                               this tier's own search
    PATH                                      the last resort

The configured answer is the one to prefer:

    mcp__hive__config set formatters.elm-format.binary /path/to/elm-format

The deriver searches upward from the working directory for
`node_modules/.bin/elm-format`, then the usual per-user npm locations.
`(elmformat/persist!)` writes a derived answer back into config.edn so the
next process is told rather than searching, and `(elmformat/resolution)`
reports which rung decided, which is what the `:elm-format/no-toolchain`
error quotes when it cannot run.

## The vocabulary is derived, never written

`resources/hive_shape_elm/node-tags.edn` is generated by parsing elm-syntax's
own `Elm/Syntax/*.elm` sources **with the elm-syntax helper**: the parser reads
the type declarations that define what it parses. 10 custom types, 67
constructors, of which `Declaration` has the 6 that are top-level forms.

    clojure -M:test:no-runner -e '(load-file "dev/derive_vocab.clj") (derive-vocab/-main)'

`vocab/uncovered-constructors` is the gate on that universe, and it is a real
assertion rather than a vacuous one precisely because the universe comes from
elm-syntax and not from the keys of the table it checks.

## Layout

    src/hive_shape_elm/
      port.clj              IAstSource | IFormatter
      schema.clj            the domain, as malli value objects
      vocab.clj             the derived node universe, as a value
      calc/                 pure: lines, ids, ast, form (parts <-> text),
                            constructor; and the resolution, in this order:
                            sites (names in one file), summary, scope (Elm's
                            lookup rules), project (which file an import
                            means), graph (every site linked), edges,
                            occurrences
      policy/               decisions: kind, oracle
      boundary/             I/O: elmast, elmformat, elmmake, packages (ELM_HOME)
      collect.clj           a root on disk -> its linked files
      render|parse|edit|imports|index|refs|rewrite.clj
      descriptor.clj        the tier, as data
      elm_init.clj          the IAddon adapter

Strictly downward. Nothing above `boundary` names a subprocess.

## Testing

    HIVE_SHAPE_ELM_FORMAT=... clojure -M:test

123 tests / 648 assertions. Golden + property + mutation (`hive-test`
`deftrifecta`) over the pure calculation layer, the oracle law, and
hive-shape's 35-law TCK at all three rungs with zero skips.

Tests marked `^:toolchain` shell out and report as passing-unmeasured when the
toolchain is absent, because a missing toolchain is not a failing tier.

## Measured against real Elm

`ref-elm-toolkit` + `ref-elm-land`, 174 files, 173 of which parse (one test
fixture is deliberately invalid Elm), 981 declarations:

    SRC FIDELITY   100.00%   173/173 files carry their own bytes
    ROUND TRIP     100.00%   173/173 files survive render . parse
    KIND KNOWN     100.00%   981/981 declarations map to a kind
    STRUCTURED      99.59%   977/981 declarations are form data
    PARTS RENDER   0 of 977 structured declarations render from parts to
                   something other than their source

    clojure -M:test:no-runner -e '(load-file "dev/parse_probe.clj") (parse-probe/-main "<root>" ...)'

The previous measurement, over a different corpus (`bookstore/website/src` +
`bookshelf/src`, 1853 declarations), was STRUCTURED 0%.

## Compile feedback

Two channels report the same compiler errors, and they do not overlap in what
they are for.

**In the answer to a write.** On `.elm`, carto's `write-form`, `insert-form` and
`delete-form` answer `:check` once the write lands. `check-module` with
`{:write-check? true :timeout-ms n}` compiles every module under the
`source-directories` of the nearest `elm.json` above the edited file, in one
`elm make --report=json` (default bound 30 s), so a module broken by an edit to
something it imports is reported too:

    :check {:measured? true :ok false
            :problems [{:file ".../src/Main.elm" :line 10 :column 5
                        :title "TYPE MISMATCH" :message "..."}]}

A failed compile reports and does not roll back, because a multi-step edit
passes through broken states. `:ok` and `:verified?` keep their meaning:
`:verified?` is the elm-format gate, not the compiler. A compile that could not
run answers `{:measured? false :reason ...}` with `:elm-json-absent`,
`:elm-absent` or `:timeout`, and the write still lands. A preview compiles
nothing; `check? false` skips the compile. The elm used is the project's
`node_modules/.bin/elm`, else `elm` on PATH; bind
`hive-shape-elm.boundary.elmmake/*command*` to override.

Problems are parsed by `hive-elm.report` when hive-elm is on the classpath;
otherwise the compiler's text is one `BUILD FAILED` problem.

**Pushed, for changes nobody asked about.** hive-elm's
`code elm watch start directory=<root> parent=<agent-id>` shouts each new
failure and each recovery on the hivemind and sixth-sense, which also covers an
edit a person makes in their own editor.

## Declarations as form data

`calc/form.clj` cuts a function, type alias, custom type or port into parts
and renders parts back in elm-format's layout:

| kind | parts |
|---|---|
| `:elm/fn` | `:name` `:arguments` `:body`, optional `:signature` `:documentation` |
| `:elm/type-alias` | `:name` `:generics` `:type-annotation`, optional `:documentation` |
| `:elm/custom-type` | `:name` `:generics` `:constructors [{:name :arguments}]`, optional `:documentation` |
| `:elm/port` | `:name` `:type-annotation` |

Patterns, type annotations and function bodies are **source text**, not an
expression model. A part can be replaced as a whole; nothing inside a body is
addressable.

`parse` sets `:structured? true` only when rendering a declaration's parts
reproduces its `:src` byte for byte. Otherwise the node carries no parts and
renders from `:src`. `:src` stays on every parsed node, so bytes are never
lost.

The 4 unstructured declarations on the corpus are custom types with a comment
between constructors (`= -- BASICS`). Comments are not parts.

A node with `:kind` and parts and no `:src` is form data that `:validate`
admits (`schema/Form`). hive-carto's `foreign-form/plan` renders it from the
parts: `:rendered? true`, and the result passes `elm-format --validate`.

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.

`resources/elmast/elmast.js` contains compiled Elm packages. Their licences are in
`resources/elmast/THIRD-PARTY-NOTICES.txt`.
