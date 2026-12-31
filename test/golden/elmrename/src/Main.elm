module Main exposing (run, total)

import Dict
import Store exposing (Store, size)
import Store.Null as N


total : Store -> Int
total s =
    size s + Store.size s + N.size ()


shadowArg : Int -> Int
shadowArg size =
    size + 1


shadowLet : Store -> Int
shadowLet s =
    let
        size =
            7
    in
    size + total s


shadowCase : Maybe Int -> Int
shadowCase m =
    case m of
        Just size ->
            size

        Nothing ->
            0


shadowLambda : List Int -> List Int
shadowLambda =
    List.map (\size -> size + 1)


run : Int
run =
    total Store.empty + shadowArg 1 + shadowLet Store.empty + shadowCase Nothing + List.length (shadowLambda [])
