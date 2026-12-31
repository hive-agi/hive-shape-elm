module Data.Open exposing (..)


type Tag
    = Hot
    | Cold Int


helper : Int -> Int
helper n =
    n + 1


max : Int -> Int
max n =
    n
