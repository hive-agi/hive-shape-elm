module Store exposing (Store, empty, save, size)

{-| A store.
-}


type alias Store =
    List ( String, String )


empty : Store
empty =
    []


save : String -> String -> Store -> Store
save k v s =
    ( k, v ) :: s


size : Store -> Int
size s =
    List.length s


twice : Store -> Int
twice s =
    size s + size s
