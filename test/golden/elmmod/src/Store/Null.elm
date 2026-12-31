module Store.Null exposing (Null, empty, get, save)

{-| A store that keeps nothing. Declares `save` and `get` a second time.
-}


type alias Null =
    ()


empty : Null
empty =
    ()


save : String -> String -> Null -> Null
save _ _ s =
    s


get : String -> Null -> Maybe String
get _ _ =
    Nothing
