module Store exposing (Store, empty, get, save, size)

{-| A store, and a second one, so that a bare name is not an address.

`save` and `get` are declared here AND in `Store.Null`, so any id scheme
addressing a declaration by bare name collapses them.

-}

import Dict exposing (Dict)


{-| What the store holds.
-}
type alias Store =
    Dict String String


type Outcome
    = Saved
    | Rejected String


empty : Store
empty =
    Dict.empty


save : String -> String -> Store -> Store
save k v s =
    Dict.insert k v s


get : String -> Store -> Maybe String
get k s =
    Dict.get k s


size : Store -> Int
size s =
    Dict.size s
