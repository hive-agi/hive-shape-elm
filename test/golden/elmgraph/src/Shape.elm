module Shape exposing
    ( Point, area
    , Msg(..), Opaque, hidden, make, norm, origin
    )

{-| Shapes.

@docs Point, area

-}


{-| A point.
-}
type alias Point =
    { x : Int, y : Int }


type Msg
    = Move Int Point
    | Stop


type Opaque
    = Opaque Int


origin : Point
origin =
    Point 0 0


area : Point -> Int
area p =
    p.x * p.y


norm : Point -> Int
norm p =
    abs p.x + abs p.y


make : Int -> Opaque
make =
    Opaque


hidden : Int
hidden =
    secret


secret : Int
secret =
    7
