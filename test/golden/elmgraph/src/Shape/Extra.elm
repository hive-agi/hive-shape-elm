module Shape.Extra exposing (double, scale)


scale : Int -> Int
scale n =
    n * 2


double : Int -> Int
double =
    scale >> scale
