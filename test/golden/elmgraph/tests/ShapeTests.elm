module ShapeTests exposing (fixture, suite)

import Expect
import Shape
import Test exposing (Test, describe, test)


fixture : Shape.Point
fixture =
    Shape.origin


suite : Test
suite =
    describe "Shape"
        [ test "area" (\_ -> Shape.area fixture |> Expect.equal 0)
        ]
