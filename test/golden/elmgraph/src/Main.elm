port module Main exposing (send, total)

import Data.Open exposing (..)
import Shape as S exposing (Msg(..), Point, area)
import Shape.Extra as S


port send : String -> Cmd msg


total : Int
total =
    area S.origin
        |> S.scale
        |> helper


applied : Int
applied =
    S.norm <| S.origin


composed : Point -> Int
composed =
    area >> S.scale >> (\n -> n)


handed : List Int
handed =
    List.map helper [ 1, 2 ]


shadowArg : Int -> Int
shadowArg area =
    area + 1


shadowLet : Int
shadowLet =
    let
        helper n =
            n
    in
    helper 1


shadowCase : Maybe Int -> Int
shadowCase m =
    case m of
        Just area ->
            area

        Nothing ->
            0


update : S.Msg -> Tag -> Int
update msg tag =
    case ( msg, tag ) of
        ( Move n _, Cold k ) ->
            n + k

        ( S.Stop, Hot ) ->
            0

        _ ->
            1


build : S.Msg
build =
    Move 1 (Point 1 2)


emoji : Int
emoji =
    String.length "😀" + area S.origin
