port module Main exposing (main)

import Elm.Parser
import Elm.Syntax.File as File
import Json.Encode as JE


port out : JE.Value -> Cmd msg


main : Program String () ()
main =
    Platform.worker
        { init = \src -> ( (), out (answer src) )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


answer : String -> JE.Value
answer src =
    case Elm.Parser.parseToFile src of
        Ok f ->
            JE.object [ ( "ok", File.encode f ) ]

        Err _ ->
            JE.object [ ( "error", JE.string "elm-syntax could not parse this source" ) ]
