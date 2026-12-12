module TestRunLog exposing (suite, meetingSuite)

import Expect
import Json.Decode as D
import RunLog
import Scenarios
import Test exposing (Test, describe, test)


exported : Int -> Result String String
exported seed =
    RunLog.export
        { scenarioJson = Scenarios.belterShipyard
        , seed = Just seed
        , replica = Just 0
        , duration = 300
        }


field : List String -> D.Decoder a -> String -> Result D.Error a
field path dec s =
    D.decodeString (D.at path dec) s


suite : Test
suite =
    describe "RunLog"
        [ test "header fields" <|
            \_ ->
                case exported 7 of
                    Err e ->
                        Expect.fail e

                    Ok s ->
                        Expect.equal
                            ( Ok "elm-des-runlog", Ok 1, Ok 7 )
                            ( field [ "format" ] D.string s
                            , field [ "version" ] D.int s
                            , field [ "run", "seed" ] D.int s
                            )
        , test "same seed gives identical log (determinism)" <|
            \_ -> Expect.equal (exported 11) (exported 11)
        , test "different seeds give different logs" <|
            \_ -> Expect.notEqual (exported 11) (exported 12)
        , test "events are in non-decreasing time order and non-empty" <|
            \_ ->
                case exported 5 |> Result.map (D.decodeString (D.field "events" (D.list (D.field "t" D.float)))) of
                    Ok (Ok ts) ->
                        Expect.all
                            [ \l -> Expect.equal False (List.isEmpty l)
                            , \l -> Expect.equal l (List.sort l)
                            ]
                            ts

                    _ ->
                        Expect.fail "could not decode events"
        , test "every event has a type" <|
            \_ ->
                case exported 5 |> Result.map (D.decodeString (D.field "events" (D.list (D.field "type" D.string)))) of
                    Ok (Ok types) ->
                        Expect.equal True (List.all (\t -> String.length t > 0) types)

                    _ ->
                        Expect.fail "could not decode event types"
        , test "embeds the scenario" <|
            \_ ->
                case exported 5 of
                    Ok s ->
                        Expect.equal (Ok "belter-shipyard") (field [ "scenario", "meta", "id" ] D.string s)

                    Err e ->
                        Expect.fail e
        ]


meetingTypes : Result String (List String)
meetingTypes =
    RunLog.export { scenarioJson = Scenarios.dockyardAllHands, seed = Just 3, replica = Nothing, duration = 3000 }
        |> Result.andThen
            (D.decodeString (D.field "events" (D.list (D.field "type" D.string)))
                >> Result.mapError D.errorToString
            )


meetingSuite : Test
meetingSuite =
    describe "RunLog dockyard all-hands"
        [ test "logs meeting-start, worker-halted and meeting-end" <|
            \_ ->
                case meetingTypes of
                    Ok types ->
                        Expect.all
                            [ \ts -> Expect.equal True (List.member "meeting-start" ts)
                            , \ts -> Expect.equal True (List.member "worker-halted" ts)
                            , \ts -> Expect.equal True (List.member "meeting-end" ts)
                            ]
                            types

                    Err e ->
                        Expect.fail e
        ]
