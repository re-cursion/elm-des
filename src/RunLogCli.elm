port module RunLogCli exposing (main)

{-| Headless exporter: `node tools/export-runlog.js <scenario> <seed> <duration>`.
Built with `elm make src/RunLogCli.elm --output=<tmp>.js`; not part of the browser demo.
-}

import Json.Decode as D
import RunLog
import Scenarios


port output : String -> Cmd msg


port failure : String -> Cmd msg


type alias Flags =
    { scenario : String, seed : Int, duration : Float }


scenarioByName : String -> Maybe String
scenarioByName name =
    case name of
        "single-worker" -> Just Scenarios.singleWorker
        "two-parallel" -> Just Scenarios.twoParallel
        "three-pipeline" -> Just Scenarios.threePipeline
        "belter-shipyard" -> Just Scenarios.belterShipyard
        "dockyard-allhands" -> Just Scenarios.dockyardAllHands
        "supermarket" -> Just Scenarios.supermarket
        "software-team" -> Just Scenarios.softwareTeam
        "emergency-dept" -> Just Scenarios.emergencyDept
        _ -> Nothing


main : Program Flags () ()
main =
    Platform.worker
        { init =
            \flags ->
                ( ()
                , case scenarioByName flags.scenario of
                    Nothing ->
                        failure ("unknown scenario: " ++ flags.scenario)

                    Just json ->
                        case RunLog.export { scenarioJson = json, seed = Just flags.seed, replica = Nothing, duration = flags.duration } of
                            Ok s ->
                                output s

                            Err e ->
                                failure e
                )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
