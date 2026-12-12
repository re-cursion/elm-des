module TestStochasticMeeting exposing (suite)

{-| Confirms that stochastic (Python-faithful) mode with meeting grip produces
substantially larger throughput variance for the all-hands meeting variant than
clean mode, and that the spread grows with N — matching the Python USL study,
where high grip reproduces a progressive-strangle barrier (CV ~33% at N=50).
-}

import Expect
import Sweep
import Test exposing (Test, describe, test)


meetingVariant : Sweep.SweepVariant
meetingVariant =
    { label           = "All-hands"
    , dispatchTime    = 0
    , meetingEvery    = 500
    , meetingLen      = 50
    , commLockTime    = 0
    , gracefulMeeting = True
    }


cfgWith : Bool -> Float -> Sweep.SweepConfig
cfgWith stochastic grip =
    { arrivalRate    = 3.0
    , serviceTimeMu  = 3.4
    , serviceTimeSig = 0.3
    , holdingCap     = 60
    , maxWorkers     = 50
    , replicas       = 12
    , duration       = 2000
    , seed           = 42
    , variants       = [ meetingVariant ]
    , stochastic     = stochastic
    , meetingGrip    = grip
    }


cvAt : Bool -> Float -> Int -> Float
cvAt stochastic grip n =
    case Sweep.stepWorkerCount (cfgWith stochastic grip) n of
        pt :: _ ->
            100.0 * pt.throughput.stdDev / Basics.max 0.0001 pt.throughput.mean

        [] ->
            0.0


suite : Test
suite =
    describe "Stochastic meeting variance"
        [ test "high grip yields much larger variance than clean mode at N=50" <|
            \_ ->
                Expect.greaterThan (cvAt True 0.0 50 + 8.0) (cvAt True 0.85 50)
        , test "with high grip, variance grows from N=20 to N=50" <|
            \_ ->
                Expect.greaterThan (cvAt True 0.85 20) (cvAt True 0.85 50)
        ]
