module EventTime exposing
    ( EventTime(..)
    , eventTimeValue
    , eventTime2Int    -- kept for callers that need Int (scrubber, display)
    , addTimes
    , compareTimes
    )


type EventTime
    = EventTime Float


-- Exact Float value of the timestamp.
eventTimeValue : EventTime -> Float
eventTimeValue (EventTime t) =
    t


-- Rounded to the nearest Int (for scrubbers, display, and legacy callers).
eventTime2Int : EventTime -> Int
eventTime2Int (EventTime t) =
    round t


addTimes : EventTime -> EventTime -> EventTime
addTimes (EventTime a) (EventTime b) =
    EventTime (a + b)


compareTimes : EventTime -> EventTime -> Order
compareTimes (EventTime a) (EventTime b) =
    compare a b
