module Topology exposing
    ( Topology
    , empty
    , addEdge
    , addInputEdge
    , addOutputEdge
    , nodeInput
    , nodeInputs
    , nodeOutputs
    , queueConsumers
    )

import Dict exposing (Dict)
import Id exposing (NodeID(..), QueueID(..))


-- nodeInputs    : which queues a node may pull from (ordered; try first non-empty)
-- nodeOutputs   : which queues a node pushes finished jobs into
-- queueConsumers: which nodes pull from a given queue (inverse of nodeInputs)
type alias Topology =
    { nodeInputs     : Dict Int (List QueueID)
    , nodeOutputs    : Dict Int (List QueueID)
    , queueConsumers : Dict Int (List NodeID)
    }


empty : Topology
empty =
    { nodeInputs     = Dict.empty
    , nodeOutputs    = Dict.empty
    , queueConsumers = Dict.empty
    }


-- Wire one input queue to a node (appends; a node may have multiple input queues).
addInputEdge : { from : QueueID, to : NodeID } -> Topology -> Topology
addInputEdge { from, to } topo =
    let
        (NodeID nid) = to
        (QueueID qid) = from
    in
    { topo
        | nodeInputs =
            Dict.update nid
                (Just << (++) [ from ] << Maybe.withDefault [])
                topo.nodeInputs
        , queueConsumers =
            Dict.update qid
                (Just << (::) to << Maybe.withDefault [])
                topo.queueConsumers
    }


-- Wire one of a node's output queues: node → queue
addOutputEdge : { from : NodeID, to : QueueID } -> Topology -> Topology
addOutputEdge { from, to } topo =
    let
        (NodeID nid) = from
    in
    { topo
        | nodeOutputs =
            Dict.update nid
                (Just << (::) to << Maybe.withDefault [])
                topo.nodeOutputs
    }


-- Convenience: add an input edge (same as addInputEdge).
addEdge : { from : QueueID, to : NodeID } -> Topology -> Topology
addEdge =
    addInputEdge


-- All input queues for a node, in the order they were wired.
nodeInputs : NodeID -> Topology -> List QueueID
nodeInputs (NodeID nid) topo =
    Dict.get nid topo.nodeInputs |> Maybe.withDefault []


-- First input queue (backwards-compat helper for nodes expected to have exactly one).
nodeInput : NodeID -> Topology -> Maybe QueueID
nodeInput nid topo =
    List.head (nodeInputs nid topo)


nodeOutputs : NodeID -> Topology -> List QueueID
nodeOutputs (NodeID nid) topo =
    Dict.get nid topo.nodeOutputs |> Maybe.withDefault []


queueConsumers : QueueID -> Topology -> List NodeID
queueConsumers (QueueID qid) topo =
    Dict.get qid topo.queueConsumers |> Maybe.withDefault []
