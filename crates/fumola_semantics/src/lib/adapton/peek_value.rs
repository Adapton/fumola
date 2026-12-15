use fumola_syntax::ast::{Id, Mut};
use fumola_syntax::shared::Share;

use crate::adapton::graphical::{
    Action, Align, Edge, EdgeHistoryItem, EdgeId, Event, EventHistoryItem, History, Node,
    NodeHistoryItem, NodeInfo, RepairOutcome, ThunkNode,
};
use crate::adapton::simple::{Cell, ThunkCell};
use crate::adapton::{MetaTime, Space, Time};
use crate::{Value, Value_, value::ThunkBody};
use im_rc::Vector;

pub trait PeekValue {
    fn into_value_(self) -> Value_;
}

impl PeekValue for Cell {
    fn into_value_(self) -> Value_ {
        match self {
            Cell::NonThunk(nt) => Value::Variant(Id::new("nonThunk".to_string()), Some(nt)).share(),
            Cell::Thunk(thunk_cell) => {
                let pv = thunk_cell.into_value_();
                Value::Variant(Id::new("thunk_".to_string()), Some(pv)).share()
            }
        }
    }
}

impl PeekValue for ThunkCell {
    fn into_value_(self) -> Value_ {
        Value::object_from(
            [
                ("body", self.body.into_value_()),
                ("space", self.space.into_value_()),
                ("result", self.result.into_value_()),
            ]
            .iter(),
        )
        .share()
    }
}

impl PeekValue for Node {
    fn into_value_(self) -> Value_ {
        match self {
            Node::NonThunk(nt) => Value::Variant(Id::new("nonThunk".to_string()), Some(nt)).share(),
            Node::Thunk(thunk_node) => {
                let pv = thunk_node.into_value_();
                Value::Variant(Id::new("thunk_".to_string()), Some(pv)).share()
            }
        }
    }
}

impl PeekValue for NodeInfo {
    fn into_value_(self) -> Value_ {
        Value::object_from(
            [
                ("node", self.node.into_value_()),
                ("nodeId", self.node_id.into_value_()),
                ("incomingEdges", self.incoming_edges.into_value_()),
                ("outgoingEdges", self.outgoing_edges.into_value_()),
            ]
            .iter(),
        )
        .share()
    }
}

impl<X: PeekValue, Y: PeekValue> PeekValue for (X, Y) {
    fn into_value_(self) -> Value_ {
        Value::Tuple(crate::tup!(self.0.into_value_(), self.1.into_value_())).share()
    }
}

impl<X: PeekValue, Y: PeekValue, Z: PeekValue> PeekValue for (X, Y, Z) {
    fn into_value_(self) -> Value_ {
        Value::Tuple(crate::tup!(
            self.0.into_value_(),
            self.1.into_value_(),
            self.2.into_value_()
        ))
        .share()
    }
}

impl PeekValue for MetaTime {
    fn into_value_(self) -> Value_ {
        Value::Nat(self.0.clone()).share()
    }
}

impl PeekValue for Edge {
    fn into_value_(self) -> Value_ {
        Value::object_from(
            [
                ("source", self.source.into_value_()),
                ("target", self.target.into_value_()),
                ("action", self.action.into_value_()),
                ("metaTimes", self.meta_times.into_value_()),
                ("status", self.status.into_value_()),
            ]
            .iter(),
        )
        .share()
    }
}

fn variant(tag: &str, payload: Value_) -> Value_ {
    Value::Variant(Id::new(tag.to_string()), Some(payload)).share()
}

fn unit_variant(tag: &str) -> Value_ {
    Value::Variant(Id::new(tag.to_string()), None).share()
}

impl PeekValue for Align {
    fn into_value_(self) -> Value_ {
        match self {
            Align::Aligned => unit_variant("aligned"),
            Align::Signaled => unit_variant("signaled"),
        }
    }
}

impl PeekValue for RepairOutcome {
    fn into_value_(self) -> Value_ {
        match self {
            RepairOutcome::Aligned => unit_variant("aligned"),
            RepairOutcome::Reevaluated => unit_variant("reevaluated"),
        }
    }
}

impl PeekValue for Action {
    fn into_value_(self) -> Value_ {
        match self {
            Action::Force(closed_exp, v) => variant(
                "force_",
                Value::Tuple(crate::tup![Value::Thunk(closed_exp).share(), v]).share(),
            ),
            Action::ForceBegin(closed_exp) => {
                variant("forceBegin", Value::Thunk(closed_exp).share())
            }
            Action::Put(v) => variant("put", v),
            Action::Get(v) => variant("get", v),
            // a projected get: the part it read, and the projection (adapton.fumola's `#getAt`)
            Action::GetAt(v, p) => variant("getAt", Value::Tuple(crate::tup![v, p]).share()),
        }
    }
}

impl PeekValue for Value_ {
    fn into_value_(self) -> Value_ {
        self
    }
}
impl PeekValue for ThunkNode {
    fn into_value_(self) -> Value_ {
        Value::object_from(
            [
                ("body", self.body.into_value_()),
                ("space", self.space.into_value_()),
                ("trace", self.trace.into_value_()),
                ("result", self.result.into_value_()),
            ]
            .iter(),
        )
        .share()
    }
}
impl PeekValue for Space {
    fn into_value_(self) -> Value_ {
        Value::AdaptonSpace(self).share()
    }
}
impl<T: PeekValue + Clone> PeekValue for Vector<T> {
    fn into_value_(self) -> Value_ {
        Value::Array(
            Mut::Const,
            self.iter().map(|x| x.clone().into_value_()).collect(),
        )
        .share()
    }
}
impl PeekValue for EdgeId {
    fn into_value_(self) -> Value_ {
        Value::Variant(
            Id::new("edgeId".to_owned()),
            Some(Value::Nat(self.0).share()),
        )
        .share()
    }
}
impl PeekValue for Time {
    fn into_value_(self) -> Value_ {
        Value::AdaptonTime(self).share()
    }
}

impl<T: PeekValue> PeekValue for Option<T> {
    fn into_value_(self) -> Value_ {
        match self {
            Some(v) => Value::Option(v.into_value_()),
            None => Value::Null,
        }
        .share()
    }
}

impl PeekValue for ThunkBody {
    fn into_value_(self) -> Value_ {
        Value::Thunk(self).share()
    }
}

impl PeekValue for EventHistoryItem {
    fn into_value_(self) -> Value_ {
        Value::object_from(
            [
                ("metaTime", self.meta_time.into_value_()),
                ("event", self.event.into_value_()),
            ]
            .iter(),
        )
        .share()
    }
}

impl PeekValue for Event {
    fn into_value_(self) -> Value_ {
        match self {
            Event::AddNode(v) => variant("addNode", v.into_value_()),
            Event::PokeNode(v) => variant("pokeNode", v.into_value_()),
            Event::AddEdge(edge_id) => variant("addEdge", edge_id.into_value_()),
            Event::UpdateEdge(edge_id) => variant("updateEdge", edge_id.into_value_()),
            Event::RemoveEdge(edge_id) => variant("removeEdge", edge_id.into_value_()),
            Event::ForceBegin(node_id, cache_hit) => variant(
                "forceBegin",
                (node_id.into_value_(), cache_hit.into_value_()).into_value_(),
            ),
            Event::ForceEnd(edge_id) => variant("forceEnd", edge_id.into_value_()),
            Event::SignalingBegin(node_id) => variant("signalingBegin", node_id.into_value_()),
            Event::SignalingEnd(node_id) => variant("signalingEnd", node_id.into_value_()),
            Event::EdgeSignaled(edge_id) => variant("edgeSignaled", edge_id.into_value_()),
            Event::RepairBegin(node_id) => variant("repairBegin", node_id.into_value_()),
            Event::RepairEnd(node_id, outcome) => variant(
                "repairEnd",
                (node_id.into_value_(), outcome.into_value_()).into_value_(),
            ),
            Event::EdgeAligned(edge_id) => variant("edgeAligned", edge_id.into_value_()),
            Event::TimeBegin(label) => variant("timeBegin", Value::Text(label.into()).share()),
            Event::TimeEnd(label, counts) => variant(
                "timeEnd",
                Value::Tuple(crate::tup![
                    Value::Text(label.into()).share(),
                    Value::Array(
                        fumola_syntax::ast::Mut::Const,
                        counts
                            .iter()
                            .map(|n| Value::Nat((*n).into()).share())
                            .collect(),
                    )
                    .share()
                ])
                .share(),
            ),
        }
    }
}

impl PeekValue for History {
    fn into_value_(self) -> Value_ {
        Value::object_from(
            [
                ("events", self.events.into_value_()),
                ("nodes", self.nodes.into_value_()),
                ("edges", self.edges.into_value_()),
            ]
            .iter(),
        )
        .share()
    }
}

impl PeekValue for NodeHistoryItem {
    fn into_value_(self) -> Value_ {
        Value::object_from(
            [
                ("metaTime", self.meta_time.into_value_()),
                ("nodeId", self.node_id.into_value_()),
                ("node", self.node.into_value_()),
            ]
            .iter(),
        )
        .share()
    }
}

impl PeekValue for EdgeHistoryItem {
    fn into_value_(self) -> Value_ {
        Value::object_from(
            [
                ("metaTime", self.meta_time.into_value_()),
                ("edgeId", self.edge_id.into_value_()),
                ("edge", self.edge.into_value_()),
            ]
            .iter(),
        )
        .share()
    }
}
