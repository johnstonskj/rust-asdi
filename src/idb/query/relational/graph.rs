#![cfg(feature = "graphviz")]
//!
//! TBD
//!

use crate::{error::Result, idb::query::relational::RelationalOp, Collection, ProgramCore};
use std::collections::HashMap;

// ------------------------------------------------------------------------------------------------
// Public Functions
// ------------------------------------------------------------------------------------------------

// TODO: (ISSUES/rust-asdi/13) Change current form from cluster-by-rule to cluster-by-strata
pub fn program_to_graphviz(program: &impl ProgramCore) -> String {
    format!(
        "digraph G {{\n{}\n}}\n",
        program
            .rules()
            .iter()
            .enumerate()
            .map(|(index, rule)| {
                let op = RelationalOp::compile_rule(rule).unwrap();
                to_graphviz_graph(&op, (index + 1) as u32, Some(rule.to_string()))
            })
            .collect::<Vec<String>>()
            .join("\n")
    )
}

pub fn relational_to_graphviz(v: &RelationalOp) -> Result<String> {
    Ok(to_graphviz_graph(v, 1, None))
}

// ------------------------------------------------------------------------------------------------
// Private Functions
// ------------------------------------------------------------------------------------------------

fn to_graphviz_graph(v: &RelationalOp, graph_index: u32, label: Option<String>) -> String {
    let (_, nodes, edges) = graphviz_one(v, 1 + (graph_index * 100));
    format!(
        "{}{}\n{}\n}}",
        if graph_index == 0 {
            "digraph G {{\n".to_string()
        } else {
            format!(
                "subgraph cluster_{} {{\n  color=gray;\n  label=\"{}\";\n\n",
                graph_index,
                match label {
                    None => format!("Rule {}", graph_index),
                    Some(label) => label,
                }
            )
        },
        nodes
            .into_iter()
            .map(|(_, (_, string))| string)
            .collect::<Vec<String>>()
            .join("\n"),
        edges
            .into_iter()
            .map(|(lhs, rhs)| format!("  node{} -> node{};", lhs, rhs))
            .collect::<Vec<String>>()
            .join("\n"),
    )
}

#[allow(clippy::type_complexity)]
fn graphviz_one(
    v: &RelationalOp,
    index: u32,
) -> (u32, HashMap<&RelationalOp, (u32, String)>, Vec<(u32, u32)>) {
    let mut node_map: HashMap<&RelationalOp, (u32, String)> = Default::default();
    let mut edge_vec: Vec<(u32, u32)> = Default::default();

    let next_index = match v {
        RelationalOp::Relation(op) => {
            if !node_map.contains_key(v) {
                node_map.insert(
                    v,
                    (
                        index,
                        if op.is_extensional.unwrap_or(false) {
                            format!(" node{}  [style=filled; label=\"{}\"];\n", index, op.source)
                        } else {
                            format!("  node{} [label=\"{}\"];", index, op.source)
                        },
                    ),
                );
            }
            index + 1
        }
        RelationalOp::Selection(op) => {
            let (next_index, nodes, edges) = graphviz_one(&op.source, index + 1);
            node_map.extend(nodes.into_iter());
            edge_vec.extend(edges.into_iter());
            if let Some((source_index, _)) = node_map.get(op.source.as_ref()) {
                edge_vec.push((index, *source_index));
            } else {
                unreachable!()
            }

            node_map.insert(
                v,
                (
                    index,
                    format!(
                        "  node{} [label=\"σ\\n[{}]\"];",
                        index,
                        op.criteria
                            .iter()
                            .map(|c| c.to_string())
                            .collect::<Vec<String>>()
                            .join(", "),
                    ),
                ),
            );
            next_index + 1
        }
        RelationalOp::Projection(op) => {
            let (next_index, nodes, edges) = graphviz_one(&op.source, index + 1);
            node_map.extend(nodes.into_iter());
            edge_vec.extend(edges.into_iter());
            if let Some((source_index, _)) = node_map.get(op.source.as_ref()) {
                edge_vec.push((index, *source_index));
            } else {
                unreachable!()
            }

            node_map.insert(
                v,
                (
                    index,
                    format!(
                        "  node{} [label=\"Π\\n[{}]\"];",
                        index,
                        op.attributes
                            .iter()
                            .map(|v| if let Some(label) = v.label() {
                                label.to_string()
                            } else if let Some(index) = v.index() {
                                index.to_string()
                            } else {
                                unreachable!()
                            })
                            .collect::<Vec<String>>()
                            .join(", "),
                    ),
                ),
            );
            next_index + 1
        }
        RelationalOp::Join(op) => {
            let (first_next_index, nodes, edges) = graphviz_one(&op.lhs, index + 1);
            node_map.extend(nodes.into_iter());
            edge_vec.extend(edges.into_iter());
            if let Some((source_index, _)) = node_map.get(op.lhs.as_ref()) {
                edge_vec.push((index, *source_index));
            } else {
                unreachable!()
            }

            let (next_index, nodes, edges) = graphviz_one(&op.rhs, first_next_index + 1);
            node_map.extend(nodes.into_iter());
            edge_vec.extend(edges.into_iter());
            if let Some((source_index, _)) = node_map.get(op.rhs.as_ref()) {
                edge_vec.push((index, *source_index));
            } else {
                unreachable!()
            }

            if op.is_natural() {
                node_map.insert(v, (index, format!("  node{} [label=\"⨝\"];", index,)));
            } else {
                node_map.insert(
                    v,
                    (
                        index,
                        format!(
                            "  node{} [label=\"⨝𝞱\\n[{}]\"];",
                            index,
                            op.criteria
                                .iter()
                                .map(|c| c.to_string())
                                .collect::<Vec<String>>()
                                .join(", "),
                        ),
                    ),
                );
            }
            next_index + 1
        }
        RelationalOp::SetOperation(op) => {
            let (first_next_index, nodes, edges) = graphviz_one(&op.lhs, index + 1);
            node_map.extend(nodes.into_iter());
            edge_vec.extend(edges.into_iter());
            if let Some((source_index, _)) = node_map.get(op.lhs.as_ref()) {
                edge_vec.push((index, *source_index));
            } else {
                unreachable!()
            }

            let (next_index, nodes, edges) = graphviz_one(&op.rhs, first_next_index + 1);
            node_map.extend(nodes.into_iter());
            edge_vec.extend(edges.into_iter());
            if let Some((source_index, _)) = node_map.get(op.rhs.as_ref()) {
                edge_vec.push((index, *source_index));
            } else {
                unreachable!()
            }

            node_map.insert(
                v,
                (index, format!("  node{} [label=\"{}\"];", index, op.op)),
            );

            next_index + 1
        }
        RelationalOp::Sink(op) => {
            let (next_index, nodes, edges) = graphviz_one(&op.source, index + 1);
            node_map.extend(nodes.into_iter());
            edge_vec.extend(edges.into_iter());
            if let Some((source_index, _)) = node_map.get(op.source.as_ref()) {
                edge_vec.push((index, *source_index));
            } else {
                unreachable!()
            }

            node_map.insert(
                v,
                (index, format!("  node{} [label=\"{}\"];", index, op.sink)),
            );
            next_index + 1
        }
    };
    (next_index, node_map, edge_vec)
}
