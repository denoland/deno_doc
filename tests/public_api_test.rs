// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

// Types in the public doc node structs must be nameable, and so
// constructible, outside of the crate.
#[test]
fn doc_node_types_are_nameable() {
  let _ = deno_doc::variable::VariableDef {
    ts_type: None,
    kind: deno_doc::variable::VarDeclKind::Const,
  };
  let _ = deno_doc::class::Accessibility::Public;
  let _ = deno_doc::class::MethodKind::Method;
}
