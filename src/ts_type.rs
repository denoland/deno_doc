// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

use crate::Location;
use crate::ParamDef;
use crate::display::SliceDisplayer;
use crate::display::display_computed;
use crate::display::display_method;
use crate::display::display_optional;
use crate::display::display_readonly;
use crate::interface::expr_to_name;
use crate::node::Symbol;
use crate::params::param_to_param_def;
use crate::params::pat_to_param_def;
use crate::params::prop_name_to_string;
use crate::params::ts_fn_param_to_param_def;
use crate::ts_type_param::TsTypeParamDef;
use crate::ts_type_param::maybe_type_param_decl_to_type_param_defs;
use crate::util::swc::get_location;
use crate::util::swc::is_false;
use crate::util::swc::js_doc_for_range;

use crate::function::FunctionDef;
use crate::js_doc::JsDoc;
use crate::node::DeclarationKind;
use crate::variable::VariableDef;
use deno_ast::SourceRangedForSpanned;
use deno_ast::swc::ast::*;
use deno_graph::symbols::EsModuleInfo;
use deno_graph::symbols::ExportDeclRef;
use deno_graph::symbols::SymbolNodeRef;
use deno_terminal::colors;
use serde::Deserialize;
use serde::Serialize;
use std::fmt::Display;
use std::fmt::Formatter;
use std::fmt::Result as FmtResult;

impl TsTypeDef {
  fn ts_lit_type(module_info: &EsModuleInfo, other: &TsLitType) -> Self {
    match &other.lit {
      TsLit::Number(num) => TsTypeDef::number_literal(num),
      TsLit::Str(str_) => TsTypeDef::string_literal(str_),
      TsLit::Tpl(tpl) => TsTypeDef::tpl_literal(
        tpl
          .types
          .iter()
          .map(|types| TsTypeDef::new(module_info, types))
          .collect::<Vec<_>>(),
        &tpl.quasis,
      ),
      TsLit::Bool(bool_) => TsTypeDef::bool_literal(bool_),
      TsLit::BigInt(bigint_) => TsTypeDef::bigint_literal(bigint_),
    }
  }

  fn ts_array_type(module_info: &EsModuleInfo, other: &TsArrayType) -> Self {
    let ts_type_def = TsTypeDef::new(module_info, &other.elem_type);

    TsTypeDef {
      kind: TsTypeDefKind::Array(Box::new(ts_type_def)),
      repr: String::new(),
    }
  }

  fn ts_tuple_type(module_info: &EsModuleInfo, other: &TsTupleType) -> Self {
    let type_defs = other
      .elem_types
      .iter()
      .map(|type_box| TsTypeDef::new(module_info, &type_box.ty))
      .collect::<Vec<_>>();

    TsTypeDef {
      kind: TsTypeDefKind::Tuple(type_defs),
      repr: String::new(),
    }
  }

  fn ts_union_or_intersection_type(
    module_info: &EsModuleInfo,
    other: &TsUnionOrIntersectionType,
  ) -> Self {
    use deno_ast::swc::ast::TsUnionOrIntersectionType::*;

    match other {
      TsUnionType(union_type) => {
        let types_union = union_type
          .types
          .iter()
          .map(|ts_type| TsTypeDef::new(module_info, ts_type))
          .collect::<Vec<_>>();

        TsTypeDef {
          kind: TsTypeDefKind::Union(types_union),
          repr: String::new(),
        }
      }
      TsIntersectionType(intersection_type) => {
        let types_intersection = intersection_type
          .types
          .iter()
          .map(|ts_type| TsTypeDef::new(module_info, ts_type))
          .collect::<Vec<_>>();

        TsTypeDef {
          kind: TsTypeDefKind::Intersection(types_intersection),
          repr: String::new(),
        }
      }
    }
  }

  fn ts_keyword_type(other: &TsKeywordType) -> Self {
    use deno_ast::swc::ast::TsKeywordTypeKind::*;

    let keyword_str = match other.kind {
      TsAnyKeyword => "any",
      TsUnknownKeyword => "unknown",
      TsNumberKeyword => "number",
      TsObjectKeyword => "object",
      TsBooleanKeyword => "boolean",
      TsBigIntKeyword => "bigint",
      TsStringKeyword => "string",
      TsSymbolKeyword => "symbol",
      TsVoidKeyword => "void",
      TsUndefinedKeyword => "undefined",
      TsNullKeyword => "null",
      TsNeverKeyword => "never",
      TsIntrinsicKeyword => "intrinsic",
    };

    TsTypeDef::keyword(keyword_str)
  }

  fn ts_type_operator(
    module_info: &EsModuleInfo,
    other: &TsTypeOperator,
  ) -> Self {
    let ts_type = TsTypeDef::new(module_info, &other.type_ann);
    let type_operator_def = TsTypeOperatorDef {
      operator: other.op.as_str().to_string(),
      ts_type,
    };

    TsTypeDef {
      kind: TsTypeDefKind::TypeOperator(Box::new(type_operator_def)),
      repr: String::new(),
    }
  }

  fn ts_parenthesized_type(
    module_info: &EsModuleInfo,
    other: &TsParenthesizedType,
  ) -> Self {
    let ts_type = TsTypeDef::new(module_info, &other.type_ann);

    TsTypeDef {
      kind: TsTypeDefKind::Parenthesized(Box::new(ts_type)),
      repr: String::new(),
    }
  }

  fn ts_rest_type(module_info: &EsModuleInfo, other: &TsRestType) -> Self {
    let ts_type = TsTypeDef::new(module_info, &other.type_ann);

    TsTypeDef {
      kind: TsTypeDefKind::Rest(Box::new(ts_type)),
      repr: String::new(),
    }
  }

  fn ts_optional_type(
    module_info: &EsModuleInfo,
    other: &TsOptionalType,
  ) -> Self {
    let ts_type = TsTypeDef::new(module_info, &other.type_ann);

    TsTypeDef {
      kind: TsTypeDefKind::Optional(Box::new(ts_type)),
      repr: String::new(),
    }
  }

  fn ts_this_type(_other: &TsThisType) -> Self {
    TsTypeDef {
      repr: "this".to_string(),
      kind: TsTypeDefKind::This,
    }
  }

  fn ts_type_predicate(
    module_info: &EsModuleInfo,
    other: &TsTypePredicate,
  ) -> Self {
    let pred = TsTypePredicateDef {
      asserts: other.asserts,
      param: (&other.param_name).into(),
      r#type: other
        .type_ann
        .as_ref()
        .map(|t| Box::new(TsTypeDef::new(module_info, &t.type_ann))),
    };
    let mut repr_parts = Vec::new();
    if pred.asserts {
      repr_parts.push("asserts".to_string());
    }
    repr_parts.push(match &pred.param {
      ThisOrIdent::This => "this".to_string(),
      ThisOrIdent::Identifier { name } => name.clone(),
    });
    if let Some(ty) = &pred.r#type {
      repr_parts.push("is".to_string());
      repr_parts.push(ty.repr.clone());
    }
    TsTypeDef {
      repr: repr_parts.join(" "),
      kind: TsTypeDefKind::TypePredicate(pred),
    }
  }

  fn ts_type_query(other: &TsTypeQuery) -> Self {
    use deno_ast::swc::ast::TsTypeQueryExpr::*;

    let type_name = match &other.expr_name {
      TsEntityName(entity_name) => ts_entity_name_to_name(entity_name),
      Import(import_type) => {
        import_type.arg.value.to_string_lossy().into_owned()
      }
    };

    TsTypeDef {
      repr: type_name.to_string(),
      kind: TsTypeDefKind::TypeQuery(type_name),
    }
  }

  fn ts_type_ref(module_info: &EsModuleInfo, other: &TsTypeRef) -> Self {
    let type_name = ts_entity_name_to_name(&other.type_name);

    let type_params = if let Some(type_params_inst) = &other.type_params {
      let ts_type_defs = type_params_inst
        .params
        .iter()
        .map(|ts_type| TsTypeDef::new(module_info, ts_type))
        .collect::<Box<[_]>>();

      Some(ts_type_defs)
    } else {
      None
    };

    let root_ident = ts_entity_name_root_ident(&other.type_name);
    let resolution = resolve_type_ref(module_info, root_ident);

    TsTypeDef {
      repr: type_name.clone(),
      kind: TsTypeDefKind::TypeRef(TsTypeRefDef {
        type_params,
        type_name,
        resolution,
      }),
    }
  }

  pub fn ts_expr_with_type_args(
    module_info: &EsModuleInfo,
    other: &TsExprWithTypeArgs,
  ) -> Self {
    // `expr_to_name` formats member expressions as computed keys
    // (`[Symbol.iterator]`); heritage clauses like
    // `implements ns.Interface` are plain qualified names instead.
    fn expr_to_qualified_name(
      expr: &deno_ast::swc::ast::Expr,
    ) -> Option<String> {
      use deno_ast::swc::ast::Expr;
      use deno_ast::swc::ast::MemberProp;

      match expr {
        Expr::Ident(ident) => Some(ident.sym.to_string()),
        Expr::Member(member_expr) => {
          let left = expr_to_qualified_name(&member_expr.obj)?;
          let MemberProp::Ident(ident) = &member_expr.prop else {
            return None;
          };
          Some(format!("{left}.{}", ident.sym))
        }
        _ => None,
      }
    }

    let type_name = expr_to_qualified_name(&other.expr)
      .unwrap_or_else(|| expr_to_name(&other.expr));

    let type_params = if let Some(type_params_inst) = &other.type_args {
      let ts_type_defs = type_params_inst
        .params
        .iter()
        .map(|ts_type| TsTypeDef::new(module_info, ts_type))
        .collect::<Box<[_]>>();

      Some(ts_type_defs)
    } else {
      None
    };

    let resolution = expr_root_ident(&other.expr)
      .and_then(|i| resolve_type_ref(module_info, i));

    TsTypeDef {
      repr: type_name.clone(),
      kind: TsTypeDefKind::TypeRef(TsTypeRefDef {
        type_params,
        type_name,
        resolution,
      }),
    }
  }

  fn ts_indexed_access_type(
    module_info: &EsModuleInfo,
    other: &TsIndexedAccessType,
  ) -> Self {
    let indexed_access_def = TsIndexedAccessDef {
      readonly: other.readonly,
      obj_type: Box::new(TsTypeDef::new(module_info, &other.obj_type)),
      index_type: Box::new(TsTypeDef::new(module_info, &other.index_type)),
    };

    TsTypeDef {
      kind: TsTypeDefKind::IndexedAccess(indexed_access_def),
      repr: String::new(),
    }
  }

  fn ts_mapped_type(module_info: &EsModuleInfo, other: &TsMappedType) -> Self {
    let mapped_type_def = TsMappedTypeDef {
      readonly: other.readonly,
      type_param: Box::new(TsTypeParamDef::new(module_info, &other.type_param)),
      name_type: other
        .name_type
        .as_ref()
        .map(|nt| Box::new(TsTypeDef::new(module_info, nt))),
      optional: other.optional,
      ts_type: other
        .type_ann
        .as_ref()
        .map(|a| Box::new(TsTypeDef::new(module_info, a))),
    };

    TsTypeDef {
      kind: TsTypeDefKind::Mapped(mapped_type_def),
      repr: String::new(),
    }
  }

  fn ts_type_lit(module_info: &EsModuleInfo, other: &TsTypeLit) -> Self {
    let mut constructors = vec![];
    let mut methods = vec![];
    let mut properties = vec![];
    let mut call_signatures = vec![];
    let mut index_signatures = vec![];

    for type_element in &other.members {
      use deno_ast::swc::ast::TsTypeElement::*;

      match &type_element {
        TsMethodSignature(ts_method_sig) => {
          let js_doc = js_doc_for_range(module_info, &ts_method_sig.range())
            .unwrap_or_default();
          let params = ts_method_sig
            .params
            .iter()
            .map(|param| ts_fn_param_to_param_def(module_info, param))
            .collect::<Vec<_>>();

          let maybe_return_type = ts_method_sig
            .type_ann
            .as_ref()
            .map(|rt| TsTypeDef::new(module_info, &rt.type_ann));

          let type_params = maybe_type_param_decl_to_type_param_defs(
            module_info,
            ts_method_sig.type_params.as_deref(),
          );
          let name = expr_to_name(&ts_method_sig.key);
          let location = get_location(module_info, ts_method_sig.start());
          let method_def = MethodDef {
            name,
            js_doc,
            kind: MethodKind::Method,
            location,
            params,
            computed: ts_method_sig.computed,
            optional: ts_method_sig.optional,
            return_type: maybe_return_type,
            type_params,
          };
          methods.push(method_def);
        }
        TsGetterSignature(ts_getter_sig) => {
          let js_doc = js_doc_for_range(module_info, &ts_getter_sig.range())
            .unwrap_or_default();
          let maybe_return_type = ts_getter_sig
            .type_ann
            .as_ref()
            .map(|rt| TsTypeDef::new(module_info, &rt.type_ann));

          let name = expr_to_name(&ts_getter_sig.key);
          let location = get_location(module_info, ts_getter_sig.start());
          let method_def = MethodDef {
            name,
            js_doc,
            kind: MethodKind::Getter,
            location,
            params: vec![],
            computed: ts_getter_sig.computed,
            optional: false,
            return_type: maybe_return_type,
            type_params: Box::new([]),
          };
          methods.push(method_def);
        }
        TsSetterSignature(ts_setter_sig) => {
          let js_doc = js_doc_for_range(module_info, &ts_setter_sig.range())
            .unwrap_or_default();
          let name = expr_to_name(&ts_setter_sig.key);

          let params =
            vec![ts_fn_param_to_param_def(module_info, &ts_setter_sig.param)];

          let location = get_location(module_info, ts_setter_sig.start());
          let method_def = MethodDef {
            name,
            js_doc,
            kind: MethodKind::Setter,
            location,
            params,
            computed: ts_setter_sig.computed,
            optional: false,
            return_type: None,
            type_params: Box::new([]),
          };
          methods.push(method_def);
        }
        TsPropertySignature(ts_prop_sig) => {
          let js_doc = js_doc_for_range(module_info, &ts_prop_sig.range())
            .unwrap_or_default();
          let name = expr_to_name(&ts_prop_sig.key);

          let ts_type = ts_prop_sig
            .type_ann
            .as_ref()
            .map(|rt| TsTypeDef::new(module_info, &rt.type_ann));

          let type_params =
            maybe_type_param_decl_to_type_param_defs(module_info, None);
          let location = get_location(module_info, ts_prop_sig.start());
          let prop_def = PropertyDef {
            name,
            js_doc,
            location,
            params: vec![],
            ts_type,
            readonly: ts_prop_sig.readonly,
            computed: ts_prop_sig.computed,
            optional: ts_prop_sig.optional,
            type_params,
          };
          properties.push(prop_def);
        }
        TsCallSignatureDecl(ts_call_sig) => {
          let js_doc = js_doc_for_range(module_info, &ts_call_sig.range())
            .unwrap_or_default();
          let params = ts_call_sig
            .params
            .iter()
            .map(|param| ts_fn_param_to_param_def(module_info, param))
            .collect();

          let ts_type = ts_call_sig
            .type_ann
            .as_ref()
            .map(|rt| TsTypeDef::new(module_info, &rt.type_ann));

          let type_params = maybe_type_param_decl_to_type_param_defs(
            module_info,
            ts_call_sig.type_params.as_deref(),
          );

          let location = get_location(module_info, ts_call_sig.start());
          let call_sig_def = CallSignatureDef {
            js_doc,
            location,
            params,
            ts_type,
            type_params,
          };
          call_signatures.push(call_sig_def);
        }
        TsIndexSignature(ts_index_sig) => {
          let js_doc = js_doc_for_range(module_info, &ts_index_sig.range())
            .unwrap_or_default();
          let params = ts_index_sig
            .params
            .iter()
            .map(|param| ts_fn_param_to_param_def(module_info, param))
            .collect();

          let ts_type = ts_index_sig
            .type_ann
            .as_ref()
            .map(|rt| TsTypeDef::new(module_info, &rt.type_ann));

          let location = get_location(module_info, ts_index_sig.start());
          let index_sig_def = IndexSignatureDef {
            js_doc,
            location,
            readonly: ts_index_sig.readonly,
            params,
            ts_type,
          };
          index_signatures.push(index_sig_def);
        }
        TsConstructSignatureDecl(ts_construct_sig) => {
          let js_doc = js_doc_for_range(module_info, &ts_construct_sig.range())
            .unwrap_or_default();
          let params = ts_construct_sig
            .params
            .iter()
            .map(|param| ts_fn_param_to_param_def(module_info, param))
            .collect();

          let type_params = maybe_type_param_decl_to_type_param_defs(
            module_info,
            ts_construct_sig.type_params.as_deref(),
          );

          let maybe_return_type = ts_construct_sig
            .type_ann
            .as_ref()
            .map(|rt| TsTypeDef::new(module_info, &rt.type_ann));

          let location = get_location(module_info, ts_construct_sig.start());
          let construct_sig_def = ConstructorDef {
            js_doc,
            location,
            params,
            return_type: maybe_return_type,
            type_params,
          };

          constructors.push(construct_sig_def);
        }
      }
    }

    let type_literal = TsTypeLiteralDef {
      constructors,
      methods,
      properties,
      call_signatures,
      index_signatures,
    };

    TsTypeDef {
      kind: TsTypeDefKind::TypeLiteral(type_literal),
      repr: String::new(),
    }
  }

  fn ts_conditional_type(
    module_info: &EsModuleInfo,
    other: &TsConditionalType,
  ) -> Self {
    let conditional_type_def = TsConditionalDef {
      check_type: Box::new(TsTypeDef::new(module_info, &other.check_type)),
      extends_type: Box::new(TsTypeDef::new(module_info, &other.extends_type)),
      true_type: Box::new(TsTypeDef::new(module_info, &other.true_type)),
      false_type: Box::new(TsTypeDef::new(module_info, &other.false_type)),
    };

    TsTypeDef {
      kind: TsTypeDefKind::Conditional(conditional_type_def),
      repr: String::new(),
    }
  }

  fn ts_infer_type(module_info: &EsModuleInfo, other: &TsInferType) -> Self {
    let infer = TsInferDef {
      type_param: Box::new(TsTypeParamDef::new(module_info, &other.type_param)),
    };

    TsTypeDef {
      kind: TsTypeDefKind::Infer(infer),
      repr: String::new(),
    }
  }

  fn ts_import_type(module_info: &EsModuleInfo, other: &TsImportType) -> Self {
    let type_params = if let Some(type_params_inst) = &other.type_args {
      let ts_type_defs = type_params_inst
        .params
        .iter()
        .map(|param| TsTypeDef::new(module_info, param))
        .collect::<Vec<_>>();

      Some(ts_type_defs)
    } else {
      None
    };

    let import_type_def = TsImportTypeDef {
      specifier: other.arg.value.to_string_lossy().into_owned(),
      qualifier: other.qualifier.as_ref().map(ts_entity_name_to_name),
      type_params,
    };

    TsTypeDef {
      kind: TsTypeDefKind::ImportType(import_type_def),
      repr: String::new(),
    }
  }

  fn ts_fn_or_constructor_type(
    module_info: &EsModuleInfo,
    other: &TsFnOrConstructorType,
  ) -> Self {
    use deno_ast::swc::ast::TsFnOrConstructorType::*;

    let fn_def = match other {
      TsFnType(ts_fn_type) => {
        let params = ts_fn_type
          .params
          .iter()
          .map(|param| ts_fn_param_to_param_def(module_info, param))
          .collect();

        let type_params = maybe_type_param_decl_to_type_param_defs(
          module_info,
          ts_fn_type.type_params.as_deref(),
        );

        TsFnOrConstructorDef {
          constructor: false,
          ts_type: TsTypeDef::new(module_info, &ts_fn_type.type_ann.type_ann),
          params,
          type_params,
        }
      }
      TsConstructorType(ctor_type) => {
        let params = ctor_type
          .params
          .iter()
          .map(|param| ts_fn_param_to_param_def(module_info, param))
          .collect();

        let type_params = maybe_type_param_decl_to_type_param_defs(
          module_info,
          ctor_type.type_params.as_deref(),
        );
        TsFnOrConstructorDef {
          constructor: true,
          ts_type: TsTypeDef::new(module_info, &ctor_type.type_ann.type_ann),
          params,
          type_params,
        }
      }
    };

    TsTypeDef {
      kind: TsTypeDefKind::FnOrConstructor(Box::new(fn_def)),
      repr: String::new(),
    }
  }

  pub fn new(module_info: &EsModuleInfo, other: &TsType) -> Self {
    use deno_ast::swc::ast::TsType::*;

    match other {
      TsKeywordType(keyword_type) => TsTypeDef::ts_keyword_type(keyword_type),
      TsThisType(this_type) => TsTypeDef::ts_this_type(this_type),
      TsFnOrConstructorType(fn_or_con_type) => {
        TsTypeDef::ts_fn_or_constructor_type(module_info, fn_or_con_type)
      }
      TsTypeRef(type_ref) => TsTypeDef::ts_type_ref(module_info, type_ref),
      TsTypeQuery(type_query) => TsTypeDef::ts_type_query(type_query),
      TsTypeLit(type_literal) => {
        TsTypeDef::ts_type_lit(module_info, type_literal)
      }
      TsArrayType(array_type) => {
        TsTypeDef::ts_array_type(module_info, array_type)
      }
      TsTupleType(tuple_type) => {
        TsTypeDef::ts_tuple_type(module_info, tuple_type)
      }
      TsOptionalType(optional_type) => {
        TsTypeDef::ts_optional_type(module_info, optional_type)
      }
      TsRestType(rest_type) => TsTypeDef::ts_rest_type(module_info, rest_type),
      TsUnionOrIntersectionType(union_or_inter) => {
        TsTypeDef::ts_union_or_intersection_type(module_info, union_or_inter)
      }
      TsConditionalType(conditional_type) => {
        TsTypeDef::ts_conditional_type(module_info, conditional_type)
      }
      TsInferType(infer_type) => {
        TsTypeDef::ts_infer_type(module_info, infer_type)
      }
      TsParenthesizedType(paren_type) => {
        TsTypeDef::ts_parenthesized_type(module_info, paren_type)
      }
      TsTypeOperator(type_op_type) => {
        TsTypeDef::ts_type_operator(module_info, type_op_type)
      }
      TsIndexedAccessType(indexed_access_type) => {
        TsTypeDef::ts_indexed_access_type(module_info, indexed_access_type)
      }
      TsMappedType(mapped_type) => {
        TsTypeDef::ts_mapped_type(module_info, mapped_type)
      }
      TsLitType(lit_type) => TsTypeDef::ts_lit_type(module_info, lit_type),
      TsTypePredicate(type_predicate_type) => {
        TsTypeDef::ts_type_predicate(module_info, type_predicate_type)
      }
      TsImportType(import_type) => {
        TsTypeDef::ts_import_type(module_info, import_type)
      }
    }
  }
}

fn ts_entity_name_to_name(entity_name: &TsEntityName) -> String {
  use deno_ast::swc::ast::TsEntityName::*;

  match entity_name {
    Ident(ident) => ident.sym.to_string(),
    TsQualifiedName(ts_qualified_name) => {
      let left = ts_entity_name_to_name(&ts_qualified_name.left);
      let right = ts_qualified_name.right.sym.to_string();
      format!("{}.{}", left, right)
    }
  }
}

fn ts_entity_name_root_ident(entity_name: &TsEntityName) -> &Ident {
  match entity_name {
    TsEntityName::Ident(ident) => ident,
    TsEntityName::TsQualifiedName(ts_qualified_name) => {
      ts_entity_name_root_ident(&ts_qualified_name.left)
    }
  }
}

fn expr_root_ident(expr: &Expr) -> Option<&Ident> {
  match expr {
    Expr::Ident(ident) => Some(ident),
    Expr::Member(member_expr) => expr_root_ident(&member_expr.obj),
    _ => None,
  }
}

fn resolve_type_ref(
  module_info: &EsModuleInfo,
  ident: &Ident,
) -> Option<TypeRefResolution> {
  if let Some(symbol) = module_info.symbol_from_swc(&ident.to_id()) {
    if let Some(file_dep) = symbol.file_dep() {
      Some(TypeRefResolution::Import {
        specifier: file_dep.specifier.clone(),
        name: file_dep.name.maybe_name().map(|s| s.to_string()),
      })
    } else {
      Some(TypeRefResolution::Local)
    }
  } else if ident.ctxt != module_info.source().unresolved_context() {
    // The identifier has a resolved syntax context but is not a module-level
    // symbol — it's a type parameter or other locally-scoped binding.
    let origin = find_type_param_origin(module_info, &ident.to_id());
    Some(TypeRefResolution::TypeParam {
      declaring_name: origin.as_ref().map(|o| o.0.clone()),
      declaring_kind: origin.as_ref().map(|o| o.1.clone()),
    })
  } else if crate::js_doc::is_js_doc_type_alias(module_info, &ident.sym) {
    // A JSDoc `@typedef` or `@callback`, which declares a type alias in
    // JavaScript but no symbol in the module.
    Some(TypeRefResolution::Local)
  } else {
    // Unresolved identifier — a global type (Promise, Array, etc.)
    // or truly unresolvable.
    None
  }
}

/// Walks the module AST to find which declaration owns a type parameter.
fn find_type_param_origin(
  module_info: &EsModuleInfo,
  target_id: &Id,
) -> Option<(String, TypeParamDeclaringKind)> {
  use deno_ast::ModuleItemRef;

  let program = module_info.source().program_ref();

  for item in program.body() {
    match item {
      ModuleItemRef::ModuleDecl(ModuleDecl::ExportDecl(export)) => {
        if let Some(origin) = find_type_param_in_decl(&export.decl, target_id) {
          return Some(origin);
        }
      }
      ModuleItemRef::Stmt(Stmt::Decl(decl)) => {
        if let Some(origin) = find_type_param_in_decl(decl, target_id) {
          return Some(origin);
        }
      }
      ModuleItemRef::ModuleDecl(ModuleDecl::ExportDefaultDecl(export)) => {
        match &export.decl {
          DefaultDecl::Class(class_expr) => {
            if let Some(origin) = find_type_param_in_class(
              &class_expr.class,
              class_expr
                .ident
                .as_ref()
                .map(|i| i.sym.as_ref())
                .unwrap_or("default"),
              target_id,
            ) {
              return Some(origin);
            }
          }
          DefaultDecl::Fn(fn_expr) => {
            if has_type_param(&fn_expr.function.type_params, target_id) {
              let name = fn_expr
                .ident
                .as_ref()
                .map(|i| i.sym.to_string())
                .unwrap_or_else(|| "default".to_string());
              return Some((name, TypeParamDeclaringKind::Function));
            }
          }
          DefaultDecl::TsInterfaceDecl(iface) => {
            if let Some(origin) = find_type_param_in_interface(iface, target_id)
            {
              return Some(origin);
            }
          }
        }
      }
      _ => {}
    }
  }

  None
}

fn find_type_param_in_decl(
  decl: &Decl,
  target_id: &Id,
) -> Option<(String, TypeParamDeclaringKind)> {
  match decl {
    Decl::Class(class_decl) => find_type_param_in_class(
      &class_decl.class,
      class_decl.ident.sym.as_ref(),
      target_id,
    ),
    Decl::Fn(fn_decl) => {
      if has_type_param(&fn_decl.function.type_params, target_id) {
        Some((
          fn_decl.ident.sym.to_string(),
          TypeParamDeclaringKind::Function,
        ))
      } else {
        None
      }
    }
    Decl::TsInterface(iface) => find_type_param_in_interface(iface, target_id),
    Decl::TsTypeAlias(alias) => {
      if has_type_param(&alias.type_params, target_id) {
        Some((alias.id.sym.to_string(), TypeParamDeclaringKind::TypeAlias))
      } else {
        None
      }
    }
    Decl::TsModule(ts_module) => {
      // Check declarations inside namespaces
      if let Some(TsNamespaceBody::TsModuleBlock(block)) = &ts_module.body {
        for item in &block.body {
          let inner_decl = match item {
            ModuleItem::ModuleDecl(ModuleDecl::ExportDecl(export)) => {
              Some(&export.decl)
            }
            ModuleItem::Stmt(Stmt::Decl(decl)) => Some(decl),
            _ => None,
          };
          if let Some(origin) = inner_decl.and_then(|inner_decl| {
            find_type_param_in_decl(inner_decl, target_id)
          }) {
            return Some(origin);
          }
        }
      }
      None
    }
    _ => None,
  }
}

fn find_type_param_in_class(
  class: &Class,
  class_name: &str,
  target_id: &Id,
) -> Option<(String, TypeParamDeclaringKind)> {
  if has_type_param(&class.type_params, target_id) {
    return Some((class_name.to_string(), TypeParamDeclaringKind::Class));
  }

  // Check method type params
  for member in &class.body {
    if let ClassMember::Method(method) = member
      && has_type_param(&method.function.type_params, target_id)
    {
      let method_name = simple_prop_name(&method.key);
      return Some((method_name, TypeParamDeclaringKind::Method));
    }
  }

  None
}

fn find_type_param_in_interface(
  iface: &TsInterfaceDecl,
  target_id: &Id,
) -> Option<(String, TypeParamDeclaringKind)> {
  if has_type_param(&iface.type_params, target_id) {
    return Some((iface.id.sym.to_string(), TypeParamDeclaringKind::Interface));
  }

  // Check method type params
  for member in &iface.body.body {
    match member {
      TsTypeElement::TsMethodSignature(method) => {
        if has_type_param(&method.type_params, target_id) {
          let method_name = simple_expr_name(&method.key);
          return Some((method_name, TypeParamDeclaringKind::Method));
        }
      }
      TsTypeElement::TsConstructSignatureDecl(ctor) => {
        if has_type_param(&ctor.type_params, target_id) {
          return Some(("new".to_string(), TypeParamDeclaringKind::Method));
        }
      }
      TsTypeElement::TsCallSignatureDecl(call) => {
        if has_type_param(&call.type_params, target_id) {
          return Some(("call".to_string(), TypeParamDeclaringKind::Method));
        }
      }
      _ => {}
    }
  }

  None
}

fn simple_prop_name(prop_name: &PropName) -> String {
  match prop_name {
    PropName::Ident(ident) => ident.sym.to_string(),
    PropName::Str(str_) => str_.value.to_string_lossy().into_owned(),
    PropName::Num(num) => num.value.to_string(),
    PropName::BigInt(num) => num.value.to_string(),
    PropName::Computed(_) => "[computed]".to_string(),
  }
}

fn simple_expr_name(expr: &Expr) -> String {
  match expr {
    Expr::Ident(ident) => ident.sym.to_string(),
    _ => "[computed]".to_string(),
  }
}

fn has_type_param(
  type_params: &Option<Box<TsTypeParamDecl>>,
  target_id: &Id,
) -> bool {
  type_params
    .as_ref()
    .is_some_and(|tp| tp.params.iter().any(|p| p.name.to_id() == *target_id))
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq, Eq)]
#[serde(rename_all = "camelCase")]
pub enum TypeParamDeclaringKind {
  Class,
  Interface,
  Function,
  TypeAlias,
  Method,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum TypeRefResolution {
  /// Resolves to a symbol defined locally in this module.
  Local,
  /// Resolves to a type parameter in the enclosing declaration.
  #[serde(rename_all = "camelCase")]
  TypeParam {
    /// Name of the declaration that declares this type parameter.
    #[serde(skip_serializing_if = "Option::is_none", default)]
    declaring_name: Option<String>,
    /// Kind of the declaration that declares this type parameter.
    #[serde(skip_serializing_if = "Option::is_none", default)]
    declaring_kind: Option<TypeParamDeclaringKind>,
  },
  /// Resolves to a symbol imported from another module.
  #[serde(rename_all = "camelCase")]
  Import {
    /// The raw import specifier (e.g. `"./bar.ts"` or `"https://..."`).
    specifier: String,
    /// The name of the symbol in the source module
    /// (e.g. `"Foo"` for `import { Foo }`, `"default"` for default imports,
    /// or `None` for namespace imports like `import * as ns`).
    #[serde(skip_serializing_if = "Option::is_none", default)]
    name: Option<String>,
  },
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsTypeRefDef {
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub type_params: Option<Box<[TsTypeDef]>>,
  pub type_name: String,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub resolution: Option<TypeRefResolution>,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq, Eq)]
#[serde(rename_all = "camelCase")]
pub enum LiteralDefKind {
  Number,
  String,
  Template,
  Boolean,
  BigInt,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct LiteralDef {
  pub kind: LiteralDefKind,

  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub number: Option<f64>,

  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub string: Option<String>,

  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub ts_types: Option<Vec<TsTypeDef>>,

  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub boolean: Option<bool>,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsTypeOperatorDef {
  pub operator: String,
  pub ts_type: TsTypeDef,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsFnOrConstructorDef {
  pub constructor: bool,
  pub ts_type: TsTypeDef,
  pub params: Vec<ParamDef>,
  #[serde(skip_serializing_if = "<[_]>::is_empty", default)]
  pub type_params: Box<[TsTypeParamDef]>,
}

impl TsFnOrConstructorDef {
  fn arrow_expr(module_info: &EsModuleInfo, expr: &ArrowExpr) -> Self {
    let params = expr
      .params
      .iter()
      .map(|pat| pat_to_param_def(module_info, pat))
      .collect();
    let ts_type = expr
      .return_type
      .as_deref()
      .map(|return_type| TsTypeDef::new(module_info, &return_type.type_ann))
      .unwrap_or_else(|| TsTypeDef::keyword("unknown"));
    let type_params = maybe_type_param_decl_to_type_param_defs(
      module_info,
      expr.type_params.as_deref(),
    );

    Self {
      constructor: false,
      ts_type,
      params,
      type_params,
    }
  }

  fn fn_expr(module_info: &EsModuleInfo, expr: &FnExpr) -> Self {
    let params = expr
      .function
      .params
      .iter()
      .map(|param| pat_to_param_def(module_info, &param.pat))
      .collect();
    let ts_type = expr
      .function
      .return_type
      .as_deref()
      .map(|return_type| TsTypeDef::new(module_info, &return_type.type_ann))
      .unwrap_or_else(|| TsTypeDef::keyword("unknown"));
    let type_params = maybe_type_param_decl_to_type_param_defs(
      module_info,
      expr.function.type_params.as_deref(),
    );

    Self {
      constructor: false,
      ts_type,
      params,
      type_params,
    }
  }
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsConditionalDef {
  pub check_type: Box<TsTypeDef>,
  pub extends_type: Box<TsTypeDef>,
  pub true_type: Box<TsTypeDef>,
  pub false_type: Box<TsTypeDef>,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsInferDef {
  pub type_param: Box<TsTypeParamDef>,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsImportTypeDef {
  pub specifier: String,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub qualifier: Option<String>,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub type_params: Option<Vec<TsTypeDef>>,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsIndexedAccessDef {
  #[serde(skip_serializing_if = "is_false", default)]
  pub readonly: bool,
  pub obj_type: Box<TsTypeDef>,
  pub index_type: Box<TsTypeDef>,
}

/// Mapped Types
///
/// ```ts
/// readonly [Properties in keyof Type as NewType]: Type[Properties]
/// ```
///
/// - `readonly` = `TruePlusMinus::True`
/// - `type_param` = `Some(TsTypeParamDef)` (`Properties in keyof Type`)
/// - `name_type` = `Some(TsTypeDef)` (`NewType`)
/// - `optional` = `None`
/// - `ts_type` = `Some(TsTypeDef)` (`Type[Properties]`)
///
#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsMappedTypeDef {
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub readonly: Option<TruePlusMinus>,
  pub type_param: Box<TsTypeParamDef>,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub name_type: Option<Box<TsTypeDef>>,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub optional: Option<TruePlusMinus>,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub ts_type: Option<Box<TsTypeDef>>,
}

#[derive(Debug, Serialize, Deserialize, Clone)]
#[serde(rename_all = "camelCase")]
pub struct ConstructorDef {
  #[serde(skip_serializing_if = "JsDoc::is_empty", default)]
  pub js_doc: JsDoc,
  pub params: Vec<ParamDef>,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub return_type: Option<TsTypeDef>,
  #[serde(skip_serializing_if = "<[_]>::is_empty", default)]
  pub type_params: Box<[TsTypeParamDef]>,
  pub location: Location,
}

impl PartialEq for ConstructorDef {
  fn eq(&self, other: &Self) -> bool {
    self.params == other.params
      && self.return_type == other.return_type
      && self.type_params == other.type_params
  }
}

impl Display for ConstructorDef {
  fn fmt(&self, f: &mut Formatter<'_>) -> FmtResult {
    write!(
      f,
      "{}({})",
      colors::magenta("constructor"),
      SliceDisplayer::new(&self.params, ", ", false),
    )
  }
}

#[derive(Debug, Serialize, Deserialize, Clone)]
#[serde(rename_all = "camelCase")]
pub struct MethodDef {
  pub name: String,
  #[serde(skip_serializing_if = "JsDoc::is_empty", default)]
  pub js_doc: JsDoc,
  pub kind: MethodKind,
  #[serde(default)]
  pub location: Location,
  pub params: Vec<ParamDef>,
  #[serde(skip_serializing_if = "is_false", default)]
  pub computed: bool,
  #[serde(skip_serializing_if = "is_false", default)]
  pub optional: bool,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub return_type: Option<TsTypeDef>,
  #[serde(skip_serializing_if = "<[_]>::is_empty", default)]
  pub type_params: Box<[TsTypeParamDef]>,
}

impl PartialEq for MethodDef {
  fn eq(&self, other: &Self) -> bool {
    self.name == other.name
      && self.kind == other.kind
      && self.params == other.params
      && self.computed == other.computed
      && self.optional == other.optional
      && self.return_type == other.return_type
      && self.type_params == other.type_params
  }
}

impl From<MethodDef> for Symbol {
  fn from(def: MethodDef) -> Symbol {
    Symbol::function(
      def.name.into_boxed_str(),
      false,
      def.location,
      DeclarationKind::Private,
      def.js_doc,
      FunctionDef {
        def_name: None,
        params: def.params,
        return_type: def.return_type,
        has_body: false,
        is_async: false,
        is_generator: false,
        type_params: def.type_params,
        decorators: Box::new([]),
      },
    )
  }
}

impl Display for MethodDef {
  fn fmt(&self, f: &mut Formatter<'_>) -> FmtResult {
    write!(
      f,
      "{}{}{}({})",
      display_method(self.kind),
      display_computed(self.computed, &self.name),
      display_optional(self.optional),
      SliceDisplayer::new(&self.params, ", ", false),
    )?;
    if let Some(return_type) = &self.return_type {
      write!(f, ": {}", return_type)?;
    }
    Ok(())
  }
}

#[derive(Debug, Serialize, Deserialize, Clone)]
#[serde(rename_all = "camelCase")]
pub struct PropertyDef {
  pub name: String,
  #[serde(skip_serializing_if = "JsDoc::is_empty", default)]
  pub js_doc: JsDoc,
  #[serde(default)]
  pub location: Location,
  #[serde(skip_serializing_if = "Vec::is_empty", default)]
  pub params: Vec<ParamDef>,
  #[serde(skip_serializing_if = "is_false", default)]
  pub readonly: bool,
  #[serde(skip_serializing_if = "is_false", default)]
  pub computed: bool,
  #[serde(skip_serializing_if = "is_false", default)]
  pub optional: bool,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub ts_type: Option<TsTypeDef>,
  #[serde(skip_serializing_if = "<[_]>::is_empty", default)]
  pub type_params: Box<[TsTypeParamDef]>,
}

impl PartialEq for PropertyDef {
  fn eq(&self, other: &Self) -> bool {
    self.name == other.name
      && self.params == other.params
      && self.readonly == other.readonly
      && self.computed == other.computed
      && self.optional == other.optional
      && self.ts_type == other.ts_type
      && self.type_params == other.type_params
  }
}

impl From<PropertyDef> for Symbol {
  fn from(def: PropertyDef) -> Symbol {
    Symbol::variable(
      def.name.into_boxed_str(),
      false,
      def.location,
      DeclarationKind::Private,
      def.js_doc,
      VariableDef {
        ts_type: def.ts_type,
        kind: VarDeclKind::Const,
      },
    )
  }
}

impl Display for PropertyDef {
  fn fmt(&self, f: &mut Formatter<'_>) -> FmtResult {
    write!(
      f,
      "{}{}{}",
      display_readonly(self.readonly),
      display_computed(self.computed, &self.name),
      display_optional(self.optional),
    )?;
    if let Some(ts_type) = &self.ts_type {
      write!(f, ": {}", ts_type)?;
    }
    Ok(())
  }
}

#[derive(Debug, Serialize, Deserialize, Clone)]
#[serde(rename_all = "camelCase")]
pub struct CallSignatureDef {
  #[serde(skip_serializing_if = "JsDoc::is_empty", default)]
  pub js_doc: JsDoc,
  #[serde(default)]
  pub location: Location,
  pub params: Vec<ParamDef>,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub ts_type: Option<TsTypeDef>,
  #[serde(skip_serializing_if = "<[_]>::is_empty", default)]
  pub type_params: Box<[TsTypeParamDef]>,
}

impl PartialEq for CallSignatureDef {
  fn eq(&self, other: &Self) -> bool {
    self.params == other.params
      && self.ts_type == other.ts_type
      && self.type_params == other.type_params
  }
}

impl Display for CallSignatureDef {
  fn fmt(&self, f: &mut Formatter<'_>) -> FmtResult {
    write!(f, "({})", SliceDisplayer::new(&self.params, ", ", false))?;
    if let Some(ts_type) = &self.ts_type {
      write!(f, ": {}", ts_type)?;
    }
    Ok(())
  }
}

#[derive(Debug, Serialize, Deserialize, Clone)]
#[serde(rename_all = "camelCase")]
pub struct IndexSignatureDef {
  #[serde(skip_serializing_if = "JsDoc::is_empty", default)]
  pub js_doc: JsDoc,
  #[serde(skip_serializing_if = "is_false", default)]
  pub readonly: bool,
  pub params: Vec<ParamDef>,
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub ts_type: Option<TsTypeDef>,
  #[serde(default)]
  pub location: Location,
}

impl PartialEq for IndexSignatureDef {
  fn eq(&self, other: &Self) -> bool {
    self.readonly == other.readonly
      && self.params == other.params
      && self.ts_type == other.ts_type
  }
}

impl Display for IndexSignatureDef {
  fn fmt(&self, f: &mut Formatter<'_>) -> FmtResult {
    write!(
      f,
      "{}[{}]",
      display_readonly(self.readonly),
      SliceDisplayer::new(&self.params, ", ", false)
    )?;
    if let Some(ts_type) = &self.ts_type {
      write!(f, ": {}", ts_type)?;
    }
    Ok(())
  }
}

#[derive(Debug, Default, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsTypeLiteralDef {
  #[serde(skip_serializing_if = "Vec::is_empty", default)]
  pub constructors: Vec<ConstructorDef>,
  #[serde(skip_serializing_if = "Vec::is_empty", default)]
  pub methods: Vec<MethodDef>,
  #[serde(skip_serializing_if = "Vec::is_empty", default)]
  pub properties: Vec<PropertyDef>,
  #[serde(skip_serializing_if = "Vec::is_empty", default)]
  pub call_signatures: Vec<CallSignatureDef>,
  #[serde(skip_serializing_if = "Vec::is_empty", default)]
  pub index_signatures: Vec<IndexSignatureDef>,
}

#[derive(Debug, PartialEq, Serialize, Deserialize, Clone)]
#[serde(tag = "kind", content = "value", rename_all = "camelCase")]
pub enum TsTypeDefKind {
  Keyword(String),
  Literal(LiteralDef),
  TypeRef(TsTypeRefDef),
  Union(Vec<TsTypeDef>),
  Intersection(Vec<TsTypeDef>),
  Array(Box<TsTypeDef>),
  Tuple(Vec<TsTypeDef>),
  TypeOperator(Box<TsTypeOperatorDef>),
  Parenthesized(Box<TsTypeDef>),
  Rest(Box<TsTypeDef>),
  Optional(Box<TsTypeDef>),
  TypeQuery(String),
  This,
  FnOrConstructor(Box<TsFnOrConstructorDef>),
  Conditional(TsConditionalDef),
  Infer(TsInferDef),
  IndexedAccess(TsIndexedAccessDef),
  Mapped(TsMappedTypeDef),
  TypeLiteral(TsTypeLiteralDef),
  TypePredicate(TsTypePredicateDef),
  ImportType(TsImportTypeDef),
  Unsupported,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsTypeDef {
  #[serde(skip_serializing_if = "String::is_empty", default)]
  pub repr: String,
  #[serde(flatten)]
  pub kind: TsTypeDefKind,
}

#[derive(Debug, Serialize, Deserialize, Clone, PartialEq, Eq)]
#[serde(tag = "type", rename_all = "camelCase")]
pub enum ThisOrIdent {
  This,
  Identifier { name: String },
}

impl From<&TsThisTypeOrIdent> for ThisOrIdent {
  fn from(other: &TsThisTypeOrIdent) -> ThisOrIdent {
    use TsThisTypeOrIdent::*;
    match other {
      TsThisType(_) => Self::This,
      Ident(ident) => Self::Identifier {
        name: ident.sym.to_string(),
      },
    }
  }
}

/// ```ts
/// function foo(param: any): asserts param is SomeType { ... }
///                           ^^^^^^^ ^^^^^    ^^^^^^^^
///                           (1)     (2)      (3)
/// ```
#[derive(Debug, Serialize, Deserialize, Clone, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct TsTypePredicateDef {
  /// (1) Whether the predicate includes `asserts` keyword or not
  #[serde(skip_serializing_if = "is_false", default)]
  pub asserts: bool,

  /// (2) The term of predicate
  pub param: ThisOrIdent,

  /// (3) The type against which the parameter is checked
  #[serde(skip_serializing_if = "Option::is_none", default)]
  pub r#type: Option<Box<TsTypeDef>>,
}

impl Display for TsTypePredicateDef {
  fn fmt(&self, f: &mut Formatter<'_>) -> FmtResult {
    let mut s = Vec::new();
    if self.asserts {
      s.push("asserts".to_string());
    }
    s.push(match &self.param {
      ThisOrIdent::This => "this".to_string(),
      ThisOrIdent::Identifier { name } => name.clone(),
    });
    if let Some(ty) = &self.r#type {
      s.push("is".to_string());
      s.push(ty.to_string());
    }
    write!(f, "{}", s.join(" "))
  }
}

impl TsTypeDef {
  pub fn number_literal(num: &Number) -> Self {
    Self::number_value(num.value)
  }

  pub fn number_value(value: f64) -> Self {
    let repr = format!("{}", value);
    let lit = LiteralDef {
      kind: LiteralDefKind::Number,
      number: Some(value),
      string: None,
      ts_types: None,
      boolean: None,
    };
    Self::literal(repr, lit)
  }

  pub fn string_literal(str_node: &Str) -> Self {
    Self::string_value(str_node.value.to_string_lossy().into_owned())
  }

  pub fn string_value(value: String) -> Self {
    let repr = value.clone();
    let lit = LiteralDef {
      kind: LiteralDefKind::String,
      number: None,
      string: Some(value),
      ts_types: None,
      boolean: None,
    };
    Self::literal(repr, lit)
  }

  pub fn tpl_literal(types: Vec<TsTypeDef>, quasis: &[TplElement]) -> Self {
    let mut types_out: Vec<(Self, String)> = Vec::new();
    for ts_type in types {
      let repr = format!("${{{}}}", ts_type);
      types_out.push((ts_type, repr))
    }
    let mut qasis_out: Vec<(Self, String)> = Vec::new();
    for quasi in quasis {
      let repr = quasi.raw.to_string();
      let lit = LiteralDef {
        kind: LiteralDefKind::String,
        number: None,
        string: Some(repr.clone()),
        ts_types: None,
        boolean: None,
      };
      qasis_out.push((Self::literal(repr.clone(), lit), repr));
    }

    let mut out = vec![];

    let mut types_iter = types_out.into_iter();

    for quasi in qasis_out {
      out.push(quasi);
      if let Some(ts_type) = types_iter.next() {
        out.push(ts_type);
      }
    }

    let repr = out.iter().map(|(_, s)| s.as_str()).collect::<String>();
    let ts_types = Some(out.into_iter().map(|(t, _)| t).collect());
    let lit = LiteralDef {
      kind: LiteralDefKind::Template,
      number: None,
      string: None,
      ts_types,
      boolean: None,
    };
    Self::literal(repr, lit)
  }

  pub fn bool_literal(bool_node: &Bool) -> Self {
    Self::bool_value(bool_node.value)
  }

  pub fn bool_value(value: bool) -> Self {
    let repr = value.to_string();
    let lit = LiteralDef {
      kind: LiteralDefKind::Boolean,
      number: None,
      string: None,
      ts_types: None,
      boolean: Some(value),
    };
    Self::literal(repr, lit)
  }

  pub fn bigint_literal(bigint_node: &BigInt) -> Self {
    let repr = bigint_node.value.to_string();
    let lit = LiteralDef {
      kind: LiteralDefKind::BigInt,
      number: None,
      string: Some(bigint_node.value.to_string()),
      ts_types: None,
      boolean: None,
    };
    Self::literal(repr, lit)
  }

  pub fn regexp(repr: String) -> Self {
    Self {
      repr,
      kind: TsTypeDefKind::TypeRef(TsTypeRefDef {
        type_params: None,
        type_name: "RegExp".to_string(),
        resolution: None,
      }),
    }
  }

  pub fn object(methods: Vec<MethodDef>, properties: Vec<PropertyDef>) -> Self {
    Self {
      repr: "".to_string(),
      kind: TsTypeDefKind::TypeLiteral(TsTypeLiteralDef {
        methods,
        properties,
        ..Default::default()
      }),
    }
  }

  pub fn keyword(keyword_str: &str) -> Self {
    Self::keyword_with_repr(keyword_str, keyword_str)
  }

  pub fn number_with_repr(repr: &str) -> Self {
    Self::keyword_with_repr("number", repr)
  }

  pub fn string_with_repr(repr: &str) -> Self {
    Self::keyword_with_repr("string", repr)
  }

  pub fn bool_with_repr(repr: &str) -> Self {
    Self::keyword_with_repr("boolean", repr)
  }

  pub fn bigint_with_repr(repr: &str) -> Self {
    Self::keyword_with_repr("bigint", repr)
  }

  pub fn keyword_with_repr(keyword_str: &str, repr: &str) -> Self {
    Self {
      repr: repr.to_string(),
      kind: TsTypeDefKind::Keyword(keyword_str.to_string()),
    }
  }

  fn literal(repr: String, lit: LiteralDef) -> Self {
    Self {
      repr,
      kind: TsTypeDefKind::Literal(lit),
    }
  }
}

pub(crate) fn infer_ts_type_from_expr(
  module_info: &EsModuleInfo,
  expr: &Expr,
  is_const: bool,
) -> Option<TsTypeDef> {
  match expr {
    Expr::Array(arr_lit) => {
      // e.g.) const n = ["a", 1];
      infer_ts_type_from_arr_lit(module_info, arr_lit, false)
    }
    Expr::Arrow(expr) => {
      // e.g.) const f = (a: string): void => {};
      infer_ts_type_from_arrow_expr(module_info, expr)
    }
    Expr::Fn(expr) => {
      // e.g.) const f = function a(a:string): void {};
      infer_ts_type_from_fn_expr(module_info, expr)
    }
    Expr::Lit(lit) => {
      // e.g.) const n = 100;
      infer_ts_type_from_lit(lit, is_const)
    }
    Expr::New(expr) => {
      // e.g.) const d = new Date()
      infer_ts_type_from_new_expr(module_info, expr)
    }
    Expr::Tpl(tpl) => {
      // e.g.) const s = `hello`;
      Some(infer_ts_type_from_tpl(module_info, tpl, is_const))
    }
    Expr::TsConstAssertion(assertion) => {
      // e.g.) const s = [] as const;
      infer_ts_type_from_const_assertion(module_info, assertion)
    }
    Expr::Call(expr) => {
      // e.g.) const value = Number(123);
      infer_ts_type_from_call_expr(expr)
    }
    Expr::Object(obj) => {
      // e.g.) const value = {foo: "bar"};
      infer_ts_type_from_obj(module_info, obj)
    }
    Expr::TsSatisfies(satisfies) => {
      // e.g.) const value = {foo: "bar"} satifies Record<string, string>;
      infer_ts_type_from_expr(module_info, &satisfies.expr, is_const)
    }
    Expr::Update(_) => {
      // e.g.) let foo = 0;
      //       const bar = foo++;
      Some(TsTypeDef::number_with_repr("number"))
    }
    Expr::TsTypeAssertion(assertion) => {
      // e.g.) export const foo = <string> 1;
      Some(TsTypeDef::new(module_info, &assertion.type_ann))
    }
    Expr::TsAs(as_expr) => {
      // e.g.) export const foo = 1 as string;
      Some(TsTypeDef::new(module_info, &as_expr.type_ann))
    }
    Expr::Paren(paren) => {
      // e.g.) export const foo = (1);
      infer_ts_type_from_expr(module_info, &paren.expr, is_const)
    }
    Expr::Await(await_expr) => {
      // e.g.) export const foo = await 1;
      infer_ts_type_from_expr(module_info, &await_expr.arg, is_const)
    }
    Expr::Cond(cond) => {
      // e.g.) export const foo = true ? "a" : 1;
      let left = infer_ts_type_from_expr(module_info, &cond.cons, is_const)?;
      let right = infer_ts_type_from_expr(module_info, &cond.alt, is_const)?;

      Some(TsTypeDef {
        kind: TsTypeDefKind::Union(vec![left, right]),
        repr: String::new(),
      })
    }
    Expr::TsNonNull(non_null) => {
      // e.g.) export const foo = (true ? "a" : null)!;
      // e.g.) export const foo = null!;
      let with_null =
        infer_ts_type_from_expr(module_info, &non_null.expr, is_const)?;

      if let TsTypeDefKind::Union(union) = with_null.kind {
        let mut non_null_union = union
          .into_iter()
          .filter(|item| {
            if let TsTypeDefKind::Keyword(keyword) = &item.kind {
              return keyword != "null";
            }

            true
          })
          .collect::<Vec<_>>();

        Some(match non_null_union.len() {
          0 => TsTypeDef::keyword("never"),
          1 => non_null_union.remove(0),
          _ => TsTypeDef {
            kind: TsTypeDefKind::Union(non_null_union),
            repr: String::new(),
          },
        })
      } else if let TsTypeDefKind::Keyword(keyword) = with_null.kind
        && keyword == "null"
      {
        Some(TsTypeDef::keyword("never"))
      } else {
        None
      }
    }
    Expr::Bin(bin) => {
      // e.g.) export const foo = 1 == "bar";
      // e.g.) export const foo = 1 >> 1;
      match bin.op {
        BinaryOp::EqEq
        | BinaryOp::NotEq
        | BinaryOp::EqEqEq
        | BinaryOp::NotEqEq
        | BinaryOp::Lt
        | BinaryOp::LtEq
        | BinaryOp::Gt
        | BinaryOp::GtEq
        | BinaryOp::In
        | BinaryOp::InstanceOf => Some(TsTypeDef::bool_with_repr("boolean")),
        BinaryOp::LShift
        | BinaryOp::RShift
        | BinaryOp::ZeroFillRShift
        | BinaryOp::Sub
        | BinaryOp::Mul
        | BinaryOp::Div
        | BinaryOp::Mod
        | BinaryOp::BitOr
        | BinaryOp::BitXor
        | BinaryOp::BitAnd
        | BinaryOp::Exp => Some(TsTypeDef::number_with_repr("number")),
        BinaryOp::LogicalOr
        | BinaryOp::LogicalAnd
        | BinaryOp::NullishCoalescing
        | BinaryOp::Add => None,
      }
    }
    Expr::This(_)
    | Expr::Unary(_)
    | Expr::Assign(_)
    | Expr::Member(_)
    | Expr::SuperProp(_)
    | Expr::Seq(_)
    | Expr::Ident(_)
    | Expr::TaggedTpl(_)
    | Expr::Class(_)
    | Expr::Yield(_)
    | Expr::MetaProp(_)
    | Expr::JSXMember(_)
    | Expr::JSXNamespacedName(_)
    | Expr::JSXEmpty(_)
    | Expr::JSXElement(_)
    | Expr::JSXFragment(_)
    | Expr::TsInstantiation(_)
    | Expr::PrivateName(_)
    | Expr::OptChain(_)
    | Expr::Invalid(_) => None,
  }
}

pub(crate) fn infer_simple_ts_type_from_init(
  module_info: &EsModuleInfo,
  init: Option<&Expr>,
  is_const: bool,
) -> Option<TsTypeDef> {
  if let Some(init_expr) = init {
    infer_ts_type_from_expr(module_info, init_expr, is_const)
  } else {
    None
  }
}

fn infer_ts_type_from_arr_lit(
  module_info: &EsModuleInfo,
  arr_lit: &ArrayLit,
  is_const: bool,
) -> Option<TsTypeDef> {
  let mut defs = Vec::new();
  for expr in arr_lit.elems.iter().flatten() {
    if expr.spread.is_none() {
      if let Some(ts_type) =
        infer_ts_type_from_expr(module_info, &expr.expr, is_const)
      {
        if !defs.contains(&ts_type) {
          defs.push(ts_type);
        }
      } else {
        // it is not a trivial type that can be inferred an so will infer an
        // an any array.
        return Some(TsTypeDef {
          repr: "any[]".to_string(),
          kind: TsTypeDefKind::Array(Box::new(TsTypeDef::keyword("any"))),
        });
      }
    } else {
      // e.g.) const foo = [...bar, "baz"] as const;
      if let Some(element_types) =
        infer_ts_types_from_spread_expr(module_info, &expr.expr, is_const)
      {
        for ts_type in element_types {
          if !defs.contains(&ts_type) {
            defs.push(ts_type);
          }
        }
      } else {
        // the type of the spread element cannot be inferred and so will
        // infer an any array.
        return Some(TsTypeDef {
          repr: "any[]".to_string(),
          kind: TsTypeDefKind::Array(Box::new(TsTypeDef::keyword("any"))),
        });
      }
    }
  }
  match defs.len() {
    1 => Some(TsTypeDef {
      kind: TsTypeDefKind::Array(Box::new(defs[0].clone())),
      repr: String::new(),
    }),
    2.. => {
      let union = TsTypeDef {
        kind: TsTypeDefKind::Union(defs),
        repr: String::new(),
      };
      Some(TsTypeDef {
        kind: TsTypeDefKind::Array(Box::new(union)),
        repr: String::new(),
      })
    }
    _ => None,
  }
}

thread_local! {
  /// Tracks the identifiers currently being resolved by
  /// [`infer_ts_types_from_spread_expr`] to guard against cyclic references.
  static SEEN_SPREAD_IDENTS: std::cell::RefCell<Vec<Id>> =
    const { std::cell::RefCell::new(Vec::new()) };
}

/// Infers the type of an identifier used as a spread element by resolving it
/// to a variable declaration in the module and using its type annotation or
/// inferring from its initializer.
fn infer_ts_type_from_spread_ident(
  module_info: &EsModuleInfo,
  id: &Id,
) -> Option<TsTypeDef> {
  let symbol = module_info.symbol_from_swc(id)?;
  symbol.decls().iter().find_map(|decl| {
    let (var_decl, var_declarator) = match decl.maybe_node()? {
      SymbolNodeRef::Var(var_decl, var_declarator, _)
      | SymbolNodeRef::ExportDecl(
        _,
        ExportDeclRef::Var(var_decl, var_declarator, _),
      ) => (var_decl, var_declarator),
      _ => return None,
    };
    if let Pat::Ident(ident) = &var_declarator.name
      && let Some(type_ann) = &ident.type_ann
    {
      return Some(TsTypeDef::new(module_info, &type_ann.type_ann));
    }
    infer_ts_type_from_expr(
      module_info,
      var_declarator.init.as_deref()?,
      var_decl.kind == VarDeclKind::Const,
    )
  })
}

/// Infers the element types contributed by a spread element in an array
/// literal, e.g. `bar` in `[...bar, "baz"]`, by inferring the type of the
/// spread expression and unwrapping its array or tuple element types.
fn infer_ts_types_from_spread_expr(
  module_info: &EsModuleInfo,
  expr: &Expr,
  is_const: bool,
) -> Option<Vec<TsTypeDef>> {
  let ts_type = match expr {
    Expr::Ident(ident) => {
      // e.g.) const foo = ["a", "b"] as const;
      //       const bar = [...foo, "c"] as const;
      let id = ident.to_id();
      let already_seen = SEEN_SPREAD_IDENTS.with(|seen| {
        let mut seen = seen.borrow_mut();
        if seen.contains(&id) {
          true
        } else {
          seen.push(id.clone());
          false
        }
      });
      if already_seen {
        // cyclic reference, e.g.) const foo = [...foo] as const;
        return None;
      }
      let maybe_ts_type = infer_ts_type_from_spread_ident(module_info, &id);
      SEEN_SPREAD_IDENTS.with(|seen| {
        seen.borrow_mut().pop();
      });
      maybe_ts_type?
    }
    _ => infer_ts_type_from_expr(module_info, expr, is_const)?,
  };
  match ts_type.kind {
    TsTypeDefKind::Array(elem) => match elem.kind {
      TsTypeDefKind::Union(types) => Some(types),
      _ => Some(vec![*elem]),
    },
    TsTypeDefKind::Tuple(types) => Some(types),
    _ => None,
  }
}

fn infer_ts_type_from_arrow_expr(
  module_info: &EsModuleInfo,
  expr: &ArrowExpr,
) -> Option<TsTypeDef> {
  Some(TsTypeDef {
    kind: TsTypeDefKind::FnOrConstructor(Box::new(
      TsFnOrConstructorDef::arrow_expr(module_info, expr),
    )),
    repr: String::new(),
  })
}

fn infer_ts_type_from_fn_expr(
  module_info: &EsModuleInfo,
  expr: &FnExpr,
) -> Option<TsTypeDef> {
  Some(TsTypeDef {
    kind: TsTypeDefKind::FnOrConstructor(Box::new(
      TsFnOrConstructorDef::fn_expr(module_info, expr),
    )),
    repr: String::new(),
  })
}

fn infer_ts_type_from_const_assertion(
  module_info: &EsModuleInfo,
  assertion: &TsConstAssertion,
) -> Option<TsTypeDef> {
  match &*assertion.expr {
    Expr::Array(arr_lit) => {
      // e.g.) const n = ["a", 1] as const;
      infer_ts_type_from_arr_lit(module_info, arr_lit, true)
    }
    _ => infer_ts_type_from_expr(module_info, &assertion.expr, true),
  }
}

fn infer_ts_type_from_lit(lit: &Lit, is_const: bool) -> Option<TsTypeDef> {
  match lit {
    Lit::Num(num) => {
      if is_const {
        Some(TsTypeDef::number_literal(num))
      } else {
        Some(TsTypeDef::number_with_repr("number"))
      }
    }
    Lit::Str(str_) => {
      if is_const && str_.value.len() < 100 {
        Some(TsTypeDef::string_literal(str_))
      } else {
        Some(TsTypeDef::string_with_repr("string"))
      }
    }
    Lit::Bool(bool_) => {
      if is_const {
        Some(TsTypeDef::bool_literal(bool_))
      } else {
        Some(TsTypeDef::bool_with_repr("boolean"))
      }
    }
    Lit::BigInt(bigint_) => {
      if is_const {
        Some(TsTypeDef::bigint_literal(bigint_))
      } else {
        Some(TsTypeDef::bigint_with_repr("bigint"))
      }
    }
    Lit::Regex(regex) => Some(TsTypeDef::regexp(regex.exp.to_string())),
    Lit::Null(_null) => Some(TsTypeDef::keyword("null")),
    Lit::JSXText(_) => None,
  }
}

fn infer_ts_type_from_new_expr(
  module_info: &EsModuleInfo,
  new_expr: &NewExpr,
) -> Option<TsTypeDef> {
  match new_expr.callee.as_ref() {
    Expr::Ident(ident) => Some(TsTypeDef {
      repr: ident.sym.to_string(),
      kind: TsTypeDefKind::TypeRef(TsTypeRefDef {
        type_params: new_expr.type_args.as_ref().map(|init| {
          maybe_type_param_instantiation_to_type_defs(module_info, Some(init))
        }),
        type_name: ident.sym.to_string(),
        resolution: resolve_type_ref(module_info, ident),
      }),
    }),
    _ => None,
  }
}

fn infer_ts_type_from_call_expr(call_expr: &CallExpr) -> Option<TsTypeDef> {
  match &call_expr.callee {
    Callee::Expr(expr) => {
      if let Expr::Ident(ident) = expr.as_ref() {
        let sym = ident.sym.to_string();
        match sym.as_str() {
          "Symbol" | "Number" | "String" | "BigInt" => {
            Some(TsTypeDef::keyword_with_repr(
              &sym.to_ascii_lowercase(),
              &sym.clone(),
            ))
          }
          "Date" => Some(TsTypeDef::string_with_repr(&sym)),
          "RegExp" => Some(TsTypeDef::regexp(sym)),
          _ => None,
        }
      } else {
        None
      }
    }
    _ => None,
  }
}

fn infer_ts_type_from_obj(
  module_info: &EsModuleInfo,
  obj: &ObjectLit,
) -> Option<TsTypeDef> {
  let (methods, properties) = infer_ts_type_from_obj_inner(module_info, obj);
  if methods.is_empty() && properties.is_empty() {
    None
  } else {
    Some(TsTypeDef::object(methods, properties))
  }
}

fn infer_ts_type_from_obj_inner(
  module_info: &EsModuleInfo,
  obj: &ObjectLit,
) -> (Vec<MethodDef>, Vec<PropertyDef>) {
  let mut methods = Vec::<MethodDef>::new();
  let mut properties = Vec::<PropertyDef>::new();
  for obj_prop in &obj.props {
    let Some(js_doc) = js_doc_for_range(module_info, &obj_prop.range()) else {
      continue;
    };

    match obj_prop {
      PropOrSpread::Prop(prop) => match &**prop {
        Prop::Shorthand(shorthand) => {
          // TODO(@crowlKats) we should pass previous nodes and take the type
          // from the previous symbol.
          properties.push(PropertyDef {
            name: shorthand.sym.to_string(),
            js_doc,
            location: get_location(module_info, shorthand.start()),
            params: vec![],
            readonly: false,
            computed: false,
            optional: false,
            ts_type: None,
            type_params: Box::new([]),
          });
        }
        Prop::KeyValue(kv) => {
          properties.push(PropertyDef {
            name: prop_name_to_string(module_info, &kv.key),
            js_doc,
            location: get_location(module_info, kv.start()),
            params: vec![],
            readonly: false,
            computed: kv.key.is_computed(),
            optional: false,
            ts_type: infer_ts_type_from_expr(module_info, &kv.value, false),
            type_params: Box::new([]),
          });
        }
        Prop::Assign(_) => unreachable!("This is invalid for object literal!"),
        Prop::Getter(getter) => {
          let name = prop_name_to_string(module_info, &getter.key);
          let computed = getter.key.is_computed();
          let return_type = getter
            .function
            .return_type
            .as_ref()
            .map(|type_ann| TsTypeDef::new(module_info, &type_ann.type_ann));
          methods.push(MethodDef {
            name,
            js_doc,
            kind: MethodKind::Getter,
            location: get_location(module_info, getter.start()),
            params: vec![],
            computed,
            optional: false,
            return_type,
            type_params: Box::new([]),
          });
        }
        Prop::Setter(setter) => {
          let name = prop_name_to_string(module_info, &setter.key);
          let computed = setter.key.is_computed();
          let param =
            pat_to_param_def(module_info, &setter.function.params[0].pat);
          methods.push(MethodDef {
            name,
            js_doc,
            kind: MethodKind::Setter,
            location: get_location(module_info, setter.start()),
            params: vec![param],
            computed,
            optional: false,
            return_type: None,
            type_params: Box::new([]),
          });
        }
        Prop::Method(method) => {
          let name = prop_name_to_string(module_info, &method.key);
          let computed = method.key.is_computed();
          let params = method
            .function
            .params
            .iter()
            .map(|param| param_to_param_def(module_info, param))
            .collect();
          let return_type = method
            .function
            .return_type
            .as_ref()
            .map(|type_ann| TsTypeDef::new(module_info, &type_ann.type_ann));
          let type_params = maybe_type_param_decl_to_type_param_defs(
            module_info,
            method.function.type_params.as_deref(),
          );
          methods.push(MethodDef {
            name,
            js_doc,
            kind: MethodKind::Method,
            location: get_location(module_info, method.start()),
            params,
            computed,
            optional: false,
            return_type,
            type_params,
          });
        }
      },
      PropOrSpread::Spread(spread) => {
        if let Expr::Object(obj) = &*spread.expr {
          let (spread_methods, spread_properties) =
            infer_ts_type_from_obj_inner(module_info, obj);
          methods.extend(spread_methods);
          properties.extend(spread_properties);
        }
      }
    }
  }
  (methods, properties)
}

fn infer_ts_type_from_tpl(
  module_info: &EsModuleInfo,
  tpl: &Tpl,
  is_const: bool,
) -> TsTypeDef {
  let exprs = tpl
    .exprs
    .iter()
    .map(|expr| infer_ts_type_from_expr(module_info, expr, is_const))
    .collect::<Option<Vec<_>>>();

  if let Some(exprs) = exprs {
    TsTypeDef::tpl_literal(exprs, &tpl.quasis)
  } else {
    TsTypeDef::string_with_repr("string")
  }
}

impl Display for TsTypeDef {
  fn fmt(&self, f: &mut Formatter<'_>) -> FmtResult {
    match &self.kind {
      TsTypeDefKind::Array(array) => {
        if matches!(
          array.kind,
          TsTypeDefKind::Union(_) | TsTypeDefKind::Intersection(_)
        ) {
          write!(f, "({})[]", array)
        } else {
          write!(f, "{}[]", array)
        }
      }
      TsTypeDefKind::Conditional(conditional) => {
        write!(
          f,
          "{} {} {} ? {} : {}",
          &*conditional.check_type,
          colors::magenta("extends"),
          &*conditional.extends_type,
          &*conditional.true_type,
          &*conditional.false_type
        )
      }
      TsTypeDefKind::Infer(infer) => {
        write!(f, "{} {}", colors::magenta("infer"), infer.type_param)
      }
      TsTypeDefKind::ImportType(import_type) => {
        write!(f, "import(\"{}\")", import_type.specifier)?;
        if let Some(qualifier) = &import_type.qualifier {
          write!(f, ".{}", qualifier)?;
        }
        if let Some(type_params) = &import_type.type_params {
          write!(f, "<{}>", SliceDisplayer::new(type_params, ", ", false))?;
        }
        Ok(())
      }
      TsTypeDefKind::FnOrConstructor(fn_or_constructor) => {
        write!(
          f,
          "{}({}) => {}",
          colors::magenta(if fn_or_constructor.constructor {
            "new "
          } else {
            ""
          }),
          SliceDisplayer::new(&fn_or_constructor.params, ", ", false),
          &fn_or_constructor.ts_type,
        )
      }
      TsTypeDefKind::IndexedAccess(indexed_access) => {
        write!(
          f,
          "{}[{}]",
          &*indexed_access.obj_type, &*indexed_access.index_type
        )
      }
      TsTypeDefKind::Intersection(intersection) => {
        write!(f, "{}", SliceDisplayer::new(intersection, " & ", false))
      }
      TsTypeDefKind::Mapped(mapped_type) => {
        let readonly = match mapped_type.readonly {
          Some(TruePlusMinus::True) => {
            format!("{} ", colors::magenta("readonly"))
          }
          Some(TruePlusMinus::Plus) => {
            format!("+{} ", colors::magenta("readonly"))
          }
          Some(TruePlusMinus::Minus) => {
            format!("-{} ", colors::magenta("readonly"))
          }
          _ => "".to_string(),
        };
        let optional = match mapped_type.optional {
          Some(TruePlusMinus::True) => "?",
          Some(TruePlusMinus::Plus) => "+?",
          Some(TruePlusMinus::Minus) => "-?",
          _ => "",
        };
        let type_param =
          if let Some(ts_type_def) = &mapped_type.type_param.constraint {
            format!("{} in {}", mapped_type.type_param.name, ts_type_def)
          } else {
            mapped_type.type_param.to_string()
          };
        let name_type = if let Some(name_type) = &mapped_type.name_type {
          format!(" {} {}", colors::magenta("as"), name_type)
        } else {
          "".to_string()
        };
        let ts_type = if let Some(ts_type) = &mapped_type.ts_type {
          format!(": {}", ts_type)
        } else {
          "".to_string()
        };
        write!(
          f,
          "{}[{}{}]{}{}",
          readonly, type_param, name_type, optional, ts_type
        )
      }
      TsTypeDefKind::Keyword(keyword) => {
        write!(f, "{}", colors::cyan(keyword))
      }
      TsTypeDefKind::Literal(literal) => match literal.kind {
        LiteralDefKind::Boolean => write!(
          f,
          "{}",
          colors::yellow(&literal.boolean.unwrap().to_string())
        ),
        LiteralDefKind::String => write!(
          f,
          "{}",
          colors::green(&format!("\"{}\"", literal.string.as_ref().unwrap()))
        ),
        LiteralDefKind::Template => {
          write!(f, "{}", colors::green("`"))?;
          for ts_type in literal.ts_types.as_ref().unwrap() {
            if let TsTypeDefKind::Literal(literal) = &ts_type.kind
              && literal.kind == LiteralDefKind::String
            {
              write!(f, "{}", colors::green(literal.string.as_ref().unwrap()))?;
              continue;
            }
            write!(
              f,
              "{}{}{}",
              colors::magenta("${"),
              ts_type,
              colors::magenta("}")
            )?;
          }
          write!(f, "{}", colors::green("`"))
        }
        LiteralDefKind::Number => write!(
          f,
          "{}",
          colors::yellow(&literal.number.unwrap().to_string())
        ),
        LiteralDefKind::BigInt => {
          write!(f, "{}n", colors::yellow(&literal.string.as_ref().unwrap()))
        }
      },
      TsTypeDefKind::Optional(optional) => {
        write!(f, "{}?", optional)
      }
      TsTypeDefKind::Parenthesized(parenthesized) => {
        write!(f, "({})", parenthesized)
      }
      TsTypeDefKind::Rest(rest) => write!(f, "...{}", rest),
      TsTypeDefKind::This => write!(f, "this"),
      TsTypeDefKind::Tuple(tuple) => {
        write!(f, "[{}]", SliceDisplayer::new(tuple, ", ", false))
      }
      TsTypeDefKind::TypeLiteral(type_literal) => {
        write!(
          f,
          "{{ {}{}{}{}}}",
          SliceDisplayer::new(&type_literal.call_signatures, "; ", true),
          SliceDisplayer::new(&type_literal.methods, "; ", true),
          SliceDisplayer::new(&type_literal.properties, "; ", true),
          SliceDisplayer::new(&type_literal.index_signatures, "; ", true),
        )
      }
      TsTypeDefKind::TypeOperator(type_operator) => {
        write!(f, "{} {}", type_operator.operator, &type_operator.ts_type)
      }
      TsTypeDefKind::TypeQuery(type_query) => {
        write!(f, "typeof {}", type_query)
      }
      TsTypeDefKind::TypeRef(type_ref) => {
        write!(f, "{}", colors::intense_blue(&type_ref.type_name))?;
        if let Some(type_params) = &type_ref.type_params {
          write!(f, "<{}>", SliceDisplayer::new(type_params, ", ", false))?;
        }
        Ok(())
      }
      TsTypeDefKind::Union(union) => {
        write!(f, "{}", SliceDisplayer::new(union, " | ", false))
      }
      TsTypeDefKind::TypePredicate(type_predicate) => {
        write!(f, "{}", type_predicate)
      }
      TsTypeDefKind::Unsupported => {
        write!(f, "{}", self.repr)
      }
    }
  }
}

pub(crate) fn maybe_type_param_instantiation_to_type_defs(
  module_info: &EsModuleInfo,
  maybe_type_param_instantiation: Option<&TsTypeParamInstantiation>,
) -> Box<[TsTypeDef]> {
  if let Some(type_param_instantiation) = maybe_type_param_instantiation {
    type_param_instantiation
      .params
      .iter()
      .map(|type_param| TsTypeDef::new(module_info, type_param))
      .collect::<Box<[TsTypeDef]>>()
  } else {
    Box::new([])
  }
}
