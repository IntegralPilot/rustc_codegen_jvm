//! Java mixins declared with `#[jvm::mixin]` and `#[jvm::mixin_interface]`.
//!
//! A mixin class is written from its declaration alone, never from a lowered
//! Rust type, so it holds exactly what a hand-written Java mixin would. Each
//! handler only forwards to an ordinary Rust function outside the mixin package:
//! Mixin copies the handler into the target class, and code which only loads its
//! arguments means the same thing there.

use crate::annotations::ClassAnnotation;
use crate::foreign_interfaces::attribute;
use crate::{lower1, oomir};
use rustc_hash::FxHashMap as HashMap;
use rustc_hir::def::DefKind;
use rustc_middle::ty::{Instance, Ty, TyCtxt, TyKind};
use rustc_span::def_id::{DefId, LOCAL_CRATE};
use serde::Deserialize;

#[derive(Clone, Debug)]
pub(crate) struct Mixin {
    pub class: String,
    pub interface: bool,
    /// The interface through which handler bodies reach a class mixin.
    pub access: String,
    pub annotations: Vec<ClassAnnotation>,
    pub fields: Vec<Field>,
    pub methods: Vec<Method>,
}

#[derive(Clone, Debug)]
pub(crate) struct Field {
    pub name: String,
    pub ty: oomir::Type,
    pub public: bool,
    pub annotations: Vec<ClassAnnotation>,
}

#[derive(Clone, Debug)]
pub(crate) struct Method {
    pub name: String,
    pub public: bool,
    /// Parameters exclude the receiver.
    pub signature: oomir::Signature,
    pub annotations: Vec<ClassAnnotation>,
    pub parameters: Vec<Vec<ClassAnnotation>>,
    pub body: Body,
}

#[derive(Clone, Debug)]
pub(crate) enum Body {
    Handler {
        owner: String,
        name: String,
        has_self: bool,
    },
    /// Replaced by the target's own member when Mixin applies.
    Shadow,
    Abstract,
    StaticAccessor,
}

#[derive(Deserialize)]
struct ClassDescription {
    class: String,
    interface: bool,
    annotations: Vec<ClassAnnotation>,
    fields: Vec<FieldDescription>,
}

#[derive(Deserialize)]
struct FieldDescription {
    name: String,
    public: bool,
    annotations: Vec<ClassAnnotation>,
}

#[derive(Deserialize)]
struct MethodDescription {
    name: String,
    kind: MethodKind,
    public: bool,
    annotations: Vec<ClassAnnotation>,
    parameters: Vec<Vec<ClassAnnotation>>,
}

#[derive(Deserialize, Clone, Copy, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
enum MethodKind {
    Handler,
    Shadow,
    Abstract,
    Static,
}

fn description<T: serde::de::DeserializeOwned>(
    tcx: TyCtxt<'_>,
    def_id: DefId,
    name: &str,
) -> Option<T> {
    let text = attribute(tcx, def_id, name)?;
    Some(serde_json::from_str(&text).unwrap_or_else(|error| {
        tcx.dcx().span_fatal(
            tcx.def_span(def_id),
            format!("invalid JVM mixin metadata: {error}"),
        )
    }))
}

/// The marker struct which stands for a mixin declaration.
pub(crate) fn is_declaration(tcx: TyCtxt<'_>, def_id: DefId) -> bool {
    matches!(tcx.def_kind(def_id), DefKind::Struct) && attribute(tcx, def_id, "mixin").is_some()
}

/// Whether a function only states the shape of a Java member.
pub(crate) fn is_specification(tcx: TyCtxt<'_>, def_id: DefId) -> bool {
    matches!(tcx.def_kind(def_id), DefKind::AssocFn)
        && description::<MethodDescription>(tcx, def_id, "mixin_method")
            .is_some_and(|method| method.kind != MethodKind::Handler)
}

/// Rust functions which only Mixin's copy of a handler calls.
pub(crate) fn handler_bodies(tcx: TyCtxt<'_>) -> Vec<DefId> {
    local_items(tcx, DefKind::AssocFn)
        .filter(|&def_id| {
            description::<MethodDescription>(tcx, def_id, "mixin_method")
                .is_some_and(|method| method.kind == MethodKind::Handler)
        })
        .collect()
}

fn local_items(tcx: TyCtxt<'_>, kind: DefKind) -> impl Iterator<Item = DefId> + '_ {
    tcx.hir_crate_items(())
        .definitions()
        .map(|def_id| def_id.to_def_id())
        .filter(move |&def_id| tcx.def_kind(def_id) == kind)
}

/// Java member types are limited to those whose Rust and JVM forms are the same
/// value, so that a handler can forward its arguments untouched.
fn java_type<'tcx>(
    tcx: TyCtxt<'tcx>,
    ty: Ty<'tcx>,
    instance: Instance<'tcx>,
    data_types: &mut lower1::context::Definitions<'tcx>,
    owner: DefId,
) -> oomir::Type {
    use rustc_middle::ty::{FloatTy, IntTy, UintTy};
    let supported = match ty.kind() {
        TyKind::Bool
        | TyKind::Int(IntTy::I8 | IntTy::I16 | IntTy::I32 | IntTy::I64)
        | TyKind::Uint(UintTy::U16)
        | TyKind::Float(FloatTy::F32 | FloatTy::F64) => true,
        TyKind::Ref(_, pointee, _) | TyKind::RawPtr(pointee, _) => {
            matches!(pointee.kind(), TyKind::Foreign(_))
        }
        _ => false,
    };
    if supported {
        let lowered = lower1::types::ty_to_oomir_type(ty, tcx, data_types, instance);
        if !matches!(lowered, oomir::Type::Pointer(_) | oomir::Type::Unit) {
            return lowered;
        }
    }
    tcx.dcx().span_fatal(
        tcx.def_span(owner),
        format!(
            "`{ty}` has no exact Java type; mixin members take Java primitives, \
             and references or pointers to #[jvm::class] types"
        ),
    )
}

fn check_location(tcx: TyCtxt<'_>, def_id: DefId, class: &str) {
    let package = class.rsplit_once('/').map_or("", |(package, _)| package);
    let root = tcx.crate_name(LOCAL_CRATE).to_string();
    if package == root || package.starts_with(&format!("{root}/")) {
        tcx.dcx().span_fatal(
            tcx.def_span(def_id),
            format!(
                "mixin package `{package}` overlaps the crate's own classes, \
                 which Mixin would then refuse to load"
            ),
        );
    }
}

pub(crate) fn collect<'tcx>(tcx: TyCtxt<'tcx>, module: &mut lower1::context::Module<'tcx>) {
    let mut mixins = Vec::<Mixin>::new();
    // Keyed by the JVM class which `Self` names inside the mixin's impl.
    let mut by_self = HashMap::<String, usize>::default();
    let crate_name = tcx.crate_name(LOCAL_CRATE).to_string();

    for def_id in local_items(tcx, DefKind::Struct) {
        let Some(declaration) = description::<ClassDescription>(tcx, def_id, "mixin") else {
            continue;
        };
        check_location(tcx, def_id, &declaration.class);
        let instance = Instance::mono(tcx, def_id);
        let variant = tcx.adt_def(def_id).non_enum_variant();
        let fields = variant
            .fields
            .iter()
            .zip(declaration.fields)
            .map(|(field, description)| {
                let ty = tcx
                    .type_of(field.did)
                    .instantiate_identity()
                    .skip_norm_wip();
                Field {
                    ty: java_type(tcx, ty, instance, &mut module.data_types, field.did),
                    name: description.name,
                    public: description.public,
                    annotations: description.annotations,
                }
            })
            .collect();
        let access = if declaration.interface {
            declaration.class.clone()
        } else {
            format!("rust_mixin_access/{crate_name}/{}", declaration.class)
        };
        let mut annotations = declaration.annotations;
        if let Some(outer) = crate::annotations::from_def(tcx, def_id) {
            annotations.extend(outer.iter().cloned());
        }
        if by_self.insert(access.clone(), mixins.len()).is_some() {
            tcx.dcx().span_fatal(
                tcx.def_span(def_id),
                format!("mixin `{}` is declared twice", declaration.class),
            );
        }
        mixins.push(Mixin {
            class: declaration.class,
            interface: declaration.interface,
            access,
            annotations,
            fields,
            methods: Vec::new(),
        });
    }

    for def_id in local_items(tcx, DefKind::AssocFn) {
        let Some(description) = description::<MethodDescription>(tcx, def_id, "mixin_method")
        else {
            continue;
        };
        let instance = Instance::mono(tcx, def_id);
        let self_ty = tcx
            .type_of(tcx.parent(def_id))
            .instantiate_identity()
            .skip_norm_wip();
        let self_class =
            lower1::types::ty_to_oomir_type(self_ty, tcx, &mut module.data_types, instance);
        let Some(&index) = (match &self_class {
            oomir::Type::Class(name) => by_self.get(name),
            _ => None,
        }) else {
            tcx.dcx().span_fatal(
                tcx.def_span(def_id),
                "#[jvm::mixin] impl needs a #[jvm::mixin(\"package.Name\")] struct of the same name",
            );
        };

        let signature = tcx.instantiate_bound_regions_with_erased(
            tcx.fn_sig(def_id).instantiate_identity().skip_norm_wip(),
        );
        let has_self = tcx.associated_item(def_id).is_method();
        let params = signature
            .inputs()
            .iter()
            .skip(usize::from(has_self))
            .enumerate()
            .map(|(position, &ty)| {
                (
                    format!("arg{position}"),
                    java_type(tcx, ty, instance, &mut module.data_types, def_id),
                )
            })
            .collect();
        let output = signature.output();
        let ret = if output.is_unit() {
            oomir::Type::Void
        } else {
            java_type(tcx, output, instance, &mut module.data_types, def_id)
        };
        let body = match description.kind {
            MethodKind::Handler => {
                let name = module.data_types.function_name(tcx, instance);
                Body::Handler {
                    owner: name.class_to_call_on.unwrap_or_else(|| module.name.clone()),
                    name: name.method_name,
                    has_self,
                }
            }
            MethodKind::Shadow => Body::Shadow,
            MethodKind::Abstract => Body::Abstract,
            MethodKind::Static => Body::StaticAccessor,
        };
        mixins[index].methods.push(Method {
            name: description.name,
            public: description.public,
            signature: oomir::Signature {
                params,
                ret: Box::new(ret),
                is_static: !has_self,
            },
            annotations: description.annotations,
            parameters: description.parameters,
            body,
        });
    }

    module.mixins = mixins;
}
