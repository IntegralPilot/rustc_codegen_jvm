//! Java annotations carried by Rust structs, their fields and their methods.
use jvm_compiler_core::classfile::constant_pool::InternedConstantPool;
use ristretto_classfile::attributes::{
    Annotation, AnnotationElement, AnnotationValuePair, Attribute, ParameterAnnotation,
};
use rustc_hash::FxHashSet;
use rustc_hir::def::DefKind;
use rustc_middle::ty::TyCtxt;
use rustc_span::def_id::DefId;
use serde::Deserialize;
use std::sync::Arc;

pub type ClassAnnotations = Option<Arc<Declarations>>;

/// Everything annotated in one struct declaration and its inherent impls.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub struct Declarations {
    pub class: Vec<ClassAnnotation>,
    pub fields: Vec<(String, Vec<ClassAnnotation>)>,
    pub methods: Vec<MethodAnnotations>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub struct MethodAnnotations {
    pub name: String,
    pub method: Vec<ClassAnnotation>,
    /// One list per parameter in the JVM descriptor.
    pub parameters: Vec<Vec<ClassAnnotation>>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Eq, Hash)]
#[serde(rename_all = "lowercase")]
enum Retention {
    Runtime,
    Class,
    Source,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Eq, Hash)]
pub struct ClassAnnotation {
    retention: Retention,
    annotation: AnnotationData,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Eq, Hash)]
struct AnnotationData {
    class: String,
    elements: Vec<(String, Value)>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Eq, Hash)]
#[serde(tag = "kind", content = "value")]
enum Value {
    Byte(i8),
    Short(i16),
    Int(i32),
    Long(i64),
    Float(u32),
    Double(u64),
    Boolean(bool),
    Char(u16),
    String(String),
    Class(String),
    Enum { class: String, constant: String },
    Annotation(AnnotationData),
    Array(Vec<Value>),
}

pub(crate) fn for_type(tcx: TyCtxt<'_>, def_id: DefId) -> ClassAnnotations {
    let mut declarations = Declarations {
        class: from_def(tcx, def_id),
        ..Declarations::default()
    };
    if tcx.def_kind(def_id) == DefKind::Struct {
        for field in &tcx.adt_def(def_id).non_enum_variant().fields {
            let annotations = from_def(tcx, field.did);
            if !annotations.is_empty() {
                declarations
                    .fields
                    .push((field.ident(tcx).to_string(), annotations));
            }
        }
    }
    for &implementation in tcx.inherent_impls(def_id) {
        for item in tcx.associated_items(implementation).in_definition_order() {
            if !item.is_fn() {
                continue;
            }
            let method = from_def(tcx, item.def_id);
            let parameters = parameters(tcx, item.def_id, item.is_method());
            if !method.is_empty() || parameters.iter().any(|list| !list.is_empty()) {
                declarations.methods.push(MethodAnnotations {
                    name: item.name().to_string(),
                    method,
                    parameters,
                });
            }
        }
    }
    (declarations != Declarations::default()).then(|| Arc::new(declarations))
}

/// An annotation which no class file will carry is a mistake, not a no-op.
pub(crate) fn check_targets(tcx: TyCtxt<'_>) {
    for local in tcx.hir_crate_items(()).definitions() {
        let def_id = local.to_def_id();
        let kind = tcx.def_kind(def_id);
        if !matches!(kind, DefKind::Fn | DefKind::AssocFn) {
            continue;
        }
        let is_method = tcx
            .opt_associated_item(def_id)
            .is_some_and(|item| item.is_method());
        if from_def(tcx, def_id).is_empty()
            && parameters(tcx, def_id, is_method).iter().all(Vec::is_empty)
        {
            continue;
        }
        let parent = tcx.parent(def_id);
        let in_struct = tcx.def_kind(parent) == (DefKind::Impl { of_trait: false })
            && tcx
                .type_of(parent)
                .instantiate_identity()
                .skip_norm_wip()
                .ty_adt_def()
                .is_some_and(|adt| adt.is_struct());
        if !in_struct {
            tcx.dcx().span_fatal(
                tcx.def_span(def_id),
                "Java method annotations are only supported in inherent impls of structs",
            );
        }
    }
}

/// Parameter annotations of a local function, without its receiver.
fn parameters(tcx: TyCtxt<'_>, def_id: DefId, is_method: bool) -> Vec<Vec<ClassAnnotation>> {
    let Some(body) = def_id
        .as_local()
        .and_then(|local| tcx.hir_maybe_body_owned_by(local))
    else {
        return Vec::new();
    };
    body.params
        .iter()
        .skip(usize::from(is_method))
        .map(|parameter| decode(tcx, def_id, tcx.hir_attrs(parameter.hir_id)))
        .collect()
}

pub(crate) fn from_def(tcx: TyCtxt<'_>, def_id: DefId) -> Vec<ClassAnnotation> {
    #[allow(deprecated)]
    let attributes = tcx.get_all_attrs(def_id);
    decode(tcx, def_id, attributes)
}

fn decode(
    tcx: TyCtxt<'_>,
    def_id: DefId,
    attributes: &[rustc_attr_ir::Attribute],
) -> Vec<ClassAnnotation> {
    let mut annotations = Vec::new();
    let mut types = FxHashSet::default();
    for attr in attributes {
        let path = attr.path();
        if path.len() != 2 || path[0].as_str() != "jvm_codegen" || path[1].as_str() != "annotation"
        {
            continue;
        }
        let annotation: ClassAnnotation = attr
            .value_str()
            .and_then(|value| serde_json::from_str(value.as_str()).ok())
            .unwrap_or_else(|| {
                tcx.dcx()
                    .span_fatal(tcx.def_span(def_id), "invalid JVM annotation metadata")
            });
        if annotation.retention == Retention::Source {
            continue;
        }
        if !types.insert(annotation.annotation.class.clone()) {
            tcx.dcx().span_fatal(
                tcx.def_span(def_id),
                "duplicate Java annotation type; use its repeatable container annotation",
            );
        }
        annotations.push(annotation);
    }
    annotations
}

/// `RuntimeVisibleParameterAnnotations` and its invisible counterpart.
pub(crate) fn parameter_attributes(
    parameters: &[Vec<ClassAnnotation>],
    cp: &mut InternedConstantPool,
) -> jvm_compiler_core::classfile::Result<Vec<Attribute>> {
    let mut visible = Vec::new();
    let mut invisible = Vec::new();
    for annotations in parameters {
        let (mut seen, mut hidden) = (Vec::new(), Vec::new());
        for attribute in attributes(annotations, cp)? {
            match attribute {
                Attribute::RuntimeVisibleAnnotations { annotations, .. } => seen = annotations,
                Attribute::RuntimeInvisibleAnnotations { annotations, .. } => hidden = annotations,
                _ => {}
            }
        }
        visible.push(ParameterAnnotation { annotations: seen });
        invisible.push(ParameterAnnotation {
            annotations: hidden,
        });
    }
    let used = |list: &[ParameterAnnotation]| list.iter().any(|item| !item.annotations.is_empty());
    let mut result = Vec::new();
    if used(&visible) {
        result.push(Attribute::RuntimeVisibleParameterAnnotations {
            name_index: cp.add_utf8("RuntimeVisibleParameterAnnotations")?,
            parameter_annotations: visible,
        });
    }
    if used(&invisible) {
        result.push(Attribute::RuntimeInvisibleParameterAnnotations {
            name_index: cp.add_utf8("RuntimeInvisibleParameterAnnotations")?,
            parameter_annotations: invisible,
        });
    }
    Ok(result)
}

/// Records which Java methods a class claims to implement, so that
/// `JVM_CHECK_CLASSPATH` can tell a wrong signature from a method Java left to
/// its default.
pub(crate) fn declare_java_overrides(target: &mut ClassAnnotations, overrides: Vec<String>) {
    let declarations = Arc::make_mut(target.get_or_insert_with(Default::default));
    declarations.class.push(ClassAnnotation {
        retention: Retention::Class,
        annotation: AnnotationData {
            class: "Lorg/rustlang/runtime/JavaOverrides;".to_string(),
            elements: vec![(
                "value".to_string(),
                Value::Array(overrides.into_iter().map(Value::String).collect()),
            )],
        },
    });
}

pub(crate) fn attributes(
    annotations: &[ClassAnnotation],
    cp: &mut InternedConstantPool,
) -> jvm_compiler_core::classfile::Result<Vec<Attribute>> {
    let mut visible = Vec::new();
    let mut invisible = Vec::new();
    for item in annotations {
        match item.retention {
            Retention::Runtime => visible.push(item.annotation.encode(cp)?),
            Retention::Class => invisible.push(item.annotation.encode(cp)?),
            Retention::Source => {}
        }
    }
    let mut attributes = Vec::new();
    if !visible.is_empty() {
        attributes.push(Attribute::RuntimeVisibleAnnotations {
            name_index: cp.add_utf8("RuntimeVisibleAnnotations")?,
            annotations: visible,
        });
    }
    if !invisible.is_empty() {
        attributes.push(Attribute::RuntimeInvisibleAnnotations {
            name_index: cp.add_utf8("RuntimeInvisibleAnnotations")?,
            annotations: invisible,
        });
    }
    Ok(attributes)
}

impl AnnotationData {
    fn encode(
        &self,
        cp: &mut InternedConstantPool,
    ) -> jvm_compiler_core::classfile::Result<Annotation> {
        Ok(Annotation {
            type_index: cp.add_utf8(&self.class)?,
            elements: self
                .elements
                .iter()
                .map(|(name, value)| {
                    Ok(AnnotationValuePair {
                        name_index: cp.add_utf8(name)?,
                        value: value.encode(cp)?,
                    })
                })
                .collect::<jvm_compiler_core::classfile::Result<_>>()?,
        })
    }
}

impl Value {
    fn encode(
        &self,
        cp: &mut InternedConstantPool,
    ) -> jvm_compiler_core::classfile::Result<AnnotationElement> {
        use AnnotationElement as E;
        Ok(match self {
            Self::Byte(v) => E::Byte {
                const_value_index: cp.add_integer((*v).into())?,
            },
            Self::Short(v) => E::Short {
                const_value_index: cp.add_integer((*v).into())?,
            },
            Self::Int(v) => E::Int {
                const_value_index: cp.add_integer(*v)?,
            },
            Self::Long(v) => E::Long {
                const_value_index: cp.add_long(*v)?,
            },
            Self::Float(v) => E::Float {
                const_value_index: cp.add_float(f32::from_bits(*v))?,
            },
            Self::Double(v) => E::Double {
                const_value_index: cp.add_double(f64::from_bits(*v))?,
            },
            Self::Boolean(v) => E::Boolean {
                const_value_index: cp.add_integer((*v).into())?,
            },
            Self::Char(v) => E::Char {
                const_value_index: cp.add_integer((*v).into())?,
            },
            Self::String(v) => E::String {
                const_value_index: cp.add_utf8(v)?,
            },
            Self::Class(v) => E::Class {
                class_info_index: cp.add_utf8(v)?,
            },
            Self::Enum { class, constant } => E::Enum {
                type_name_index: cp.add_utf8(class)?,
                const_name_index: cp.add_utf8(constant)?,
            },
            Self::Annotation(v) => E::Annotation {
                annotation: v.encode(cp)?,
            },
            Self::Array(values) => E::Array {
                values: values
                    .iter()
                    .map(|v| v.encode(cp))
                    .collect::<jvm_compiler_core::classfile::Result<_>>()?,
            },
        })
    }
}
