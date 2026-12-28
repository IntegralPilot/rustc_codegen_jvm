//! Java mixin classfiles and the access interfaces their Rust bodies use.
use super::*;
use crate::annotations::ClassAnnotation;
use crate::mixins::{Body, Field, Method, Mixin};
use jvm::attributes::ParameterAnnotation;

/// Returns the mixin class and, for class mixins with instance members, the
/// access interface it implements.
pub(in crate::lower2) fn create_mixin_classfiles(
    mixin: &Mixin,
) -> jvm::Result<Vec<(String, Vec<u8>)>> {
    let mut cp = InternedConstantPool::default();
    let this_class = cp.add_class(&mixin.class)?;
    let super_class = cp.add_class("java/lang/Object")?;

    let mut fields = Vec::new();
    for field in &mixin.fields {
        fields.push(jvm::Field {
            access_flags: if field.public {
                FieldAccessFlags::PUBLIC
            } else {
                FieldAccessFlags::PRIVATE
            },
            name_index: cp.add_utf8(&field.name)?,
            descriptor_index: cp.add_utf8(field.ty.to_jvm_descriptor())?,
            field_type: oomir_type_to_ristretto_field_type(&field.ty),
            attributes: crate::annotations::attributes(&field.annotations, &mut cp)?,
        });
    }

    let mut methods = Vec::new();
    for method in &mixin.methods {
        methods.push(create_method(&mut cp, mixin, method)?);
    }

    let mut bridges = Vec::new();
    if !mixin.interface {
        for field in &mixin.fields {
            bridges.extend(create_field_bridges(&mut cp, mixin, field, &mut methods)?);
        }
        for method in &mixin.methods {
            if matches!(method.body, Body::Shadow) {
                bridges.push(create_shadow_bridge(&mut cp, mixin, method, &mut methods)?);
            }
        }
    }
    let needs_access = !mixin.interface
        && (!bridges.is_empty()
            || mixin
                .methods
                .iter()
                .any(|method| !method.signature.is_static));

    let interfaces = if needs_access {
        vec![cp.add_class(&mixin.access)?]
    } else {
        Vec::new()
    };
    let attributes = crate::annotations::attributes(&mixin.annotations, &mut cp)?;
    let class_file = ClassFile {
        code_source_url: None,
        version: Version::Java8 { minor: 0 },
        constant_pool: cp.into_inner(),
        access_flags: if mixin.interface {
            ClassAccessFlags::PUBLIC | ClassAccessFlags::INTERFACE | ClassAccessFlags::ABSTRACT
        } else {
            ClassAccessFlags::PUBLIC | ClassAccessFlags::SUPER
        },
        this_class,
        super_class,
        interfaces,
        fields,
        methods,
        attributes,
    };
    let mut classes = vec![(mixin.class.clone(), serialize(class_file, &mixin.class)?)];
    if needs_access {
        classes.push((mixin.access.clone(), access_interface(mixin, &bridges)?));
    }
    Ok(classes)
}

fn serialize(class_file: ClassFile, name: &str) -> jvm::Result<Vec<u8>> {
    verify_no_duplicate_constants(&class_file)?;
    crate::lower2::output::serialize_class_file(&class_file, &format!("Mixin {name}"))
}

fn access_interface(mixin: &Mixin, bridges: &[(String, String)]) -> jvm::Result<Vec<u8>> {
    let mut cp = InternedConstantPool::default();
    let this_class = cp.add_class(&mixin.access)?;
    let super_class = cp.add_class("java/lang/Object")?;
    let mut methods = Vec::new();
    for (name, descriptor) in bridges {
        methods.push(jvm::Method {
            access_flags: MethodAccessFlags::PUBLIC | MethodAccessFlags::ABSTRACT,
            name_index: cp.add_utf8(name)?,
            descriptor_index: cp.add_utf8(descriptor)?,
            attributes: Vec::new(),
        });
    }
    let class_file = ClassFile {
        code_source_url: None,
        version: Version::Java8 { minor: 0 },
        constant_pool: cp.into_inner(),
        access_flags: ClassAccessFlags::PUBLIC
            | ClassAccessFlags::INTERFACE
            | ClassAccessFlags::ABSTRACT,
        this_class,
        super_class,
        interfaces: Vec::new(),
        fields: Vec::new(),
        methods,
        attributes: Vec::new(),
    };
    serialize(class_file, &mixin.access)
}

fn parameter_slots(signature: &Signature, first: u16) -> jvm::Result<(Vec<Instruction>, u16)> {
    let mut instructions = Vec::new();
    let mut local = first;
    for (_, ty) in &signature.params {
        instructions.push(get_load_instruction(ty, local)?);
        local += get_type_size(ty);
    }
    Ok((instructions, local))
}

fn descriptor(signature: &Signature) -> String {
    signature.to_jvm_descriptor_with_explicit_params()
}

fn parameter_annotation_attributes(
    cp: &mut InternedConstantPool,
    parameters: &[Vec<ClassAnnotation>],
) -> jvm::Result<Vec<Attribute>> {
    let mut visible = Vec::new();
    let mut invisible = Vec::new();
    for annotations in parameters {
        let (mut seen, mut hidden) = (Vec::new(), Vec::new());
        for attribute in crate::annotations::attributes(annotations, cp)? {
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
    let mut attributes = Vec::new();
    if used(&visible) {
        attributes.push(Attribute::RuntimeVisibleParameterAnnotations {
            name_index: cp.add_utf8("RuntimeVisibleParameterAnnotations")?,
            parameter_annotations: visible,
        });
    }
    if used(&invisible) {
        attributes.push(Attribute::RuntimeInvisibleParameterAnnotations {
            name_index: cp.add_utf8("RuntimeInvisibleParameterAnnotations")?,
            parameter_annotations: invisible,
        });
    }
    Ok(attributes)
}

fn assertion_error(cp: &mut InternedConstantPool) -> jvm::Result<Vec<Instruction>> {
    let class = cp.add_class("java/lang/AssertionError")?;
    let init = cp.add_method_ref(class, "<init>", "()V")?;
    Ok(vec![
        Instruction::New(class),
        Instruction::Dup,
        Instruction::Invokespecial(init),
        Instruction::Athrow,
    ])
}

fn create_method(
    cp: &mut InternedConstantPool,
    mixin: &Mixin,
    method: &Method,
) -> jvm::Result<jvm::Method> {
    let is_static = method.signature.is_static;
    let method_descriptor = descriptor(&method.signature);
    let mut access = if method.public {
        MethodAccessFlags::PUBLIC
    } else {
        MethodAccessFlags::PRIVATE
    };
    if is_static {
        access |= MethodAccessFlags::STATIC;
    }
    let first = u16::from(!is_static);
    let (mut loads, locals) = parameter_slots(&method.signature, first)?;

    let code = match &method.body {
        Body::Handler {
            owner,
            name,
            has_self,
        } => {
            let mut target = method.signature.clone();
            if *has_self {
                target
                    .params
                    .insert(0, ("self".into(), Type::Class(mixin.access.clone())));
                loads.insert(0, Instruction::Aload_0);
            }
            let owner = cp.add_class(owner)?;
            let target = cp.add_method_ref(owner, name, &descriptor(&target))?;
            loads.push(Instruction::Invokestatic(target));
            loads.push(return_instruction_for_type(&method.signature.ret));
            Some(loads)
        }
        Body::Shadow | Body::StaticAccessor => Some(assertion_error(cp)?),
        Body::Abstract => {
            access |= MethodAccessFlags::ABSTRACT;
            None
        }
    };

    let mut attributes = Vec::new();
    if let Some(code) = code {
        attributes.push(code_attribute_for_descriptor(
            cp,
            locals,
            code,
            &method_descriptor,
            is_static,
            Some(&mixin.class),
            &method.name,
        )?);
    }
    attributes.extend(crate::annotations::attributes(&method.annotations, cp)?);
    attributes.extend(parameter_annotation_attributes(cp, &method.parameters)?);
    Ok(jvm::Method {
        access_flags: access,
        name_index: cp.add_utf8(&method.name)?,
        descriptor_index: cp.add_utf8(&method_descriptor)?,
        attributes,
    })
}

/// A public instance method added to the mixin for its access interface.
fn bridge(
    cp: &mut InternedConstantPool,
    mixin: &Mixin,
    name: &str,
    method_descriptor: &str,
    locals: u16,
    code: Vec<Instruction>,
) -> jvm::Result<jvm::Method> {
    let code = code_attribute_for_descriptor(
        cp,
        locals,
        code,
        method_descriptor,
        false,
        Some(&mixin.class),
        name,
    )?;
    Ok(jvm::Method {
        access_flags: MethodAccessFlags::PUBLIC,
        name_index: cp.add_utf8(name)?,
        descriptor_index: cp.add_utf8(method_descriptor)?,
        attributes: vec![code],
    })
}

fn create_field_bridges(
    cp: &mut InternedConstantPool,
    mixin: &Mixin,
    field: &Field,
    methods: &mut Vec<jvm::Method>,
) -> jvm::Result<[(String, String); 2]> {
    let prefix = format!("rust${}", mixin.class.replace(['/', '$'], "_"));
    let ty = field.ty.to_jvm_descriptor();
    let class = cp.add_class(&mixin.class)?;
    let target = cp.add_field_ref(class, &field.name, &ty)?;

    let getter = (format!("{prefix}$get${}", field.name), format!("(){ty}"));
    methods.push(bridge(
        cp,
        mixin,
        &getter.0,
        &getter.1,
        1,
        vec![
            Instruction::Aload_0,
            Instruction::Getfield(target),
            return_instruction_for_type(&field.ty),
        ],
    )?);
    let setter = (format!("{prefix}$set${}", field.name), format!("({ty})V"));
    methods.push(bridge(
        cp,
        mixin,
        &setter.0,
        &setter.1,
        1 + get_type_size(&field.ty),
        vec![
            Instruction::Aload_0,
            get_load_instruction(&field.ty, 1)?,
            Instruction::Putfield(target),
            Instruction::Return,
        ],
    )?);
    Ok([getter, setter])
}

fn create_shadow_bridge(
    cp: &mut InternedConstantPool,
    mixin: &Mixin,
    method: &Method,
    methods: &mut Vec<jvm::Method>,
) -> jvm::Result<(String, String)> {
    let method_descriptor = descriptor(&method.signature);
    let class = cp.add_class(&mixin.class)?;
    let target = cp.add_method_ref(class, &method.name, &method_descriptor)?;
    let (mut code, locals) = parameter_slots(&method.signature, 1)?;
    code.insert(0, Instruction::Aload_0);
    // As javac does: private members are called directly, others dispatch.
    code.push(if method.public {
        Instruction::Invokevirtual(target)
    } else {
        Instruction::Invokespecial(target)
    });
    code.push(return_instruction_for_type(&method.signature.ret));
    let name = format!("rust$call${}", method.name);
    methods.push(bridge(cp, mixin, &name, &method_descriptor, locals, code)?);
    Ok((name, method_descriptor))
}
