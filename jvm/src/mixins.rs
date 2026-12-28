//! Java mixin declarations.
//!
//! A mixin is described to the backend rather than lowered as a Rust type: the
//! backend writes the mixin class itself, holding only the declared members.
//! Handler bodies stay ordinary Rust functions outside the mixin package, so
//! nothing in them depends on the class that Mixin merges into its target.
//! Inside a class mixin `Self` is a generated access interface which the mixin
//! class implements; it is how a body reaches the mixin's fields and shadows.

use super::*;
use serde_json::{Value, json};
use syn::{ImplItemFn, ItemImpl, ItemStruct, Visibility, parse_quote};

pub(super) fn is_jvm_attribute(attribute: &Attribute, name: &str) -> bool {
    let segments = &attribute.path().segments;
    match segments.len() {
        1 => segments[0].ident == name,
        2 => {
            (segments[0].ident == "jvm" || segments[0].ident == "rcj") && segments[1].ident == name
        }
        _ => false,
    }
}

/// The Java-facing metadata written on one declaration.
struct Declared {
    annotations: Vec<Value>,
    name: Option<String>,
    shadow: bool,
}

/// Removes `#[jvm::annotation]` and `#[jvm::name]` from a declaration.
fn take_declared(attributes: &mut Vec<Attribute>) -> syn::Result<Declared> {
    let mut declared = Declared {
        annotations: Vec::new(),
        name: None,
        shadow: false,
    };
    let mut kept = Vec::new();
    for attribute in attributes.drain(..) {
        if is_jvm_attribute(&attribute, "annotation") {
            let tokens = attribute.meta.require_list()?.tokens.clone();
            let parsed = annotations::parse(tokens)?;
            let class = parsed["annotation"]["class"].as_str().unwrap_or_default();
            // `Lorg/spongepowered/asm/mixin/Shadow;`
            let simple = class
                .trim_end_matches(';')
                .rsplit(['/', '$', 'L'])
                .next()
                .unwrap_or_default();
            declared.shadow |= simple == "Shadow";
            declared.annotations.push(parsed);
        } else if is_jvm_attribute(&attribute, "name") {
            let name: LitStr = attribute.parse_args()?;
            let value = nonempty(&name, "member name")?;
            if value.contains(['.', ';', '[', '/', '<', '>']) {
                return Err(syn::Error::new_spanned(name, "invalid JVM member name"));
            }
            if declared.name.replace(value).is_some() {
                return Err(syn::Error::new_spanned(attribute, "duplicate JVM name"));
            }
        } else {
            kept.push(attribute);
        }
    }
    *attributes = kept;
    Ok(declared)
}

fn mixin_class(args: TokenStream2) -> syn::Result<String> {
    let name: LitStr = syn::parse2(args)?;
    let class = normalize_class(&nonempty(&name, "mixin class name")?);
    if !class.contains('/') {
        return Err(syn::Error::new_spanned(
            name,
            "a mixin class needs a package, such as \"example.mixin.ExampleMixin\"",
        ));
    }
    Ok(class)
}

fn member_prefix(class: &str) -> String {
    format!("rust${}", class.replace(['/', '$'], "_"))
}

fn marker_name(ident: &Ident) -> Ident {
    format_ident!("__JvmMixin{}", ident)
}

fn string_literal(value: &Value) -> LitStr {
    LitStr::new(&value.to_string(), Span::call_site())
}

pub(super) fn expand(args: TokenStream2, item: TokenStream2) -> syn::Result<TokenStream2> {
    if let Ok(item) = syn::parse2::<ItemStruct>(item.clone()) {
        return expand_struct(mixin_class(args)?, item);
    }
    let block: ItemImpl = syn::parse2(item).map_err(|error| {
        syn::Error::new(
            error.span(),
            "#[jvm::mixin] requires a struct or an inherent impl",
        )
    })?;
    if !args.is_empty() {
        return Err(syn::Error::new_spanned(
            args,
            "the mixin class name belongs on the struct declaration",
        ));
    }
    expand_methods(block)
}

fn expand_struct(class: String, mut item: ItemStruct) -> syn::Result<TokenStream2> {
    if !item.generics.params.is_empty() {
        return Err(syn::Error::new_spanned(
            item.generics,
            "a mixin cannot be generic",
        ));
    }
    let crate_name = std::env::var("CARGO_CRATE_NAME").unwrap_or_else(|_| "rust".into());
    // Not under the crate's own name: the linker tells crates apart by that root.
    let access = format!("rust_mixin_access/{crate_name}/{class}");
    let prefix = member_prefix(&class);
    let annotations = take_declared(&mut item.attrs)?.annotations;
    let ident = item.ident.clone();
    let visibility = item.vis.clone();

    let mut fields = Vec::new();
    let mut accessors = Vec::new();
    match &mut item.fields {
        syn::Fields::Unit => {}
        syn::Fields::Named(named) => {
            for field in &mut named.named {
                let declared = take_declared(&mut field.attrs)?;
                let rust = field.ident.clone().expect("named field");
                let java = declared.name.unwrap_or_else(|| raw_ident_name(&rust));
                let ty = field.ty.clone();
                let public = matches!(field.vis, Visibility::Public(_));
                fields.push(json!({
                    "name": java,
                    "public": public,
                    "annotations": declared.annotations,
                }));
                let getter = rust.clone();
                let setter = format_ident!("set_{}", raw_ident_name(&rust));
                let signatures: [(Signature, String); 2] = [
                    (
                        parse_quote!(fn #getter(&self) -> #ty),
                        format!("jvm:virtual:{prefix}$get${java}"),
                    ),
                    (
                        parse_quote!(fn #setter(&self, value: #ty)),
                        format!("jvm:virtual:{prefix}$set${java}"),
                    ),
                ];
                let concrete: Type = parse_quote!(#ident);
                for (signature, link) in signatures {
                    let body = wrapper_body(&signature, &link, Some(&concrete), None)?;
                    accessors.push(quote!(#[allow(dead_code)] pub #signature #body));
                }
                // The marker keeps the declared types for the backend.
                field.vis = parse_quote!(pub);
            }
        }
        syn::Fields::Unnamed(_) => {
            return Err(syn::Error::new_spanned(
                &item.fields,
                "mixin fields need names",
            ));
        }
    }

    let description = string_literal(&json!({
        "class": class,
        "interface": false,
        "annotations": annotations,
        "fields": fields,
    }));
    item.ident = marker_name(&ident);
    item.vis = parse_quote!(pub);
    let link = format!("jvm:interface:{access}");
    Ok(quote! {
        #[doc(hidden)]
        #[allow(dead_code, non_camel_case_types, non_snake_case)]
        #[jvm_codegen::mixin = #description]
        #item

        unsafe extern "C" {
            #[link_name = #link]
            #visibility type #ident;
        }

        impl #ident {
            #(#accessors)*
        }
    })
}

/// One method of a mixin after its Java metadata has been removed.
struct Method {
    function: ImplItemFn,
    declared: Declared,
    parameters: Vec<Vec<Value>>,
    java_name: String,
    public: bool,
    has_self: bool,
}

fn take_method(mut function: ImplItemFn) -> syn::Result<Method> {
    let declared = take_declared(&mut function.attrs)?;
    let signature = &mut function.sig;
    if let Some(asyncness) = &signature.asyncness {
        return Err(syn::Error::new_spanned(
            asyncness,
            "mixin methods cannot be `async`",
        ));
    }
    if !signature.generics.params.is_empty() || signature.generics.where_clause.is_some() {
        return Err(syn::Error::new_spanned(
            &signature.generics,
            "mixin methods cannot be generic",
        ));
    }
    let mut parameters = Vec::new();
    let mut has_self = false;
    for input in &mut signature.inputs {
        match input {
            FnArg::Receiver(receiver) => {
                validate_receiver(receiver)?;
                has_self = true;
            }
            FnArg::Typed(typed) => {
                let parameter = take_declared(&mut typed.attrs)?;
                if let Some(name) = parameter.name {
                    return Err(syn::Error::new_spanned(
                        typed,
                        format!("parameters cannot be renamed to `{name}`"),
                    ));
                }
                parameters.push(parameter.annotations);
            }
        }
    }
    let java_name = declared
        .name
        .clone()
        .unwrap_or_else(|| raw_ident_name(&signature.ident));
    let public = matches!(function.vis, Visibility::Public(_));
    Ok(Method {
        function,
        declared,
        parameters,
        java_name,
        public,
        has_self,
    })
}

impl Method {
    fn attribute(&self, kind: &str) -> Attribute {
        let description = string_literal(&json!({
            "name": self.java_name,
            "kind": kind,
            "public": self.public,
            "annotations": self.declared.annotations,
            "parameters": self.parameters,
        }));
        parse_quote!(#[jvm_codegen::mixin_method = #description])
    }

    /// A signature-only function which tells the backend a member's JVM shape.
    fn specification(&self, kind: &str) -> ImplItemFn {
        let mut specification = self.function.clone();
        specification.sig.ident = format_ident!("__jvm_spec_{}", self.function.sig.ident);
        specification.vis = parse_quote!(pub);
        specification.block = parse_quote!({ unimplemented!() });
        specification.attrs = vec![
            parse_quote!(#[doc(hidden)]),
            parse_quote!(#[allow(dead_code, unused_variables, non_snake_case)]),
            self.attribute(kind),
        ];
        specification
    }

    fn binding(&self, link: &str, concrete: &Type) -> syn::Result<ImplItemFn> {
        let mut binding = self.function.clone();
        binding.vis = parse_quote!(pub);
        binding.attrs.push(parse_quote!(#[allow(dead_code)]));
        binding.block = wrapper_body(&binding.sig, link, Some(concrete), None)?;
        Ok(binding)
    }
}

fn methods_of(block: &mut ItemImpl) -> syn::Result<Vec<Method>> {
    let mut methods = Vec::new();
    for item in std::mem::take(&mut block.items) {
        match item {
            ImplItem::Fn(function) => methods.push(take_method(function)?),
            other => block.items.push(other),
        }
    }
    Ok(methods)
}

fn expand_methods(mut block: ItemImpl) -> syn::Result<TokenStream2> {
    let concrete = concrete_impl_type(&block)?;
    for mut method in methods_of(&mut block)? {
        if method.public && !method.has_self {
            return Err(syn::Error::new_spanned(
                &method.function.sig,
                "Mixin rejects non-private static methods; remove `pub`",
            ));
        }
        if method.declared.shadow {
            if !method.function.block.stmts.is_empty() {
                return Err(syn::Error::new_spanned(
                    &method.function.block,
                    "a shadow method has no body",
                ));
            }
            if !method.has_self {
                return Err(syn::Error::new_spanned(
                    &method.function.sig,
                    "static shadows cannot be reached from Rust; use an interface mixin",
                ));
            }
            // The bridge name depends on the mixin class, which only the
            // backend knows here, so it is derived from the access type.
            let link = format!("jvm:virtual:rust$call${}", method.java_name);
            let specification = method.specification("shadow");
            block
                .items
                .push(ImplItem::Fn(method.binding(&link, &concrete)?));
            block.items.push(ImplItem::Fn(specification));
        } else {
            let attribute = method.attribute("handler");
            method.function.vis = parse_quote!(pub);
            method
                .function
                .attrs
                .push(parse_quote!(#[allow(dead_code, non_snake_case)]));
            method.function.attrs.push(attribute);
            block.items.push(ImplItem::Fn(method.function));
        }
    }
    Ok(quote!(#block))
}

pub(super) fn expand_interface(
    args: TokenStream2,
    item: TokenStream2,
) -> syn::Result<TokenStream2> {
    let class = mixin_class(args)?;
    let mut block: ItemImpl = syn::parse2(item).map_err(|error| {
        syn::Error::new(
            error.span(),
            "#[jvm::mixin_interface] requires an inherent impl",
        )
    })?;
    let concrete = concrete_impl_type(&block)?;
    let ident = declared_type_ident(&block)?;
    let annotations = take_declared(&mut block.attrs)?.annotations;
    for method in methods_of(&mut block)? {
        if !method.function.block.stmts.is_empty() {
            return Err(syn::Error::new_spanned(
                &method.function.block,
                "interface mixin methods have no body; Mixin generates it",
            ));
        }
        let name = &method.java_name;
        let (link, kind) = if method.has_self {
            (format!("jvm:virtual:{name}"), "abstract")
        } else {
            (format!("jvm:static-interface:{class}:{name}"), "static")
        };
        // Java interface members are public whatever Rust says.
        let method = Method {
            public: true,
            ..method
        };
        block
            .items
            .push(ImplItem::Fn(method.binding(&link, &concrete)?));
        block.items.push(ImplItem::Fn(method.specification(kind)));
    }

    let description = string_literal(&json!({
        "class": class,
        "interface": true,
        "annotations": annotations,
        "fields": [],
    }));
    let marker = marker_name(&ident);
    let link = format!("jvm:interface:{class}");
    Ok(quote! {
        #[doc(hidden)]
        #[allow(dead_code, non_camel_case_types)]
        #[jvm_codegen::mixin = #description]
        pub struct #marker;

        unsafe extern "C" {
            #[link_name = #link]
            pub type #ident;
        }

        #block
    })
}
