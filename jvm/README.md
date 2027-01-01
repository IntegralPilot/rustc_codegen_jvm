# `rcj`

Attribute macros for calling foreign JVM classes from Rust.

This only works with [`rustc_codegen_jvm`](https://github.com/IntegralPilot/rustc_codegen_jvm), and is not intended for use with JNI.

## Get

### From upstream

```toml
[dependencies]
jvm = { package = "rcj", git = "https://github.com/IntegralPilot/rustc_codegen_jvm" }
```

### From crates.io

```toml
[dependencies]
jvm = { package = "rcj", version = "0.1" }
```

## Example

```rust,ignore
#![feature(extern_types)]

#[jvm::class("java.time.LocalDate", rename_all = "camelCase")]
impl LocalDate {
    #[jvm::static_method]
    pub fn of(year: i32, month: i32, day: i32) -> *mut Self {}

    // Inferred as the JVM method getYear.
    #[jvm::method]
    pub fn get_year(&self) -> i32 {}
}

#[jvm::class("Main.Counter", rename_all = "camelCase")]
impl Counter {
    #[jvm::constructor]
    pub fn new(value: i32) -> *mut Self {}

    #[jvm::field]
    pub fn value(&self) -> i32 {}

    // set_value is inferred as the field value.
    #[jvm::field]
    pub fn set_value(&mut self, value: i32) {}

    // Named options keep cross-class bindings unambiguous.
    #[jvm::static_field(class = "Main")]
    pub fn shared_count() -> i32 {}
}
```

Dots before the first capitalized name separate packages; later dots denote
nested classes. Use JVM `/` and `$` spelling for names that do not follow Java
capitalization conventions.

## Interfaces

Declare foreign interfaces with `#[jvm::interface]` so the backend knows which
invocation opcode and constant-pool entry to use without inspecting a classpath:

```rust,ignore
#![feature(extern_types)]

#[jvm::interface("java.util.Comparator", rename_all = "camelCase")]
impl Comparator {
    #[jvm::static_method]
    pub fn natural_order() -> *mut Self {}

    #[jvm::method]
    pub fn reversed(&self) -> *mut Self {}
}
```

Instance methods, including default methods, use `invokeinterface`. Static
methods use `invokestatic` with an interface method reference. Outside an
interface declaration, add `interface = true` to `#[jvm::static_method]` or to a
named `#[jvm::bindings("java.util.Comparator", interface = true)]` impl containing
static interface bindings. An explicitly different owner in such an impl keeps
its own class/interface choice.

Both declaration attributes also accept opaque unit structs and foreign types.
The raw forms are `#[link_name = "jvm:interface:java/util/Comparator"]` on an
extern type and `jvm:static-interface:<owner>:<method>[:<descriptor>]` on a static
function import. Instance imports keep `jvm:virtual:<method>[:<descriptor>]`;
the receiver's declared type determines class versus interface dispatch.

`#[jvm::constructor]` is for classes and emits `new`, `dup`, and `invokespecial`.
Interfaces cannot have constructors or instance fields. General `invokespecial`
calls to superclass or interface-default implementations are not exposed;
ordinary default-method calls use normal interface dispatch.

If you want to have multiple `impl` blocks, you need to use `#[jvm::bindings]` on subsequent blocks so the type is not declared
twice:

```rust,ignore
#![feature(extern_types)]

#[jvm::class("java.lang.StringBuilder")]
impl StringBuilder {}

#[jvm::bindings(rename_all = "camelCase")]
impl StringBuilder {
    #[jvm::method]
    pub fn append_code_point(&mut self, code_point: i32) -> *mut Self {}
}
```

## Java generics

Java erases type parameters, so a generic method's descriptor says `Object`
(or the bound). `#[jvm::erased]` marks a parameter or return value whose Rust
type is more precise than that; `#[jvm::erased("java.lang.Number")]` names the
bound. It works on class bindings and on `#[jvm::interface]` methods. Values are
checked as they cross into Rust.

```rust,ignore
#[jvm::interface("java.util.function.Function")]
pub trait Function {
    #[jvm::erased]
    fn apply(&mut self, #[jvm::erased] value: *const JString) -> *const JString;
}
```

## Mixins

A Fabric/Sponge mixin is a struct (its fields) plus one impl (its methods).
The crate needs `#![feature(extern_types, register_tool)]` and
`#![register_tool(jvm_codegen)]`. `Target` stands for a binding declared with
`#[jvm::class]`.

```rust,ignore
#[jvm::mixin("com.example.mixin.TitleScreenMixin")]
#[jvm::annotation("org.spongepowered.asm.mixin.Mixin", value = [class("net.minecraft.client.gui.screens.TitleScreen")], retention = "class")]
pub struct TitleScreenMixin {
    #[jvm::annotation("org.spongepowered.asm.mixin.Unique")]
    opened: i32,
}

#[jvm::mixin]
impl TitleScreenMixin {
    #[jvm::annotation("org.spongepowered.asm.mixin.injection.Inject", method = ["init"], at = [annotation("org.spongepowered.asm.mixin.injection.At", value = "HEAD")])]
    #[jvm::name("example$init")]
    fn on_init(&self, info: *const CallbackInfo) {
        self.set_opened(self.opened() + 1);
    }
}
```

- `fn` is a private handler and `pub fn` a public one; `#[jvm::name]` sets the
  exact JVM name. A method without `self` is static.
- The body is ordinary Rust compiled outside the mixin package. `self` is not
  the mixin class: reach fields through the generated `opened()`/`set_opened()`.
- `#[jvm::annotation("...Shadow")]` on a field or an empty method shadows a
  target member. Static shadows are not supported.
- `#[jvm::mixin_interface("pkg.Name")]` on an impl with empty bodies declares an
  interface mixin, for `@Accessor` and `@Invoker`.
- Fields, parameters and return values are limited to primitives and references
  to `#[jvm::class]` types.
- The mixin package must not be inside the crate's own package.
- Annotations are written with `#[jvm::annotation]` and work on structs, struct
  fields, inherent methods and their parameters.

## Checks at link time

Set these in the environment of the build:

- `JVM_CHECK_CLASSPATH=a.jar:b.jar` checks every reference leaving the jar
  (bindings, interface implementations, `@Shadow` and injector targets), and every
  method declared in a `#[jvm::interface]` trait you implement, against
  that classpath and fails the build on a mismatch. Needs JDK 24 or newer.
- `JVM_SHRINK=1` drops the standard library classes and methods nothing in the
  jar can reach. Java code that calls into `org.rustlang.std`, `core` or `alloc`
  directly, without any Rust code doing so, should not use it.
