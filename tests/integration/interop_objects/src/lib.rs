//! Rust objects handed to Java APIs.
#![feature(extern_types, register_tool)]
#![register_tool(jvm_codegen)]

#[jvm::interface("java.lang.Runnable")]
pub trait Runnable {
    fn run(&mut self);
}

#[jvm::static_method(class = "Main", name = "ran")]
fn ran() {}

/// No fields: still a distinct Java object, never `null`.
pub struct Empty;

impl Runnable for Empty {
    fn run(&mut self) {
        ran();
    }
}

#[jvm::static_method(class = "Main", name = "accept")]
fn accept(value: &mut dyn Runnable) {}

#[jvm::static_method(class = "Main", name = "acceptBox")]
fn accept_box(value: Box<dyn Runnable>) {}

#[jvm::static_method(class = "Main", name = "supply")]
fn supply() -> Box<dyn Runnable> {}

#[jvm::static_field(class = "Main", name = "field")]
fn read_field() -> *mut dyn Runnable {}

#[jvm::static_field(class = "Main", name = "field")]
fn write_field(value: *mut dyn Runnable) {}

pub fn leaked_empty() {
    accept(Box::leak(Box::new(Empty)));
}

pub fn boxed_empty() {
    accept_box(Box::new(Empty));
}

pub fn run_supplied() {
    supply().run();
}

pub fn run_field() {
    unsafe { (&mut *read_field()).run() };
    write_field(Box::leak(Box::new(Empty)));
}

pub fn leaked_then_coerced() {
    let empty: &'static mut Empty = Box::leak(Box::new(Empty));
    accept(empty);
}

pub trait Factory {
    fn make(&mut self) -> &'static mut dyn Runnable;
}

struct EmptyFactory;

impl Factory for EmptyFactory {
    fn make(&mut self) -> &'static mut dyn Runnable {
        Box::leak(Box::new(Empty))
    }
}

pub fn from_factory() {
    let factory: &mut dyn Factory = Box::leak(Box::new(EmptyFactory));
    accept(factory.make());
}

pub fn borrowed_empty() {
    accept(&mut Empty);
}
