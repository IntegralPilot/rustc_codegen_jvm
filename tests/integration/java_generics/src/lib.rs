//! Typed Rust signatures over Java's erased generics.
#![feature(extern_types, register_tool)]
#![register_tool(jvm_codegen)]

#[jvm::class("java.lang.String")]
impl JString {
    #[jvm::method]
    fn length(&self) -> i32 {}
}

#[jvm::class("java.util.ArrayList")]
impl ArrayList {
    #[jvm::method]
    fn add(&self, #[jvm::erased] value: *const JString) -> bool {}

    #[jvm::method]
    #[jvm::erased]
    fn get(&self, index: i32) -> *const JString {}
}

#[jvm::interface("java.util.function.Function")]
pub trait Function {
    #[jvm::erased]
    fn apply(&mut self, #[jvm::erased] value: *const JString) -> *const JString;
}

struct Longest {
    value: *const JString,
}

impl Function for Longest {
    fn apply(&mut self, value: *const JString) -> *const JString {
        // SAFETY: Java passes live strings.
        unsafe {
            if self.value.is_null() || (*value).length() > (*self.value).length() {
                self.value = value;
            }
        }
        self.value
    }
}

pub fn longest() -> &'static mut dyn Function {
    Box::leak(Box::new(Longest {
        value: core::ptr::null::<u8>() as *const JString,
    }))
}

/// Calls a Java implementation through its erased descriptor.
pub fn applied_length(function: &mut dyn Function, value: *const JString) -> i32 {
    let result = function.apply(value);
    // SAFETY: the implementation returns a live string.
    unsafe { (*result).length() }
}

pub fn last_length(list: &ArrayList, value: *const JString) -> i32 {
    list.add(value);
    let last = list.get(0);
    // SAFETY: the list holds the string just added.
    unsafe { (*last).length() }
}
