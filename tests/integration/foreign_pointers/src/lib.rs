//! Pointers to Java objects behave like any other Rust pointer.
#![feature(extern_types, register_tool)]
#![register_tool(jvm_codegen)]
#![allow(ambiguous_wide_pointer_comparisons)]

#[jvm::class("java.lang.String")]
pub struct JString;

pub fn null_pointer() -> *const JString {
    core::ptr::null::<u8>() as *const JString
}

pub fn is_null(value: *const JString) -> bool {
    value.is_null()
}

pub fn same(left: *const JString, right: *const JString) -> bool {
    left == right
}

pub fn same_by_ptr_eq(left: *const JString, right: *const JString) -> bool {
    core::ptr::eq(left, right)
}

pub fn through_as_ref(value: *const JString) -> *const JString {
    match unsafe { value.as_ref() } {
        Some(value) => value,
        None => null_pointer(),
    }
}

pub fn through_bytes(value: *const JString) -> *const JString {
    value.cast::<u8>() as *const JString
}

pub fn same_bytes(left: *const JString, right: *const JString) -> bool {
    left.cast::<u8>() == right.cast::<u8>()
}
