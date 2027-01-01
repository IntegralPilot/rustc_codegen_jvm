//! Null pointers to Java objects, and arrays of them.
#![feature(extern_types, register_tool)]
#![register_tool(jvm_codegen)]

#[jvm::class("Main.Key")]
impl Key {
    #[jvm::static_method("of")]
    fn of(id: i32) -> *const Self {}

    #[jvm::method("id")]
    fn id(&self) -> i32 {}
}

#[jvm::interface("Main.Subscription")]
impl Subscription {
    #[jvm::static_method("of")]
    fn of(id: i32) -> *const Self {}

    #[jvm::method("id")]
    fn id(&self) -> i32 {}
}

#[jvm::static_method(class = "Main", name = "isNull")]
fn is_null(value: *const Subscription) -> bool {}

struct Holder {
    subscription: *const Subscription,
}

pub fn null_interface() -> bool {
    let holder = Box::leak(Box::new(Holder {
        subscription: core::ptr::null(),
    }));
    let empty = holder.subscription.is_null() && is_null(holder.subscription);
    holder.subscription = Subscription::of(3);
    let filled = !holder.subscription.is_null();
    holder.subscription = core::ptr::null_mut::<Subscription>();
    empty && filled && holder.subscription.is_null()
}

pub fn null_class() -> bool {
    let key: *const Key = core::ptr::null();
    let other: *mut Key = core::ptr::null_mut();
    core::hint::black_box(key).is_null() && core::hint::black_box(other).is_null()
}

pub fn returned_null() -> *const Subscription {
    core::ptr::null()
}

pub fn sum_classes() -> i32 {
    let keys = core::hint::black_box([Key::of(1), Key::of(2), Key::of(4)]);
    let mut sum = 0;
    for key in keys {
        // SAFETY: Java returns live objects.
        sum += unsafe { (*key).id() };
    }
    for key in keys.iter() {
        sum += unsafe { (**key).id() } * 10;
    }
    let slice: &[*const Key] = core::hint::black_box(&keys);
    for index in 0..slice.len() {
        sum += unsafe { (*slice[index]).id() } * 100;
    }
    sum
}

#[jvm::class("Main.Plain")]
impl Plain {
    #[jvm::static_method("get")]
    fn get() -> *const Self {}

    #[jvm::static_method("isSame")]
    fn is_same(value: *const Self) -> bool {}
}

pub fn same_object() -> bool {
    let values = core::hint::black_box([Plain::get(), Plain::get()]);
    values.into_iter().all(Plain::is_same)
}

pub fn sum_interfaces() -> i32 {
    let mut values: [*const Subscription; 3] = [core::ptr::null(); 3];
    for (index, value) in values.iter_mut().enumerate() {
        *value = Subscription::of(1 << index);
    }
    let mut sum = 0;
    for value in core::hint::black_box(values) {
        sum += unsafe { (*value).id() };
    }
    let collected: Vec<*const Subscription> = values.into_iter().rev().collect();
    for value in &collected {
        sum += unsafe { (**value).id() } * 10;
    }
    sum
}
