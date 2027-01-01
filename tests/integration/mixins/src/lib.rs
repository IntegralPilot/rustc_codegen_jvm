#![feature(extern_types, register_tool)]
#![register_tool(jvm_codegen)]

#[jvm::class("java.lang.String")]
pub struct JString;

#[jvm::static_method(class = "Main", name = "record")]
fn record(value: i64) {}

#[jvm::static_method(class = "Main", name = "length")]
fn length(value: *const JString) -> i32 {}

#[jvm::mixin("testmixin.TargetMixin")]
#[jvm::annotation("Main.Mixin", value = [class("Main.Target")], retention = "class")]
pub struct TargetMixin {
    #[jvm::annotation("Main.Unique")]
    clicks: i32,
    #[jvm::annotation("Main.Shadow")]
    #[jvm::name("title")]
    shadow_title: *const JString,
}

#[jvm::mixin]
impl TargetMixin {
    #[jvm::annotation("Main.Inject", method = ["init"], at = [annotation("Main.At", value = "HEAD")])]
    #[jvm::name("example$onStatic")]
    fn on_static(#[jvm::annotation("Main.Local", value = "first")] x: i32, name: *const JString) -> bool {
        let add = |a: i32| a + length(name);
        record(add(x) as i64);
        format!("{x}") == "7"
    }

    #[jvm::annotation("Main.Inject", method = ["tick"], at = [annotation("Main.At", value = "TAIL")])]
    fn on_init(&self, amount: i32) {
        self.set_clicks(self.clicks() + amount);
        record((self.clicks() + length(self.shadow_title())) as i64);
        self.tick(amount);
    }

    #[jvm::annotation("Main.Shadow")]
    fn tick(&self, amount: i32) {}

    #[jvm::annotation("Main.Overwrite")]
    pub fn describe(&mut self) -> i32 {
        self.clicks()
    }

    #[jvm::annotation("Main.ModifyArg", method = ["wide"])]
    fn wide(a: i64, b: f64, c: *const JString) -> f64 {
        record(a);
        b + length(c) as f64
    }
}

#[jvm::mixin_interface("testmixin.TargetAccessor")]
#[jvm::annotation("Main.Mixin", value = [class("Main.Target")], retention = "class")]
impl TargetAccessor {
    #[jvm::annotation("Main.Accessor", value = "count")]
    #[jvm::name("getCount")]
    fn get_count(&self) -> i32 {}

    #[jvm::annotation("Main.Accessor", value = "count")]
    #[jvm::name("setCount")]
    fn set_count(&self, value: i32) {}

    #[jvm::annotation("Main.Invoker", value = "bump")]
    #[jvm::name("invokeBump")]
    fn bump(&self) {}

    #[jvm::annotation("Main.Accessor", value = "instances")]
    #[jvm::name("getInstances")]
    fn instances() -> i32 {}
}

pub fn use_accessor(target: *const TargetAccessor) -> i32 {
    let target = unsafe { &*target };
    target.set_count(target.get_count() + 1);
    target.bump();
    target.get_count()
}
