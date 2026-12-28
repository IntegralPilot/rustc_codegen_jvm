//! Each case links `Use` against one version of a library and checks it against
//! another, which is what a wrong binding looks like.
use std::path::{Path, PathBuf};
use std::process::Command;

fn jar(root: &Path, name: &str, sources: &[(&str, &str)], classpath: &[&Path]) -> PathBuf {
    let directory = root.join(name);
    let classes = directory.join("classes");
    std::fs::create_dir_all(&classes).unwrap();
    let mut javac = Command::new("javac");
    javac.arg("-d").arg(&classes);
    if !classpath.is_empty() {
        javac
            .arg("-cp")
            .arg(std::env::join_paths(classpath).unwrap());
    }
    for (file, source) in sources {
        let path = directory.join(file);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(&path, source).unwrap();
        javac.arg(path);
    }
    assert!(javac.status().unwrap().success(), "javac {name}");
    let output = root.join(format!("{name}.jar"));
    let mut tool = Command::new("jar");
    tool.arg("cf").arg(&output).arg("-C").arg(&classes).arg(".");
    assert!(tool.status().unwrap().success(), "jar {name}");
    output
}

const API: &str = "package lib; public class Api {
    public int count;
    public static String name(int id) { return \"\"; }
    public void run() {}
    public interface Listener { void on(Object value); }
}";

const USE: &str = "import lib.Api; public class Use implements Api.Listener {
    public void on(Object value) {}
    public static int use(Api api) { api.run(); Api.name(1); return api.count; }
}";

fn check(file: &str, actual: &str) -> Result<(), String> {
    let temp = tempfile::tempdir().unwrap();
    let compiled_against = jar(temp.path(), "expected", &[("lib/Api.java", API)], &[]);
    let used = jar(
        temp.path(),
        "used",
        &[("Use.java", USE)],
        &[&compiled_against],
    );
    let present = jar(temp.path(), "actual", &[(file, actual)], &[]);
    crate::classpath::check(&used, std::env::join_paths([present]).unwrap().as_os_str())
        .map_err(|error| error.to_string())
}

#[test]
fn matching_classpath_passes() {
    check("lib/Api.java", API).unwrap();
}

#[test]
fn mismatches_are_reported() {
    let cases = [
        (
            "static String name(int id)",
            "static String name(long id)",
            "lib.Api.name(I)Ljava/lang/String;",
        ),
        ("public int count", "public long count", "lib.Api.count I"),
        ("public void run()", "public static void run()", "is static"),
        (
            "void on(Object value);",
            "void on(Object value); void off();",
            "does not implement",
        ),
    ];
    for (from, to, expected) in cases {
        let error = check("lib/Api.java", &API.replace(from, to)).expect_err(to);
        assert!(error.contains(expected), "{to}: {error}");
    }
    let error = check("lib/Other.java", "package lib; public class Other {}").unwrap_err();
    assert!(error.contains("lib.Api is not on the classpath"), "{error}");
}

#[test]
fn mixin_shadows_and_injection_targets_are_checked() {
    let temp = tempfile::tempdir().unwrap();
    let annotations = [
        (
            "org/spongepowered/asm/mixin/Mixin.java",
            "package org.spongepowered.asm.mixin; import java.lang.annotation.*; @Retention(RetentionPolicy.CLASS) public @interface Mixin { Class<?>[] value() default {}; String[] targets() default {}; }",
        ),
        (
            "org/spongepowered/asm/mixin/Shadow.java",
            "package org.spongepowered.asm.mixin; public @interface Shadow {}",
        ),
        (
            "org/spongepowered/asm/mixin/injection/Inject.java",
            "package org.spongepowered.asm.mixin.injection; public @interface Inject { String[] method(); }",
        ),
    ];
    let mixin_api = jar(temp.path(), "mixin", &annotations, &[]);
    let target = jar(
        temp.path(),
        "target",
        &[(
            "lib/Target.java",
            "package lib; public class Target { private int ticks; public void init() {} }",
        )],
        &[],
    );
    let classpath = std::env::join_paths([&mixin_api, &target]).unwrap();
    let mixin = |name: &str, body: &str| {
        let source = format!(
            "import org.spongepowered.asm.mixin.*; import org.spongepowered.asm.mixin.injection.Inject; @Mixin(lib.Target.class) public class {name} {{ {body} }}"
        );
        jar(
            temp.path(),
            name,
            &[(&format!("{name}.java"), &source)],
            &[&mixin_api, &target],
        )
    };
    let good = mixin(
        "Good",
        "@Shadow private int ticks; @Inject(method = \"init\") private void a() {}",
    );
    crate::classpath::check(&good, &classpath).unwrap();
    let bad = mixin(
        "Bad",
        "@Shadow private long ticks; @Inject(method = \"tick()V\") private void a() {}",
    );
    let error = crate::classpath::check(&bad, &classpath)
        .unwrap_err()
        .to_string();
    assert!(error.contains("@Shadow ticks J"), "{error}");
    assert!(error.contains("@Inject method tick()V"), "{error}");
}

#[test]
fn gaps_in_std_are_not_the_programs_mistake() {
    let temp = tempfile::tempdir().unwrap();
    let gone = jar(temp.path(), "gone", &[("lib/Api.java", API)], &[]);
    let std = jar(
        temp.path(),
        "std",
        &[(
            "Math.java",
            "package org.rustlang.std; public class Math { static { lib.Api.name(1); } }",
        )],
        &[&gone],
    );
    crate::classpath::check(&std, std::ffi::OsStr::new("")).unwrap();
}

/// A wrong parameter type leaves a default method in place, so nothing is
/// missing from the class: only the recorded declaration shows the mistake.
#[test]
fn declared_overrides_must_exist_in_the_java_interface() {
    let temp = tempfile::tempdir().unwrap();
    let marker = "package org.rustlang.runtime; public @interface JavaOverrides { String[] value(); }";
    let api = "package lib; public interface Screen {
        default void handle(String controller) {}
    }";
    let library = jar(temp.path(), "library", &[("lib/Screen.java", api)], &[]);
    let program = |name: &str, declared: &str, parameter: &str| {
        let source = format!(
            "@org.rustlang.runtime.JavaOverrides(\"{declared}\")
             public class {name} implements lib.Screen {{ public void handle({parameter} value) {{}} }}"
        );
        jar(
            temp.path(),
            name,
            &[
                (&format!("{name}.java"), &source),
                ("org/rustlang/runtime/JavaOverrides.java", marker),
            ],
            &[&library],
        )
    };
    let classpath = std::env::join_paths([&library]).unwrap();
    let good = program("Good", "lib/Screen#handle(Ljava/lang/String;)V", "String");
    crate::classpath::check(&good, &classpath).unwrap();
    let bad = program("Bad", "lib/Screen#handle(Ljava/lang/Object;)V", "Object");
    let error = crate::classpath::check(&bad, &classpath).unwrap_err().to_string();
    assert!(error.contains("lib.Screen has no method handle(Ljava/lang/Object;)V"), "{error}");
    assert!(error.contains("(Ljava/lang/String;)V"), "{error}");
}
