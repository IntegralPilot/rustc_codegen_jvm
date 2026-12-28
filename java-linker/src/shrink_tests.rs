use std::process::Command;

const APP: &str = "import org.rustlang.core.*;
public class App {
    public static void main(String[] args) throws Exception {
        Shape shape = new Square();
        Helper.used();
        Child.inherited();
        Runnable lambda = Helper::viaHandle;
        lambda.run();
        Class.forName(\"org.rustlang.core.Named\").getMethod(\"byName\").invoke(null);
        System.out.println(shape.sides() + \" \" + new Square());
    }
}";

const CORE: &[(&str, &str)] = &[
    (
        "Shape",
        "public interface Shape { int sides(); default int unusedDefault() { return 0; } }",
    ),
    (
        "Square",
        "public class Square implements Shape {
        public int sides() { return 4; }
        public void never() { Unused.run(); }
        public String toString() { return \"square\"; }
    }",
    ),
    (
        "Helper",
        "public class Helper {
        public static void used() {}
        public static void viaHandle() {}
        public static void dead() { Unused.run(); }
    }",
    ),
    (
        "Base",
        "public class Base { public static void inherited() {} }",
    ),
    ("Child", "public class Child extends Base {}"),
    (
        "Named",
        "public class Named { public static void byName() {} }",
    ),
    (
        "Unused",
        "public class Unused { public static void run() {} }",
    ),
];

#[test]
fn drops_what_nothing_can_reach_and_keeps_what_runs() {
    let temp = tempfile::tempdir().unwrap();
    let root = temp.path();
    let mut javac = Command::new("javac");
    javac.arg("-d").arg(root.join("classes"));
    std::fs::write(root.join("App.java"), APP).unwrap();
    javac.arg(root.join("App.java"));
    for (name, source) in CORE {
        let path = root.join(format!("{name}.java"));
        std::fs::write(&path, format!("package org.rustlang.core; {source}")).unwrap();
        javac.arg(path);
    }
    assert!(javac.status().unwrap().success());
    let jar = root.join("app.jar");
    let mut tool = Command::new("jar");
    tool.arg("cf")
        .arg(&jar)
        .arg("-C")
        .arg(root.join("classes"))
        .arg(".");
    assert!(tool.status().unwrap().success());

    let permissions = std::fs::metadata(&jar).unwrap().permissions();
    crate::shrink::shrink(&jar).unwrap();
    assert_eq!(std::fs::metadata(&jar).unwrap().permissions(), permissions);

    let run = Command::new("java")
        .arg("-cp")
        .arg(&jar)
        .arg("App")
        .output()
        .unwrap();
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&run.stdout).trim(), "4 square");

    let mut archive = zip::ZipArchive::new(std::fs::File::open(&jar).unwrap()).unwrap();
    assert!(archive.by_name("org/rustlang/core/Unused.class").is_err());
    let mut helper = Vec::new();
    std::io::Read::read_to_end(
        &mut archive.by_name("org/rustlang/core/Helper.class").unwrap(),
        &mut helper,
    )
    .unwrap();
    let helper = ristretto_classfile::ClassFile::from_bytes(&helper).unwrap();
    let methods: Vec<String> = helper
        .methods
        .iter()
        .map(|method| {
            helper
                .constant_pool
                .try_get_utf8(method.name_index)
                .unwrap()
                .to_string()
        })
        .collect();
    assert!(methods.contains(&"used".to_string()), "{methods:?}");
    assert!(!methods.contains(&"dead".to_string()), "{methods:?}");
}
