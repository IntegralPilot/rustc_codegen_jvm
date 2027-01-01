//! Optional removal of the standard library code a program cannot reach.
//!
//! Only std's own classes lose anything; every other class is a root. The
//! analysis is rapid type analysis: a static method lives when something calls
//! it, an instance method when its class lives and something calls a method of
//! that name and descriptor. A name that appears as a string constant counts as
//! called, because the runtime and drop glue look methods up that way.
use crate::*;

pub(crate) const VARIABLE: &str = "JVM_SHRINK";

const PRUNABLE: &[&str] = &[
    "org/rustlang/core/",
    "org/rustlang/alloc/",
    "org/rustlang/std/",
    "compiler_builtins/",
    "rustc_demangle/",
    "std_detect/",
    "hashbrown/",
    "panic_unwind/",
    "panic_abort/",
];

/// Entry points the runtime reaches only through reflection.
const RUNTIME_ROOTS: &str = "org/rustlang/runtime/symbols/";

type Signature = (String, String);

struct Class {
    file: ClassFile<'static>,
    name: String,
    methods: Vec<Signature>,
}

#[derive(Default)]
struct Reach {
    classes: HashSet<String>,
    methods: HashSet<(String, usize)>,
    work: Vec<(String, Option<usize>)>,
    /// Signatures some reachable instruction invokes.
    called: HashSet<Signature>,
    strings: HashSet<String>,
    /// Instance methods of reachable classes that nothing calls yet.
    uncalled: HashMap<String, Vec<(String, usize)>>,
    /// Methods of reachable classes by name, until a string names them.
    unnamed: HashMap<String, Vec<(String, usize)>>,
}

fn utf8(class: &Class, index: u16) -> io::Result<String> {
    Ok(class
        .file
        .constant_pool
        .try_get_utf8(index)
        .map_err(invalid)?
        .to_string())
}

fn class_name(class: &Class, index: u16) -> io::Result<String> {
    Ok(class
        .file
        .constant_pool
        .try_get_class(index)
        .map_err(invalid)?
        .to_string())
}

fn invalid(error: impl std::fmt::Display) -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidData,
        format!("cannot shrink class: {error}"),
    )
}

struct Program {
    classes: HashMap<String, Class>,
}

impl Program {
    fn reach_class(&self, reach: &mut Reach, name: &str) {
        if self.classes.contains_key(name) && reach.classes.insert(name.to_string()) {
            reach.work.push((name.to_string(), None));
        }
    }

    fn reach_method(&self, reach: &mut Reach, class: &str, index: usize) {
        if reach.methods.insert((class.to_string(), index)) {
            reach.work.push((class.to_string(), Some(index)));
        }
    }

    /// Descriptors, codec recipes and reflective names all spell classes in
    /// some punctuated form; take every plausible token.
    fn text(&self, reach: &mut Reach, text: &str) {
        let text = text.replace('.', "/");
        for token in text.split(|c: char| ";()<>[]:#,| =+-*&'\"?!{}@%^~`\\".contains(c)) {
            self.reach_class(reach, token);
            for (index, _) in token.match_indices('L') {
                self.reach_class(reach, &token[index + 1..]);
            }
        }
    }

    fn string(&self, reach: &mut Reach, value: String) {
        self.text(reach, &value);
        for (class, index) in reach.unnamed.remove(&value).unwrap_or_default() {
            self.reach_method(reach, &class, index);
        }
        reach.strings.insert(value);
    }

    /// Whether code outside the jar may call this class's instance methods.
    fn has_outside_supertype(&self, name: &str) -> io::Result<bool> {
        let class = &self.classes[name];
        let mut parents = Vec::new();
        if class.file.super_class != 0 {
            parents.push(class_name(class, class.file.super_class)?);
        }
        for &index in &class.file.interfaces {
            parents.push(class_name(class, index)?);
        }
        for parent in parents {
            if parent == "java/lang/Object" {
                continue;
            }
            if !self.classes.contains_key(&parent) || self.has_outside_supertype(&parent)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    fn invoke(&self, reach: &mut Reach, owner: &str, signature: Signature) -> io::Result<()> {
        // Static and special calls resolve up the hierarchy.
        let mut queue = vec![owner.to_string()];
        while let Some(name) = queue.pop() {
            let Some(class) = self.classes.get(&name) else {
                continue;
            };
            self.reach_class(reach, &name);
            if let Some(index) = class.methods.iter().position(|method| *method == signature) {
                self.reach_method(reach, &name, index);
                break;
            }
            if class.file.super_class != 0 {
                queue.push(class_name(class, class.file.super_class)?);
            }
            for &index in &class.file.interfaces {
                queue.push(class_name(class, index)?);
            }
        }
        if reach.called.insert(signature.clone()) {
            let key = format!("{}{}", signature.0, signature.1);
            for (class, index) in reach.uncalled.remove(&key).unwrap_or_default() {
                self.reach_method(reach, &class, index);
            }
        }
        Ok(())
    }

    fn constant(&self, reach: &mut Reach, class: &Class, index: u16) -> io::Result<()> {
        let pool = &class.file.constant_pool;
        match pool.try_get(index).map_err(invalid)? {
            Constant::Class(name) => self.text(reach, &utf8(class, *name)?),
            Constant::String(value) => self.string(reach, utf8(class, *value)?),
            Constant::MethodType(descriptor) => self.text(reach, &utf8(class, *descriptor)?),
            Constant::MethodHandle {
                reference_index, ..
            } => self.constant(reach, class, *reference_index)?,
            Constant::FieldRef {
                class_index,
                name_and_type_index,
            } => {
                self.text(reach, &class_name(class, *class_index)?);
                self.constant(reach, class, *name_and_type_index)?;
            }
            Constant::MethodRef {
                class_index,
                name_and_type_index,
            }
            | Constant::InterfaceMethodRef {
                class_index,
                name_and_type_index,
            } => {
                let owner = class_name(class, *class_index)?;
                let (name, descriptor) = pool
                    .try_get_name_and_type(*name_and_type_index)
                    .map_err(invalid)?;
                let signature = (utf8(class, *name)?, utf8(class, *descriptor)?);
                self.text(reach, &owner);
                self.text(reach, &signature.1);
                self.invoke(reach, &owner, signature)?;
            }
            Constant::NameAndType {
                descriptor_index, ..
            }
            | Constant::InvokeDynamic {
                name_and_type_index: descriptor_index,
                ..
            } => {
                // For invokedynamic this lands on the NameAndType case.
                match pool.try_get(*descriptor_index).map_err(invalid)? {
                    Constant::Utf8(_) => self.text(reach, &utf8(class, *descriptor_index)?),
                    _ => self.constant(reach, class, *descriptor_index)?,
                }
            }
            _ => {}
        }
        Ok(())
    }

    fn visit_class(&self, reach: &mut Reach, name: &str) -> io::Result<()> {
        let class = &self.classes[name];
        if class.file.super_class != 0 {
            self.reach_class(reach, &class_name(class, class.file.super_class)?);
        }
        for &index in &class.file.interfaces {
            self.reach_class(reach, &class_name(class, index)?);
        }
        for field in &class.file.fields {
            self.text(reach, &utf8(class, field.descriptor_index)?);
        }
        // Lambda bodies are only named by bootstrap method handles.
        for attribute in &class.file.attributes {
            if let Attribute::BootstrapMethods { methods, .. } = attribute {
                for method in methods {
                    self.constant(reach, class, method.bootstrap_method_ref)?;
                    for &argument in &method.arguments {
                        self.constant(reach, class, argument)?;
                    }
                }
            }
        }
        let outside = self.has_outside_supertype(name)?;
        for (index, method) in class.file.methods.iter().enumerate() {
            let (method_name, descriptor) = &class.methods[index];
            let instance = !method.access_flags.contains(MethodAccessFlags::STATIC);
            let always = matches!(method_name.as_str(), "<init>" | "<clinit>")
                || reach.strings.contains(method_name)
                || (instance
                    && (outside
                        || reach.called.contains(&class.methods[index])
                        || matches!(
                            method_name.as_str(),
                            "equals" | "hashCode" | "toString" | "clone" | "finalize"
                        )));
            if always {
                self.reach_method(reach, name, index);
                continue;
            }
            reach
                .unnamed
                .entry(method_name.clone())
                .or_default()
                .push((name.to_string(), index));
            if instance {
                reach
                    .uncalled
                    .entry(format!("{method_name}{descriptor}"))
                    .or_default()
                    .push((name.to_string(), index));
            }
        }
        Ok(())
    }

    fn visit_method(&self, reach: &mut Reach, name: &str, index: usize) -> io::Result<()> {
        let class = &self.classes[name];
        self.text(reach, &class.methods[index].1);
        for attribute in &class.file.methods[index].attributes {
            let Attribute::Code {
                code,
                exception_table,
                attributes,
                ..
            } = attribute
            else {
                continue;
            };
            for instruction in code {
                use Instruction::*;
                let index = match instruction {
                    Ldc(index) => u16::from(*index),
                    Ldc_w(index)
                    | Getstatic(index)
                    | Putstatic(index)
                    | Getfield(index)
                    | Putfield(index)
                    | Invokevirtual(index)
                    | Invokespecial(index)
                    | Invokestatic(index)
                    | Invokeinterface(index, _)
                    | Invokedynamic(index)
                    | New(index)
                    | Anewarray(index)
                    | Checkcast(index)
                    | Instanceof(index)
                    | Multianewarray(index, _) => *index,
                    _ => continue,
                };
                self.constant(reach, class, index)?;
            }
            for entry in exception_table {
                if entry.catch_type != 0 {
                    self.constant(reach, class, entry.catch_type)?;
                }
            }
            // The verifier may load whatever a stack map frame mentions.
            for attribute in attributes {
                let Attribute::StackMapTable { frames, .. } = attribute else {
                    continue;
                };
                for frame in frames {
                    let types: Vec<&VerificationType> = match frame {
                        StackFrame::SameLocals1StackItemFrame { stack, .. }
                        | StackFrame::SameLocals1StackItemFrameExtended { stack, .. } => {
                            stack.iter().collect()
                        }
                        StackFrame::AppendFrame { locals, .. } => locals.iter().collect(),
                        StackFrame::FullFrame { locals, stack, .. } => {
                            locals.iter().chain(stack).collect()
                        }
                        _ => Vec::new(),
                    };
                    for ty in types {
                        if let VerificationType::Object { cpool_index } = ty {
                            self.constant(reach, class, *cpool_index)?;
                        }
                    }
                }
            }
        }
        Ok(())
    }
}

/// Rewrites the jar in place.
pub(crate) fn shrink(jar: &Path) -> io::Result<()> {
    let mut archive = ZipArchive::new(BufReader::new(fs::File::open(jar)?))?;
    let mut classes = HashMap::default();
    for index in 0..archive.len() {
        let mut entry = archive.by_index(index)?;
        let Some(name) = entry.name().strip_suffix(".class").map(str::to_string) else {
            continue;
        };
        if name.starts_with("META-INF/") {
            continue;
        }
        let mut data = Vec::with_capacity(entry.size() as usize);
        entry.read_to_end(&mut data)?;
        let file = class_file_from_data(&data)?;
        let mut class = Class {
            file,
            name: name.clone(),
            methods: Vec::new(),
        };
        class.methods = class
            .file
            .methods
            .iter()
            .map(|method| {
                Ok((
                    utf8(&class, method.name_index)?,
                    utf8(&class, method.descriptor_index)?,
                ))
            })
            .collect::<io::Result<_>>()?;
        classes.insert(name, class);
    }
    let program = Program { classes };

    let mut reach = Reach::default();
    for class in program.classes.values() {
        let prunable = PRUNABLE.iter().any(|prefix| class.name.starts_with(prefix));
        if !prunable || class.name.starts_with(RUNTIME_ROOTS) {
            program.reach_class(&mut reach, &class.name);
            for index in 0..class.methods.len() {
                program.reach_method(&mut reach, &class.name, index);
            }
        }
    }
    while let Some((class, method)) = reach.work.pop() {
        match method {
            None => program.visit_class(&mut reach, &class)?,
            Some(index) => program.visit_method(&mut reach, &class, index)?,
        }
    }

    let mut classes = program.classes;
    let temporary = tempfile::NamedTempFile::new_in(
        jar.parent()
            .filter(|path| !path.as_os_str().is_empty())
            .unwrap_or(Path::new(".")),
    )?;
    let mut output = ZipWriter::new(BufWriter::new(temporary.reopen()?));
    let options = SimpleFileOptions::default()
        .compression_method(CompressionMethod::DEFLATE)
        .compression_level(Some(9))
        .unix_permissions(0o644);
    for index in 0..archive.len() {
        let mut entry = archive.by_index(index)?;
        let entry_name = entry.name().to_string();
        if entry.is_dir() {
            output.add_directory(entry_name, options)?;
            continue;
        }
        let mut data = Vec::with_capacity(entry.size() as usize);
        entry.read_to_end(&mut data)?;
        if let Some(mut class) = entry_name
            .strip_suffix(".class")
            .and_then(|name| classes.remove(name))
        {
            if !reach.classes.contains(&class.name) {
                continue;
            }
            let count = class.file.methods.len();
            let mut index = 0;
            class.file.methods.retain(|_| {
                let kept = reach.methods.contains(&(class.name.clone(), index));
                index += 1;
                kept
            });
            if class.file.methods.len() != count {
                data = serialize_class_file(&class.file)?;
            }
        }
        // The linker favours speed; this pass is about size.
        output.start_file(entry_name, options)?;
        output.write_all(&data)?;
    }
    output.finish()?.flush()?;
    // Temporary files are private; the jar must stay as readable as it was.
    fs::set_permissions(temporary.path(), fs::metadata(jar)?.permissions())?;
    temporary.persist(jar).map_err(|error| error.error)?;
    Ok(())
}
