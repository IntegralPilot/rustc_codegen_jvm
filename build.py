#!/usr/bin/env python3

import os
import sys
import subprocess
import shutil
import argparse
import platform
import zipfile
from pathlib import Path
from typing import List

# --- Terminal Colors ---
class Colors:
    GREEN = '\033[92m'
    CYAN = '\033[96m'
    YELLOW = '\033[93m'
    RED = '\033[91m'
    RESET = '\033[0m'

# --- Configuration ---
# All paths and versions are defined here for easy updates.
class Config:
    ROOT_DIR = Path(__file__).parent.resolve()
    IS_CI = os.getenv("IS_CI") == "1"

    # Subproject Directories
    CARGO_JVM_DIR = ROOT_DIR / "cargo-jvm"
    JAVA_LINKER_DIR = ROOT_DIR / "java-linker"
    RUNTIME_DIR = ROOT_DIR / "runtime"

    # Versions (centralized management)
    RUNTIME_VERSION = "0.1.0"

    # Source File Lists (used for dependency tracking)
    # Using glob patterns for automatic discovery
    RUNTIME_SOURCES = sorted(RUNTIME_DIR.glob("src/**/*.java"))
    RUNTIME_RESOURCES = sorted(
        path for path in RUNTIME_DIR.glob("resources/**/*") if path.is_file()
    )
    COMPILER_CORE_SOURCES = [ROOT_DIR / "compiler-core/Cargo.toml"] + list(
        ROOT_DIR.glob("compiler-core/src/**/*.rs")
    )
    BACKEND_RUST_SOURCES = [ROOT_DIR / "Cargo.toml", ROOT_DIR / "Cargo.lock"] + list(
        ROOT_DIR.glob("src/**/*.rs")
    ) + COMPILER_CORE_SOURCES
    LINKER_RUST_SOURCES = [
        JAVA_LINKER_DIR / "Cargo.toml",
        JAVA_LINKER_DIR / "Cargo.lock",
    ] + list(JAVA_LINKER_DIR.glob("src/**/*.rs")) + list(JAVA_LINKER_DIR.glob("src/**/*.java")) + COMPILER_CORE_SOURCES
    CARGO_JVM_RUST_SOURCES = [
        CARGO_JVM_DIR / "Cargo.toml",
        CARGO_JVM_DIR / "Cargo.lock",
    ] + list(CARGO_JVM_DIR.glob("src/**/*.rs"))

    # Key Target Files
    RUNTIME_JAR = RUNTIME_DIR / f"build/libs/runtime-{RUNTIME_VERSION}.jar"
    RUNTIME_CLASSES_DIR = RUNTIME_DIR / "build/classes"
    CONFIG_TOML = ROOT_DIR / "config.toml"
    JVM_TARGET_JSON = ROOT_DIR / "jvm-unknown-jvm.json"

    # Platform-specific details
    if platform.system() == "Windows":
        DYLIB_PREFIX = ""
        DYLIB_SUFFIX = ".dll"
    elif platform.system() == "Darwin":
        DYLIB_PREFIX = "lib"
        DYLIB_SUFFIX = ".dylib"
    else:
        DYLIB_PREFIX = "lib"
        DYLIB_SUFFIX = ".so"
        
    RUST_BACKEND_DYLIB = ROOT_DIR / "target/release" / f"{DYLIB_PREFIX}rustc_codegen_jvm{DYLIB_SUFFIX}"
    RUST_BACKEND_TOOLCHAIN = ROOT_DIR / "target/release/.rustc_codegen_jvm-toolchain"
    JAVA_LINKER_EXE = JAVA_LINKER_DIR / "target/release/java-linker"
    CARGO_JVM_EXE = CARGO_JVM_DIR / "target/release" / (
        "cargo-jvm.exe" if platform.system() == "Windows" else "cargo-jvm"
    )

    RUNTIME_CLASS_PREFIX = "org/rustlang/runtime/"

# --- Helper Functions ---

def run_command(cmd: List[str], cwd: Path = None, check: bool = True):
    """Runs a command, prints it, and checks for errors."""
    cwd_str = f" (in {cwd})" if cwd else ""
    print(f"{Colors.YELLOW}▶️  Running: {' '.join(cmd)}{cwd_str}{Colors.RESET}")
    try:
        proc = subprocess.run(
            cmd, 
            cwd=cwd, 
            check=check,
            stdout=sys.stdout, # Stream output directly
            stderr=sys.stderr
        )
        return proc
    except FileNotFoundError as e:
        print(f"{Colors.RED}❌ Error: Command '{cmd[0]}' not found. Is it in your PATH?{Colors.RESET}")
        print(f"   Details: {e}")
        sys.exit(1)
    except subprocess.CalledProcessError as e:
        print(f"{Colors.RED}❌ Command failed with exit code {e.returncode}.{Colors.RESET}")
        sys.exit(e.returncode)

def is_stale(target: Path, sources: List[Path]) -> bool:
    """Checks if the target file is older than any source file."""
    if not target.exists():
        return True
    target_mtime = target.stat().st_mtime
    for source in sources:
        if not source.exists():
             # If a source is missing, something is wrong, but we can't compare.
             # This might warrant an error or warning depending on the case.
             continue
        if source.stat().st_mtime > target_mtime:
            return True
    return False

def rustc_toolchain_fingerprint() -> str:
    """Returns the exact compiler identity that the rustc-private backend uses."""
    try:
        return subprocess.check_output(
            ["rustc", "--version", "--verbose"],
            cwd=Config.ROOT_DIR,
            text=True,
        ).strip()
    except (FileNotFoundError, subprocess.CalledProcessError) as error:
        print(f"{Colors.RED}❌ Could not query the active Rust compiler: {error}{Colors.RESET}")
        sys.exit(1)

def contains_non_runtime_classes(jar_path: Path) -> bool:
    """Checks whether a runtime JAR contains classes outside its owned package."""
    if not jar_path.exists():
        return False
    try:
        with zipfile.ZipFile(jar_path) as archive:
            return any(
                name.endswith(".class") and not name.startswith(Config.RUNTIME_CLASS_PREFIX)
                for name in archive.namelist()
            )
    except (OSError, zipfile.BadZipFile):
        return True

# --- Build Tasks (Replaces Makefile Targets) ---

def clean():
    """Cleans all generated files and build artifacts."""
    print(f"{Colors.CYAN}🧹 Cleaning all components...{Colors.RESET}")
    
    # Root cargo clean
    run_command(["cargo", "clean"], cwd=Config.ROOT_DIR)
    
    # Subproject cargo clean
    run_command(["cargo", "clean"], cwd=Config.JAVA_LINKER_DIR)
    run_command(["cargo", "clean"], cwd=Config.CARGO_JVM_DIR)

    # Remove specific files and directories
    for path in [
        Config.CONFIG_TOML, 
        Config.JVM_TARGET_JSON,
        Config.RUNTIME_DIR / "build"
    ]:
        try:
            if path.is_dir():
                shutil.rmtree(path)
            elif path.is_file():
                path.unlink()
        except FileNotFoundError:
            pass # It's already clean
    print(f"{Colors.GREEN}🧼 All clean!{Colors.RESET}")

def install_rust_components():
    """Installs required Rust nightly components."""
    print(f"{Colors.CYAN}🔧 Installing Rust components...{Colors.RESET}")
    run_command(
        ["rustup", "component", "add", "rustc-dev", "rust-src", "llvm-tools-preview"],
        cwd=Config.ROOT_DIR,
    )

def build_runtime():
    """Builds the Java runtime support JAR."""
    if (not is_stale(Config.RUNTIME_JAR, Config.RUNTIME_SOURCES + Config.RUNTIME_RESOURCES)
            and not contains_non_runtime_classes(Config.RUNTIME_JAR)):
        print(f"{Colors.GREEN}✅ Java runtime is up to date.{Colors.RESET}")
        return

    if not Config.RUNTIME_SOURCES:
        print(f"{Colors.RED}❌ No Java sources found under {Config.RUNTIME_DIR / 'src'}{Colors.RESET}")
        sys.exit(1)

    print(f"{Colors.CYAN}📚 Building Java runtime...{Colors.RESET}")

    if Config.RUNTIME_CLASSES_DIR.exists():
        shutil.rmtree(Config.RUNTIME_CLASSES_DIR)
    Config.RUNTIME_CLASSES_DIR.mkdir(parents=True, exist_ok=True)
    Config.RUNTIME_JAR.parent.mkdir(parents=True, exist_ok=True)

    source_paths = [str(path) for path in Config.RUNTIME_SOURCES]
    javac_base = ["javac", "-Xlint:-options", "-d", str(Config.RUNTIME_CLASSES_DIR)]
    proc = run_command(["javac", "--release", "8"] + javac_base[1:] + source_paths, check=False)
    if proc.returncode != 0:
        print(
            f"{Colors.YELLOW}⚠️  javac --release 8 failed; retrying with -source 8 -target 8.{Colors.RESET}"
        )
        run_command(["javac", "-source", "8", "-target", "8"] + javac_base[1:] + source_paths)

    run_command([
        "jar",
        "cf",
        str(Config.RUNTIME_JAR),
        "-C",
        str(Config.RUNTIME_CLASSES_DIR),
        ".",
        "-C",
        str(Config.RUNTIME_DIR / "resources"),
        ".",
    ])

    if not Config.RUNTIME_JAR.exists():
        print(f"{Colors.RED}❌ Expected runtime JAR was not created: {Config.RUNTIME_JAR}{Colors.RESET}")
        sys.exit(1)
    if contains_non_runtime_classes(Config.RUNTIME_JAR):
        print(f"{Colors.RED}❌ Java runtime JAR contains classes outside org.rustlang.runtime.{Colors.RESET}")
        sys.exit(1)

    print(f"{Colors.GREEN}   Java runtime built successfully.{Colors.RESET}")

def build_rust_backend():
    """Builds the main rustc_codegen_jvm backend."""
    sources = Config.BACKEND_RUST_SOURCES
    toolchain = rustc_toolchain_fingerprint()
    recorded_toolchain = (
        Config.RUST_BACKEND_TOOLCHAIN.read_text()
        if Config.RUST_BACKEND_TOOLCHAIN.exists()
        else None
    )
    if (
        not is_stale(Config.RUST_BACKEND_DYLIB, sources)
        and recorded_toolchain == toolchain
    ):
        print(f"{Colors.GREEN}✅ Rust codegen backend is up to date.{Colors.RESET}")
        return
    
    print(f"{Colors.CYAN}📦 Building Rust codegen backend...{Colors.RESET}")
    # Setting RUSTFLAGS as an environment variable is more robust.
    env = os.environ.copy()
    env["RUSTFLAGS"] = "-Awarnings"
    subprocess.run(["cargo", "build", "--release"], cwd=Config.ROOT_DIR, check=True, env=env)
    Config.RUST_BACKEND_TOOLCHAIN.write_text(toolchain)
    print(f"{Colors.GREEN}   Rust codegen backend built successfully.{Colors.RESET}")

def build_java_linker():
    """Builds the java-linker subproject."""
    if not is_stale(Config.JAVA_LINKER_EXE, Config.LINKER_RUST_SOURCES):
        print(f"{Colors.GREEN}✅ Java linker is up to date.{Colors.RESET}")
        return
        
    print(f"{Colors.CYAN}📦 Building Java linker...{Colors.RESET}")
    env = os.environ.copy()
    env["RUSTFLAGS"] = "-Awarnings"
    subprocess.run(["cargo", "build", "--release"], cwd=Config.JAVA_LINKER_DIR, check=True, env=env)
    print(f"{Colors.GREEN}   Java linker built successfully.{Colors.RESET}")

def build_cargo_jvm():
    """Builds the cargo-jvm Cargo subcommand."""
    if not is_stale(Config.CARGO_JVM_EXE, Config.CARGO_JVM_RUST_SOURCES):
        print(f"{Colors.GREEN}✅ cargo-jvm is up to date.{Colors.RESET}")
        return

    print(f"{Colors.CYAN}📦 Building cargo-jvm...{Colors.RESET}")
    subprocess.run(["cargo", "build", "--release"], cwd=Config.CARGO_JVM_DIR, check=True)
    print(f"{Colors.GREEN}   cargo-jvm built successfully.{Colors.RESET}")
    
def generate_config_files():
    """Generates config.toml and jvm-unknown-jvm.json from templates."""
    print(f"{Colors.CYAN}🛠️  Generating configuration files from templates...{Colors.RESET}")

    # Logic from GenerateFiles.py is now integrated here
    replacements = {
        "../../../": Config.ROOT_DIR.as_posix() + "/",
        "@RUST_BACKEND_DYLIB@": Config.RUST_BACKEND_DYLIB.name,
    }

    for template_path in Config.ROOT_DIR.glob("*.template"):
        content = template_path.read_text()
        for old, new in replacements.items():
            content = content.replace(old, new)
        
        target_path = template_path.with_suffix("") # Removes .template
        target_path.write_text(content)
        shutil.copymode(template_path, target_path)
        print(f"   Generated {target_path.name}")
    print(f"{Colors.GREEN}   Configuration files generated.{Colors.RESET}")
    
def all_tasks():
    """Runs all necessary build tasks in the correct order."""
    if not Config.IS_CI:
        install_rust_components()

    generate_config_files()
    
    # The order defines the dependency chain.
    build_runtime()
    build_rust_backend()
    build_java_linker()
    build_cargo_jvm()

    print(f"\n{Colors.GREEN}✨ Build complete! ✨{Colors.RESET}")

def help_message():
    print(f"{Colors.CYAN}🛠️  Build script for rustc_codegen_jvm{Colors.RESET}")
    print("\nAvailable commands:")
    for cmd, (func, help_text) in TARGETS.items():
        print(f"  {cmd:<20} - {help_text}")
    print("\nDefault command is 'all'.")

# --- Main Execution ---

# Map command-line arguments to functions
TARGETS = {
    "all": (all_tasks, "Build all components (default)."),
    "clean": (clean, "Clean all build artifacts."),
    "ci": (all_tasks, "Build all components in CI mode."),
    "rust-components": (install_rust_components, "Install needed Rust components."),
    "rust": (build_rust_backend, "Build the Rust root project."),
    "java-linker": (build_java_linker, "Build the Java Linker subproject."),
    "cargo-jvm": (build_cargo_jvm, "Build the cargo-jvm Cargo subcommand."),
    "runtime": (build_runtime, "Build the Java runtime support JAR."),
    "gen-files": (generate_config_files, "Generate necessary files from templates."),
    "help": (help_message, "Show this help message."),
}

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="Build script for rustc_codegen_jvm.")
    parser.add_argument(
        "target", 
        nargs="?", 
        default="all", 
        choices=TARGETS.keys(),
        help=f"The build target to run. One of: {', '.join(TARGETS.keys())}"
    )
    args = parser.parse_args()

    # Set CI flag if target is 'ci'
    if args.target == 'ci':
        os.environ['IS_CI'] = '1'
        Config.IS_CI = True

    # Execute the chosen target function
    target_func, _ = TARGETS[args.target]
    target_func()
