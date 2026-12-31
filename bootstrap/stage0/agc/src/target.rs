//! What a target triple means to the compiler: its architecture, OS, object
//! format, C ABI and data layout. Every pass asks a [`TargetSpec`] instead of
//! reading the triple text. Building one needs no LLVM target backend, so
//! `agc check` and the language server see the same target as codegen.

use crate::parser::ast::PrimitiveType;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Arch {
    X86_64,
    Aarch64,
    Wasm32,
    Wasm64,
    /// An architecture without Silver support, such as `nvptx64`.
    Other,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Os {
    Linux,
    Windows,
    /// macOS and the other Apple systems.
    Darwin,
    Wasi,
    Other,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ObjectFormat {
    Elf,
    Coff,
    MachO,
    Wasm,
}

/// How C passes structs on the target. `Unsupported` targets still make
/// scalar C calls; a struct at a C boundary is a compile error there.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CAbi {
    SysV64,
    Win64,
    Aapcs64,
    Wasm,
    Unsupported,
}

/// The sizes and alignments of the target's builtin types, in bytes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DataLayout {
    pub pointer_size: usize,
    pub pointer_align: usize,
}

impl DataLayout {
    /// `(size, align)` of a primitive. Only `str` depends on the target.
    pub fn primitive(&self, primitive: &PrimitiveType) -> (usize, usize) {
        match primitive {
            PrimitiveType::I8 | PrimitiveType::U8 | PrimitiveType::Bool => (1, 1),
            PrimitiveType::I16 | PrimitiveType::U16 => (2, 2),
            PrimitiveType::I32 | PrimitiveType::U32 | PrimitiveType::F32 => (4, 4),
            PrimitiveType::Char => (4, 4),
            PrimitiveType::I64 | PrimitiveType::U64 | PrimitiveType::F64 => (8, 8),
            PrimitiveType::I128 | PrimitiveType::U128 | PrimitiveType::F80 => (16, 16),
            PrimitiveType::C32 => (8, 4),
            PrimitiveType::C64 => (16, 8),
            PrimitiveType::C80 => (32, 16),
            PrimitiveType::Str => (self.pointer_size, self.pointer_align),
            PrimitiveType::Void => (0, 1),
        }
    }

    /// The largest object size, which bounds const-evaluated sizes.
    pub fn max_object_size(&self) -> usize {
        if self.pointer_size == 4 { i32::MAX as usize } else { i64::MAX as usize }
    }
}

impl Default for DataLayout {
    fn default() -> Self {
        Self { pointer_size: 8, pointer_align: 8 }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TargetSpec {
    triple: String,
    /// No `--target` was given: the build is for the compiler's host.
    native: bool,
    pub arch: Arch,
    pub os: Os,
    pub object_format: ObjectFormat,
    pub c_abi: CAbi,
    pub layout: DataLayout,
}

impl Default for TargetSpec {
    fn default() -> Self {
        Self::host()
    }
}

impl TargetSpec {
    /// The machine the compiler runs on.
    pub fn host() -> Self {
        let mut spec = Self::from_triple(&host_triple());
        spec.native = true;
        spec
    }

    /// The target `--target` names, or the host without one.
    pub fn resolve(target: Option<&str>) -> Self {
        target.map_or_else(Self::host, Self::from_triple)
    }

    pub fn from_triple(triple: &str) -> Self {
        let lower = triple.to_ascii_lowercase();
        let parts: Vec<&str> = lower.split('-').collect();
        let arch = match parts[0] {
            "x86_64" | "amd64" => Arch::X86_64,
            "aarch64" | "arm64" => Arch::Aarch64,
            "wasm64" => Arch::Wasm64,
            _ if lower.contains("wasm") => Arch::Wasm32,
            _ => Arch::Other,
        };
        let is_apple = parts.iter().skip(1).any(|part| {
            *part == "apple"
                || ["darwin", "macos", "ios", "tvos", "watchos", "xros", "visionos"]
                    .iter()
                    .any(|os| part.starts_with(os))
        });
        let os = if ["windows", "win32", "mingw"].iter().any(|os| lower.contains(os)) {
            Os::Windows
        } else if is_apple {
            Os::Darwin
        } else if linux_os_index(&parts).is_some() {
            Os::Linux
        } else if parts.iter().any(|part| *part == "wasi" || part.starts_with("wasip")) {
            Os::Wasi
        } else {
            Os::Other
        };
        let object_format = match (arch, os) {
            (Arch::Wasm32 | Arch::Wasm64, _) => ObjectFormat::Wasm,
            (_, Os::Windows) => ObjectFormat::Coff,
            (_, Os::Darwin) => ObjectFormat::MachO,
            _ => ObjectFormat::Elf,
        };
        let c_abi = match (arch, os) {
            (Arch::Wasm32 | Arch::Wasm64, _) => CAbi::Wasm,
            (Arch::X86_64, Os::Windows) => CAbi::Win64,
            (Arch::X86_64, _) => CAbi::SysV64,
            // Darwin and Windows arm64 deviate from AAPCS64 (Darwin variadics
            // and stack packing, Windows HFA variadics); neither is a Silver
            // target.
            (Arch::Aarch64, Os::Windows | Os::Darwin) => CAbi::Unsupported,
            (Arch::Aarch64, _) => CAbi::Aapcs64,
            _ => CAbi::Unsupported,
        };
        let pointer_size = if arch == Arch::Wasm32 { 4 } else { 8 };
        Self {
            triple: triple.to_string(),
            native: false,
            arch,
            os,
            object_format,
            c_abi,
            layout: DataLayout { pointer_size, pointer_align: pointer_size },
        }
    }

    /// The triple, the host's when no target was given.
    pub fn triple(&self) -> &str {
        &self.triple
    }

    /// The triple `--target` named, if any.
    pub fn requested_triple(&self) -> Option<&str> {
        (!self.native).then_some(self.triple.as_str())
    }

    pub fn is_native(&self) -> bool {
        self.native
    }

    pub fn is_wasm(&self) -> bool {
        matches!(self.arch, Arch::Wasm32 | Arch::Wasm64)
    }

    pub fn is_windows(&self) -> bool {
        self.os == Os::Windows
    }

    pub fn is_mingw(&self) -> bool {
        self.triple.to_ascii_lowercase().contains("mingw")
    }

    pub fn is_linux(&self) -> bool {
        self.os == Os::Linux
    }

    pub fn is_x86_64(&self) -> bool {
        self.arch == Arch::X86_64
    }

    /// The C library flavor after a Linux triple's OS (`gnu`, `musl` or
    /// empty). The OS is the second or third component; a `linux` vendor or
    /// environment does not count.
    pub fn linux_env(&self) -> Option<String> {
        let lower = self.triple.to_ascii_lowercase();
        let parts: Vec<&str> = lower.split('-').collect();
        linux_os_index(&parts).map(|os| parts[os + 1..].join("-"))
    }

    /// The architecture spelled like `std::env::consts::ARCH`, for the
    /// architectures Silver runs on.
    pub fn arch_name(&self) -> Option<&'static str> {
        match self.arch {
            Arch::X86_64 => Some("x86_64"),
            Arch::Aarch64 => Some("aarch64"),
            _ => None,
        }
    }

    /// Whether this Linux target differs from the host in architecture or C
    /// library.
    pub fn is_foreign_linux(&self) -> bool {
        let host_env = if cfg!(target_env = "gnu") { "gnu" } else { "musl" };
        self.arch_name() != Some(std::env::consts::ARCH)
            || self.linux_env().is_some_and(|env| !env.is_empty() && env != host_env)
    }

    /// The `arch.<name>` cfg key's name: the triple's first component, or
    /// the host's architecture without a target.
    pub fn cfg_arch(&self) -> &str {
        if self.native {
            return std::env::consts::ARCH;
        }
        self.triple.split('-').next().unwrap_or("unknown")
    }

    /// The `os.<name>` cfg key's name: the component that names a known OS,
    /// else the vendor position. WASI triples (wasm32-wasi, wasm32-wasip1,
    /// wasm32-wasip2) give `wasi` wherever the token sits. Without a target
    /// it is the host's OS.
    pub fn cfg_os(&self) -> &str {
        if self.native {
            return std::env::consts::OS;
        }
        let triple = self.triple.as_str();
        for os in [
            "linux", "darwin", "macos", "windows", "freebsd", "netbsd", "openbsd", "solaris",
            "illumos", "android", "ios", "haiku",
        ] {
            if triple.split('-').any(|part| part == os) {
                return os;
            }
        }
        if triple.split('-').any(|part| part == "wasi" || part.starts_with("wasip")) {
            return "wasi";
        }
        triple.split('-').nth(1).unwrap_or("unknown")
    }

    /// The extension of an object file. The LLVM wasm backend emits wasm
    /// objects, and wasm-ld classifies them by the `.wasm` extension.
    pub fn object_extension(&self) -> &'static str {
        match self.object_format {
            ObjectFormat::Wasm => "o.wasm",
            ObjectFormat::Coff => "obj",
            ObjectFormat::Elf | ObjectFormat::MachO => "o",
        }
    }

    /// The extension of a shared library.
    pub fn shared_library_extension(&self) -> &'static str {
        match self.object_format {
            ObjectFormat::Wasm => "wasm",
            ObjectFormat::Coff => "dll",
            ObjectFormat::Elf | ObjectFormat::MachO => "so",
        }
    }

    /// The suffix of an executable's file name, with its dot.
    pub fn executable_suffix(&self) -> &'static str {
        match self.object_format {
            ObjectFormat::Wasm => ".wasm",
            ObjectFormat::Coff => ".exe",
            ObjectFormat::Elf | ObjectFormat::MachO => "",
        }
    }

    pub fn assembly_extension(&self) -> &'static str {
        if self.is_windows() { "asm" } else { "s" }
    }
}

/// Where `linux` sits among a triple's components: second or third.
fn linux_os_index(parts: &[&str]) -> Option<usize> {
    [2, 1].into_iter().find(|index| parts.get(*index) == Some(&"linux"))
}

/// LLVM's spelling of the host triple. Reading it initializes no backend.
pub fn host_triple() -> String {
    static HOST: std::sync::OnceLock<String> = std::sync::OnceLock::new();
    HOST.get_or_init(|| {
        let triple = inkwell::targets::TargetMachine::get_default_triple();
        triple.as_str().to_string_lossy().into_owned()
    })
    .clone()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn triples_name_their_architecture_os_and_abi() {
        let spec = |triple| TargetSpec::from_triple(triple);
        for (triple, arch, os, format, abi, pointer) in [
            (
                "x86_64-unknown-linux-gnu",
                Arch::X86_64,
                Os::Linux,
                ObjectFormat::Elf,
                CAbi::SysV64,
                8,
            ),
            (
                "x86_64-pc-windows-msvc",
                Arch::X86_64,
                Os::Windows,
                ObjectFormat::Coff,
                CAbi::Win64,
                8,
            ),
            ("AMD64-unknown-freebsd", Arch::X86_64, Os::Other, ObjectFormat::Elf, CAbi::SysV64, 8),
            ("aarch64-linux-musl", Arch::Aarch64, Os::Linux, ObjectFormat::Elf, CAbi::Aapcs64, 8),
            (
                "arm64-apple-darwin",
                Arch::Aarch64,
                Os::Darwin,
                ObjectFormat::MachO,
                CAbi::Unsupported,
                8,
            ),
            (
                "aarch64-unknown-darwin",
                Arch::Aarch64,
                Os::Darwin,
                ObjectFormat::MachO,
                CAbi::Unsupported,
                8,
            ),
            ("wasm32-wasip1", Arch::Wasm32, Os::Wasi, ObjectFormat::Wasm, CAbi::Wasm, 4),
            ("wasm32-unknown-wasi", Arch::Wasm32, Os::Wasi, ObjectFormat::Wasm, CAbi::Wasm, 4),
            (
                "nvptx64-nvidia-cuda",
                Arch::Other,
                Os::Other,
                ObjectFormat::Elf,
                CAbi::Unsupported,
                8,
            ),
        ] {
            let spec = spec(triple);
            assert_eq!(
                (spec.arch, spec.os, spec.object_format, spec.c_abi, spec.layout.pointer_size),
                (arch, os, format, abi, pointer),
                "{triple}"
            );
        }
        assert!(spec("x86_64-w64-mingw32").is_mingw());
        assert_eq!(spec("wasm32-wasip1").layout.primitive(&PrimitiveType::Str), (4, 4));
    }

    #[test]
    fn linux_is_the_os_component_only() {
        let env = |triple| TargetSpec::from_triple(triple).linux_env();
        assert_eq!(env("x86_64-unknown-linux-gnu").as_deref(), Some("gnu"));
        assert_eq!(env("aarch64-linux-musl").as_deref(), Some("musl"));
        assert_eq!(env("x86_64-pc-linux").as_deref(), Some(""));
        for other in ["x86_64-unknown-freebsd-linux", "x86_64-linuxish-freebsd", "wasm32-wasip1"] {
            assert!(!TargetSpec::from_triple(other).is_linux(), "{other}");
        }
    }

    #[test]
    fn cfg_names_follow_the_triple() {
        let names = |triple| {
            let spec = TargetSpec::from_triple(triple);
            (spec.cfg_arch().to_string(), spec.cfg_os().to_string())
        };
        assert_eq!(names("x86_64-unknown-linux-gnu"), ("x86_64".into(), "linux".into()));
        assert_eq!(names("wasm32-unknown-wasip2"), ("wasm32".into(), "wasi".into()));
        assert_eq!(names("aarch64-apple-darwin"), ("aarch64".into(), "darwin".into()));
        assert_eq!(names("riscv64-acme"), ("riscv64".into(), "acme".into()));
        let host = TargetSpec::host();
        assert_eq!(host.cfg_os(), std::env::consts::OS);
        assert_eq!(host.requested_triple(), None);
    }
}
