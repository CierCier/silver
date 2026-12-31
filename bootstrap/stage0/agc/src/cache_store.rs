//! XDG-compliant, content-addressed on-disk cache store for Silver compiler artifacts.
//!
//! Handles cryptographic SHA-256 content key generation, XDG directory discovery,
//! and atomic cache reads/writes for compiled module metadata (`.agm`) and
//! native object code (`.o`).

use std::fs;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};

// ===========================================================================
// Pure-Rust Zero-Dependency SHA-256 Implementation (FIPS 180-4)
// ===========================================================================

#[derive(Clone, Debug)]
pub struct Sha256 {
    state: [u32; 8],
    count: u64,
    buffer: [u8; 64],
}

impl Default for Sha256 {
    fn default() -> Self {
        Self::new()
    }
}

impl Sha256 {
    const K: [u32; 64] = [
        0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4,
        0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe,
        0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f,
        0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7,
        0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc,
        0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b,
        0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116,
        0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
        0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7,
        0xc67178f2,
    ];

    pub fn new() -> Self {
        Self {
            state: [
                0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab,
                0x5be0cd19,
            ],
            count: 0,
            buffer: [0u8; 64],
        }
    }

    pub fn update(&mut self, data: &[u8]) {
        let mut input = data;
        let mut buf_idx = (self.count & 0x3f) as usize;
        self.count += input.len() as u64;

        if buf_idx > 0 {
            let space = 64 - buf_idx;
            if input.len() < space {
                self.buffer[buf_idx..buf_idx + input.len()].copy_from_slice(input);
                return;
            }
            self.buffer[buf_idx..64].copy_from_slice(&input[..space]);
            let block = self.buffer;
            self.transform(&block);
            input = &input[space..];
            buf_idx = 0;
        }

        while input.len() >= 64 {
            let block: [u8; 64] = input[..64].try_into().unwrap();
            self.transform(&block);
            input = &input[64..];
        }

        if !input.is_empty() {
            self.buffer[buf_idx..buf_idx + input.len()].copy_from_slice(input);
        }
    }

    pub fn finalize(mut self) -> [u8; 32] {
        let bit_count = self.count * 8;
        let buf_idx = (self.count & 0x3f) as usize;

        let pad_len = if buf_idx < 56 { 56 - buf_idx } else { 120 - buf_idx };

        let mut padding = [0u8; 64];
        padding[0] = 0x80;
        self.update(&padding[..pad_len]);

        let length_bytes = bit_count.to_be_bytes();
        self.update(&length_bytes);

        let mut result = [0u8; 32];
        for (i, word) in self.state.iter().enumerate() {
            result[i * 4..(i + 1) * 4].copy_from_slice(&word.to_be_bytes());
        }
        result
    }

    pub fn digest(data: &[u8]) -> [u8; 32] {
        let mut hasher = Self::new();
        hasher.update(data);
        hasher.finalize()
    }

    pub fn digest_hex(data: &[u8]) -> String {
        bytes_to_hex(&Self::digest(data))
    }

    fn transform(&mut self, block: &[u8; 64]) {
        let mut w = [0u32; 64];
        for i in 0..16 {
            w[i] = u32::from_be_bytes(block[i * 4..(i + 1) * 4].try_into().unwrap());
        }
        for i in 16..64 {
            let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16].wrapping_add(s0).wrapping_add(w[i - 7]).wrapping_add(s1);
        }

        let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut h] = self.state;

        for (k, word) in Self::K.iter().zip(w) {
            let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let ch = (e & f) ^ (!e & g);
            let temp1 = h.wrapping_add(s1).wrapping_add(ch).wrapping_add(*k).wrapping_add(word);
            let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let maj = (a & b) ^ (a & c) ^ (b & c);
            let temp2 = s0.wrapping_add(maj);

            h = g;
            g = f;
            f = e;
            e = d.wrapping_add(temp1);
            d = c;
            c = b;
            b = a;
            a = temp1.wrapping_add(temp2);
        }

        for (word, value) in self.state.iter_mut().zip([a, b, c, d, e, f, g, h]) {
            *word = word.wrapping_add(value);
        }
    }
}

fn bytes_to_hex(bytes: &[u8]) -> String {
    bytes.iter().map(|b| format!("{b:02x}")).collect()
}

// ===========================================================================
// Content-Addressed Cache Key
// ===========================================================================

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct CacheKey {
    pub hash_hex: String,
    pub module_name: String,
}

impl CacheKey {
    pub fn new(module_name: impl Into<String>, hash_hex: impl Into<String>) -> Self {
        Self { module_name: module_name.into(), hash_hex: hash_hex.into() }
    }
}

pub struct CacheKeyBuilder {
    module_name: String,
    hasher: Sha256,
}

/// Compiler identity for cache keys and artifact compatibility: the crate
/// version, git SHA and internal ABI revision. The ABI revision also invalidates
/// objects built from a dirty tree at the same commit before an ABI migration.
pub fn compiler_cache_version() -> String {
    format!(
        "{}+{}+internal-call-abi5",
        env!("CARGO_PKG_VERSION"),
        option_env!("GIT_SHA").unwrap_or("unknown")
    )
}

/// Cache identity of the running compiler: `compiler_cache_version()` plus the
/// size and modification time of the executable. Rebuilding agc at the same
/// commit changes the binary, so a new build never reuses objects or build
/// manifests written by another build of the compiler (D08). `None` when the
/// executable cannot be inspected.
pub fn compiler_identity() -> Option<&'static str> {
    static IDENTITY: std::sync::OnceLock<Option<String>> = std::sync::OnceLock::new();
    IDENTITY
        .get_or_init(|| {
            // The path can name another build by now, or nothing. On Linux this
            // link stays with the file that runs.
            let meta = fs::metadata("/proc/self/exe")
                .or_else(|_| fs::metadata(std::env::current_exe()?))
                .ok()?;
            let modified =
                meta.modified().ok()?.duration_since(std::time::UNIX_EPOCH).ok()?.as_nanos();
            Some(format!("{}+exe:{}:{modified}", compiler_cache_version(), meta.len()))
        })
        .as_deref()
}

/// The build settings that decide what a unit compiles to. The object key of
/// every unit and the whole-build manifest key hash all of them through
/// [`CacheFingerprint::add_to`], so no key can leave one out.
#[derive(Debug, Clone, Default)]
pub struct CacheFingerprint {
    pub target: crate::target::TargetSpec,
    pub opt_level: Option<String>,
    pub debug_info: bool,
    pub leak_check: bool,
    pub sanitize: crate::codegen::llvm_ir::SanitizeConfig,
    /// The `--cfg` flags, with the sanitizer keys.
    pub cfg_flags: Vec<String>,
    /// What the build emits, as `--emit` spells it.
    pub emit: &'static str,
    pub tree_shake: bool,
    pub test_harness: bool,
}

impl CacheFingerprint {
    pub fn add_to(&self, key: &mut CacheKeyBuilder) {
        // Naming every field makes a new one fail to compile until it is
        // hashed here.
        let Self {
            target,
            opt_level,
            debug_info,
            leak_check,
            sanitize,
            cfg_flags,
            emit,
            tree_shake,
            test_harness,
        } = self;
        key.add_field("target", target.triple());
        // A native build derives the host's `cpu.*` cfg keys, which a build
        // for the host's triple named with `--target` does not.
        key.add_bool("native", target.is_native());
        key.add_field("opt_level", opt_level.as_deref().unwrap_or("0"));
        key.add_list("cfg_flags", cfg_flags);
        key.add_field("emit", emit);
        key.add_bool("tree_shake", *tree_shake);
        key.add_bool("test_harness", *test_harness);
        key.add_bool("debug_info", *debug_info);
        key.add_bool("leak_check", *leak_check);
        key.add_bool("sanitize_address", sanitize.address);
        key.add_bool("sanitize_leak", sanitize.leak);
    }
}

impl CacheKeyBuilder {
    pub fn new(module_name: impl Into<String>) -> Self {
        let mut builder = Self { module_name: module_name.into(), hasher: Sha256::new() };
        builder.add_str("module_name");
        builder.add_str(&builder.module_name.clone());
        builder
    }

    pub fn add_str(&mut self, text: &str) -> &mut Self {
        self.add_bytes(text.as_bytes())
    }

    /// Adds `bytes` with their length, so adjacent inputs cannot trade bytes.
    pub fn add_bytes(&mut self, bytes: &[u8]) -> &mut Self {
        self.hasher.update(&(bytes.len() as u64).to_be_bytes());
        self.hasher.update(bytes);
        self
    }

    /// Adds the path and content of a file read through `vfs`.
    pub fn add_file(&mut self, path: &Path, vfs: &dyn crate::vfs::Vfs) -> io::Result<&mut Self> {
        let bytes = vfs.read(path)?;
        let digest = Sha256::digest(&bytes);
        self.add_str(path.to_str().unwrap_or_default());
        self.hasher.update(&(bytes.len() as u64).to_be_bytes());
        self.hasher.update(&digest);
        Ok(self)
    }

    pub fn add_bool(&mut self, name: &str, value: bool) -> &mut Self {
        self.add_field(name, if value { "1" } else { "0" })
    }

    /// A named input, such as `target` or `opt_level`.
    pub fn add_field(&mut self, name: &str, value: &str) -> &mut Self {
        self.add_str(name).add_str(value)
    }

    /// A named list, with its length, so that two lists cannot trade
    /// entries and an empty one still counts.
    pub fn add_list(&mut self, name: &str, items: &[String]) -> &mut Self {
        self.add_field(name, &items.len().to_string());
        for item in items {
            self.add_str(item);
        }
        self
    }

    /// A named list of paths, hashed as the bytes the OS stores, so that two
    /// paths that are not UTF-8 stay apart.
    pub fn add_paths(&mut self, name: &str, paths: &[PathBuf]) -> &mut Self {
        self.add_field(name, &paths.len().to_string());
        for path in paths {
            self.add_bytes(path.as_os_str().as_encoded_bytes());
        }
        self
    }

    pub fn add_dependencies(&mut self, deps: &[(String, String)]) -> &mut Self {
        self.add_str("dependencies");
        self.hasher.update(&(deps.len() as u64).to_be_bytes());
        let mut sorted = deps.to_vec();
        sorted.sort();
        for (name, hash) in sorted {
            self.add_str("dep").add_str(&name).add_str(&hash);
        }
        self
    }

    pub fn finish(self) -> CacheKey {
        let digest = self.hasher.finalize();
        let hash_hex = bytes_to_hex(&digest);
        CacheKey::new(self.module_name, hash_hex)
    }
}

static STAGING_SEQUENCE: AtomicU64 = AtomicU64::new(0);

fn read_array_at<const N: usize>(bytes: &[u8], offset: usize) -> Option<[u8; N]> {
    bytes.get(offset..offset.checked_add(N)?)?.try_into().ok()
}

fn read_u16_at(bytes: &[u8], offset: usize, little_endian: bool) -> Option<u16> {
    let from = if little_endian { u16::from_le_bytes } else { u16::from_be_bytes };
    read_array_at(bytes, offset).map(from)
}

fn read_u32_at(bytes: &[u8], offset: usize, little_endian: bool) -> Option<u32> {
    let from = if little_endian { u32::from_le_bytes } else { u32::from_be_bytes };
    read_array_at(bytes, offset).map(from)
}

fn read_u64_at(bytes: &[u8], offset: usize, little_endian: bool) -> Option<u64> {
    let from = if little_endian { u64::from_le_bytes } else { u64::from_be_bytes };
    read_array_at(bytes, offset).map(from)
}

fn range_fits(bytes: &[u8], offset: usize, len: usize) -> bool {
    offset.checked_add(len).is_some_and(|end| end <= bytes.len())
}

fn elf_object_is_well_formed(bytes: &[u8]) -> bool {
    if !bytes.starts_with(b"\x7fELF") {
        return false;
    }

    let (
        header_len,
        section_len,
        little_endian,
        address_len,
        section_entry_offset,
        section_count_offset,
    ) = match (bytes.get(4), bytes.get(5)) {
        (Some(1), Some(1)) => (52, 40, true, 4, 46, 48),
        (Some(1), Some(2)) => (52, 40, false, 4, 46, 48),
        (Some(2), Some(1)) => (64, 64, true, 8, 58, 60),
        (Some(2), Some(2)) => (64, 64, false, 8, 58, 60),
        _ => return false,
    };
    if bytes.get(6) != Some(&1) || bytes.len() < header_len {
        return false;
    }

    // An offset or size field, four or eight bytes wide with the file class.
    let word = |bytes: &[u8], narrow: usize, wide: usize| {
        if address_len == 4 {
            read_u32_at(bytes, narrow, little_endian).map(|value| value as usize)
        } else {
            read_u64_at(bytes, wide, little_endian).and_then(|value| usize::try_from(value).ok())
        }
        .unwrap_or(usize::MAX)
    };
    let section_offset = word(bytes, 32, 40);
    let section_entry_len =
        read_u16_at(bytes, section_entry_offset, little_endian).unwrap_or(0) as usize;
    let section_count =
        read_u16_at(bytes, section_count_offset, little_endian).unwrap_or(0) as usize;
    if section_count == 0
        || section_entry_len != section_len
        || !range_fits(bytes, section_offset, section_entry_len.saturating_mul(section_count))
    {
        return false;
    }

    for index in 0..section_count {
        let Some(section) = section_offset
            .checked_add(section_entry_len.saturating_mul(index))
            .and_then(|offset| bytes.get(offset..))
        else {
            return false;
        };
        let section_type = read_u32_at(section, 4, little_endian).unwrap_or(u32::MAX);
        let (data_offset, data_len) = (word(section, 16, 24), word(section, 20, 32));
        if section_type != 8 && !range_fits(bytes, data_offset, data_len) {
            return false;
        }
    }
    true
}

/// Regular COFF objects cap sections at 65279 (larger values are reserved
/// indices). The 96-section cap applies to PE images, not objects: one
/// COMDAT section per generic instance routinely exceeds it.
const COFF_MAX_SECTIONS: usize = 0xFEFF;
const COFF_SCN_CNT_UNINITIALIZED_DATA: u32 = 0x80;

/// `ANON_OBJECT_HEADER_BIGOBJ` class id: what LLVM writes for objects past
/// the regular section limit (`/bigobj`).
const COFF_BIGOBJ_CLASS_ID: [u8; 16] = [
    0xc7, 0xa1, 0xba, 0xd1, 0xee, 0xba, 0xa9, 0x4b, 0xaf, 0x20, 0xfa, 0xf6, 0x6a, 0xa4, 0xdc, 0xb8,
];

fn coff_object_is_well_formed(bytes: &[u8]) -> bool {
    if bytes.len() < 20 {
        return false;
    }
    let sig1 = read_u16_at(bytes, 0, true).unwrap_or(0);
    let sig2 = read_u16_at(bytes, 2, true).unwrap_or(0);
    let is_bigobj =
        sig1 == 0 && sig2 == 0xFFFF && bytes.get(12..28) == Some(&COFF_BIGOBJ_CLASS_ID[..]);
    // (machine, section count, section table offset, symbol table, symbol size)
    let (machine, section_count, section_table, symbol_offset, symbol_count, symbol_size) =
        if is_bigobj {
            if bytes.len() < 56 {
                return false;
            }
            (
                read_u16_at(bytes, 6, true).unwrap_or(0),
                read_u32_at(bytes, 44, true).unwrap_or(0) as usize,
                56usize,
                read_u32_at(bytes, 48, true).unwrap_or(u32::MAX) as usize,
                read_u32_at(bytes, 52, true).unwrap_or(u32::MAX) as usize,
                20usize,
            )
        } else {
            let optional_len = read_u16_at(bytes, 16, true).unwrap_or(u16::MAX) as usize;
            (
                sig1,
                sig2 as usize,
                20usize.saturating_add(optional_len),
                read_u32_at(bytes, 8, true).unwrap_or(u32::MAX) as usize,
                read_u32_at(bytes, 12, true).unwrap_or(u32::MAX) as usize,
                18usize,
            )
        };
    if machine == 0
        || section_count == 0
        || (!is_bigobj && section_count > COFF_MAX_SECTIONS)
        || !range_fits(bytes, section_table, section_count.saturating_mul(40))
        || (symbol_count > 0
            && !range_fits(bytes, symbol_offset, symbol_count.saturating_mul(symbol_size)))
    {
        return false;
    }

    (0..section_count).all(|index| {
        let Some(section) = section_table
            .checked_add(index.saturating_mul(40))
            .and_then(|offset| bytes.get(offset..))
        else {
            return false;
        };
        let size = read_u32_at(section, 16, true).unwrap_or(u32::MAX) as usize;
        let offset = read_u32_at(section, 20, true).unwrap_or(u32::MAX) as usize;
        let flags = read_u32_at(section, 36, true).unwrap_or(0);
        // An object's `.bss` records its memory size in SizeOfRawData but has
        // no bytes in the file (PointerToRawData 0). A nonzero pointer must
        // still lie in the file, whatever the flags say.
        size == 0
            || (offset == 0 && flags & COFF_SCN_CNT_UNINITIALIZED_DATA != 0)
            || range_fits(bytes, offset, size)
    })
}

fn macho_object_is_well_formed(bytes: &[u8]) -> bool {
    let (header_len, little_endian) = match bytes.get(..4) {
        Some([0xce, 0xfa, 0xed, 0xfe]) => (28, true),
        Some([0xcf, 0xfa, 0xed, 0xfe]) => (32, true),
        Some([0xfe, 0xed, 0xfa, 0xce]) => (28, false),
        Some([0xfe, 0xed, 0xfa, 0xcf]) => (32, false),
        _ => return false,
    };
    let command_count = read_u32_at(bytes, 16, little_endian).unwrap_or(u32::MAX) as usize;
    let command_len = read_u32_at(bytes, 20, little_endian).unwrap_or(u32::MAX) as usize;
    bytes.len() >= header_len && range_fits(bytes, header_len, command_len) && command_count > 0
}

fn wasm_object_is_well_formed(bytes: &[u8]) -> bool {
    if !bytes.starts_with(b"\0asm\x01\0\0\0") {
        return false;
    }

    let mut cursor = 8;
    while cursor < bytes.len() {
        cursor += 1;
        let mut size = 0usize;
        let mut shift = 0;
        loop {
            let Some(&byte) = bytes.get(cursor) else {
                return false;
            };
            cursor += 1;
            let value = usize::from(byte & 0x7f);
            if shift >= usize::BITS || value > (usize::MAX >> shift) {
                return false;
            }
            size |= value << shift;
            if byte & 0x80 == 0 {
                break;
            }
            shift += 7;
            if shift >= usize::BITS {
                return false;
            }
        }
        let Some(end) = cursor.checked_add(size) else {
            return false;
        };
        if end > bytes.len() {
            return false;
        }
        cursor = end;
    }
    true
}

fn object_bytes_are_well_formed(bytes: &[u8]) -> bool {
    elf_object_is_well_formed(bytes)
        || coff_object_is_well_formed(bytes)
        || macho_object_is_well_formed(bytes)
        || wasm_object_is_well_formed(bytes)
}

/// Header of an object set: the root objects of one executable, which
/// stage0 may emit as several parallel partitions. Followed by a u32 object
/// count and, per object, a u64 length and the object bytes (little endian).
/// One file keeps the set atomic under per-file pruning.
const OBJECT_SET_MAGIC: &[u8; 8] = b"agcobjs\0";

fn encode_object_set(objects: &[Vec<u8>]) -> Vec<u8> {
    let mut bytes = OBJECT_SET_MAGIC.to_vec();
    bytes.extend_from_slice(&(objects.len() as u32).to_le_bytes());
    for object in objects {
        bytes.extend_from_slice(&(object.len() as u64).to_le_bytes());
        bytes.extend_from_slice(object);
    }
    bytes
}

/// The objects of an encoded set, or `None` unless every one is well formed.
fn decode_object_set(bytes: &[u8]) -> Option<Vec<&[u8]>> {
    let rest = bytes.strip_prefix(OBJECT_SET_MAGIC)?;
    let (count, mut rest) = rest.split_first_chunk::<4>()?;
    let count = u32::from_le_bytes(*count);
    let mut objects = Vec::new();
    for _ in 0..count {
        let (len, tail) = rest.split_first_chunk::<8>()?;
        let len = usize::try_from(u64::from_le_bytes(*len)).ok()?;
        let object = tail.get(..len)?;
        if !object_bytes_are_well_formed(object) {
            return None;
        }
        objects.push(object);
        rest = &tail[len..];
    }
    (rest.is_empty() && !objects.is_empty()).then_some(objects)
}

fn object_set_is_well_formed(bytes: &[u8]) -> bool {
    decode_object_set(bytes).is_some()
}

fn agm_bytes_are_well_formed(bytes: &[u8]) -> bool {
    crate::module_artifact::ModuleArtifact::from_bytes(bytes).is_ok()
}

fn invalid_artifact_error(kind: &str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, format!("invalid cached {kind} artifact"))
}

struct StagedFile {
    path: PathBuf,
    published: bool,
}

impl StagedFile {
    fn create(path: PathBuf, bytes: &[u8]) -> io::Result<Self> {
        let staged = Self { path, published: false };
        let write_result = (|| {
            let mut file = fs::File::create(&staged.path)?;
            file.write_all(bytes)?;
            file.sync_all()
        })();
        if let Err(error) = write_result {
            drop(staged);
            return Err(error);
        }
        Ok(staged)
    }

    fn publish(&mut self, destination: &Path) -> io::Result<()> {
        fs::rename(&self.path, destination)?;
        self.published = true;
        Ok(())
    }
}

impl Drop for StagedFile {
    fn drop(&mut self) {
        if !self.published {
            let _ = fs::remove_file(&self.path);
        }
    }
}

// ===========================================================================
// XDG Directory Resolution & Cache Store
// ===========================================================================

#[derive(Debug, Clone)]
pub struct CachedModule {
    pub key: CacheKey,
    pub agm_path: PathBuf,
    pub obj_path: PathBuf,
}

#[derive(Debug, Clone)]
pub struct CacheStore {
    root_dir: PathBuf,
}

impl CacheStore {
    /// Resolves the default XDG-compliant cache root directory:
    /// 1. `$SILVER_CACHE_DIR` if set.
    /// 2. `$XDG_CACHE_HOME/silver` if `$XDG_CACHE_HOME` is set.
    /// 3. Platform fallback:
    ///    - Windows: `%LOCALAPPDATA%/silver/cache` or `~/.cache/silver`
    ///    - macOS: `~/Library/Caches/silver`
    ///    - Linux/Other: `~/.cache/silver`
    pub fn default_cache_dir() -> PathBuf {
        if let Some(override_dir) = std::env::var_os("SILVER_CACHE_DIR") {
            return PathBuf::from(override_dir);
        }

        if let Some(xdg_cache) = std::env::var_os("XDG_CACHE_HOME") {
            return PathBuf::from(xdg_cache).join("silver");
        }

        #[cfg(target_os = "windows")]
        {
            if let Some(local_app_data) = std::env::var_os("LOCALAPPDATA") {
                return PathBuf::from(local_app_data).join("silver").join("cache");
            }
        }

        #[cfg(target_os = "macos")]
        {
            if let Some(home) = std::env::var_os("HOME") {
                return PathBuf::from(home).join("Library").join("Caches").join("silver");
            }
        }

        if let Some(home) = std::env::var_os("HOME") {
            PathBuf::from(home).join(".cache").join("silver")
        } else {
            PathBuf::from(".silver_cache")
        }
    }

    pub fn new() -> io::Result<Self> {
        Self::with_dir(Self::default_cache_dir())
    }

    pub fn with_dir(root_dir: PathBuf) -> io::Result<Self> {
        let store = Self { root_dir };
        store.ensure_dirs()?;
        Ok(store)
    }

    pub fn root_dir(&self) -> &Path {
        &self.root_dir
    }

    pub fn agm_dir(&self) -> PathBuf {
        self.root_dir.join("agm")
    }

    pub fn obj_dir(&self) -> PathBuf {
        self.root_dir.join("obj")
    }

    pub fn tmp_dir(&self) -> PathBuf {
        self.root_dir.join("tmp")
    }

    /// Whole-build manifests (see `build_manifest`).
    pub fn manifest_dir(&self) -> PathBuf {
        self.root_dir.join("manifest")
    }

    fn lock_dir(&self) -> PathBuf {
        self.root_dir.join("locks")
    }

    pub fn ensure_dirs(&self) -> io::Result<()> {
        fs::create_dir_all(self.agm_dir())?;
        fs::create_dir_all(self.obj_dir())?;
        fs::create_dir_all(self.tmp_dir())?;
        fs::create_dir_all(self.manifest_dir())?;
        fs::create_dir_all(self.lock_dir())?;
        Ok(())
    }

    fn open_lock(&self, name: &str) -> io::Result<fs::File> {
        fs::OpenOptions::new()
            .create(true)
            .truncate(false)
            .read(true)
            .write(true)
            .open(self.lock_dir().join(name))
    }

    // Acquire the store lock before any key lock. Shared store locks allow
    // unrelated keys to proceed while exclusive maintenance waits for all I/O.
    fn lock_store(&self, exclusive: bool) -> io::Result<fs::File> {
        fs::create_dir_all(self.lock_dir())?;
        let lock = self.open_lock("store.lock")?;
        if exclusive {
            lock.lock()?;
        } else {
            lock.lock_shared()?;
        }
        Ok(lock)
    }

    fn lock_key(&self, key: &CacheKey) -> io::Result<fs::File> {
        let lock = self.open_lock(&format!("{}.lock", key.hash_hex))?;
        lock.lock()?;
        Ok(lock)
    }

    fn remove_file_if_exists(path: &Path) -> io::Result<()> {
        match fs::remove_file(path) {
            Ok(()) => Ok(()),
            Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
            Err(error) => Err(error),
        }
    }

    fn discard_artifact(path: &Path) {
        let _ = Self::remove_file_if_exists(path);
    }

    fn discard_pair(agm_path: &Path, obj_path: &Path) {
        Self::discard_artifact(agm_path);
        Self::discard_artifact(obj_path);
    }

    fn artifact_is_valid(path: &Path, validate: fn(&[u8]) -> bool) -> bool {
        fs::read(path).is_ok_and(|bytes| validate(&bytes))
    }

    fn staging_path(&self, key: &CacheKey, kind: &str) -> PathBuf {
        let sequence = STAGING_SEQUENCE.fetch_add(1, Ordering::Relaxed);
        self.tmp_dir().join(format!(
            "{}.{}.{}.tmp.{kind}",
            key.hash_hex,
            std::process::id(),
            sequence
        ))
    }

    pub fn agm_path(&self, key: &CacheKey) -> PathBuf {
        self.agm_dir().join(format!("{}.agm", key.hash_hex))
    }

    pub fn obj_path(&self, key: &CacheKey) -> PathBuf {
        self.obj_dir().join(format!("{}.o", key.hash_hex))
    }

    /// Takes the shared store lock, creates the directories, then takes the key's lock.
    fn lock_for_write(&self, key: &CacheKey) -> io::Result<[fs::File; 2]> {
        let store_lock = self.lock_store(false)?;
        self.ensure_dirs()?;
        Ok([store_lock, self.lock_key(key)?])
    }

    fn lock_for_read(&self, key: &CacheKey) -> Option<[fs::File; 2]> {
        Some([self.lock_store(false).ok()?, self.lock_key(key).ok()?])
    }

    /// Stages `bytes` and renames them over `destination`, unless it already
    /// holds a valid artifact.
    fn put_file(
        &self,
        key: &CacheKey,
        kind: &str,
        destination: PathBuf,
        bytes: &[u8],
        validate: fn(&[u8]) -> bool,
    ) -> io::Result<PathBuf> {
        let _locks = self.lock_for_write(key)?;
        if Self::artifact_is_valid(&destination, validate) {
            return Ok(destination);
        }
        let mut staged = StagedFile::create(self.staging_path(key, kind), bytes)?;
        Self::remove_file_if_exists(&destination)?;
        staged.publish(&destination)?;
        Ok(destination)
    }

    /// Query the cache for a compiled module and its corresponding object file.
    ///
    /// Missing, incomplete, unreadable, or malformed entries are discarded so
    /// the caller recompiles the module from source.
    pub fn get(&self, key: &CacheKey) -> Option<CachedModule> {
        let _locks = self.lock_for_read(key)?;
        let agm_path = self.agm_path(key);
        let obj_path = self.obj_path(key);
        let valid = Self::artifact_is_valid(&agm_path, agm_bytes_are_well_formed)
            && Self::artifact_is_valid(&obj_path, object_bytes_are_well_formed);

        if valid {
            Some(CachedModule { key: key.clone(), agm_path, obj_path })
        } else {
            Self::discard_pair(&agm_path, &obj_path);
            None
        }
    }

    /// Publishes `.agm` metadata and its `.o` object to the cache.
    ///
    /// Both files are fully staged before either final path is changed. The
    /// metadata file is published last and is the pair's completion marker.
    pub fn put(
        &self,
        key: &CacheKey,
        agm_bytes: &[u8],
        obj_bytes: &[u8],
    ) -> io::Result<CachedModule> {
        if !agm_bytes_are_well_formed(agm_bytes) {
            return Err(invalid_artifact_error("module metadata"));
        }
        if !object_bytes_are_well_formed(obj_bytes) {
            return Err(invalid_artifact_error("object"));
        }

        let _locks = self.lock_for_write(key)?;
        let cached = CachedModule {
            key: key.clone(),
            agm_path: self.agm_path(key),
            obj_path: self.obj_path(key),
        };

        if Self::artifact_is_valid(&cached.agm_path, agm_bytes_are_well_formed)
            && Self::artifact_is_valid(&cached.obj_path, object_bytes_are_well_formed)
        {
            return Ok(cached);
        }

        let mut staged_agm = StagedFile::create(self.staging_path(key, "agm"), agm_bytes)?;
        let mut staged_obj = StagedFile::create(self.staging_path(key, "o"), obj_bytes)?;

        Self::remove_file_if_exists(&cached.agm_path)?;
        Self::remove_file_if_exists(&cached.obj_path)?;

        if let Err(error) =
            staged_obj.publish(&cached.obj_path).and_then(|()| staged_agm.publish(&cached.agm_path))
        {
            Self::discard_pair(&cached.agm_path, &cached.obj_path);
            return Err(error);
        }

        Ok(cached)
    }

    /// Checks for a cached standalone object artifact.
    pub fn get_obj(&self, key: &CacheKey) -> Option<PathBuf> {
        let _locks = self.lock_for_read(key)?;
        let path = self.obj_path(key);
        if Self::artifact_is_valid(&path, object_bytes_are_well_formed) {
            Some(path)
        } else {
            Self::discard_artifact(&path);
            None
        }
    }

    /// Atomically stores a standalone object artifact.
    pub fn put_obj(&self, key: &CacheKey, obj_bytes: &[u8]) -> io::Result<PathBuf> {
        if !object_bytes_are_well_formed(obj_bytes) {
            return Err(invalid_artifact_error("object"));
        }
        self.put_file(key, "o", self.obj_path(key), obj_bytes, object_bytes_are_well_formed)
    }

    fn manifest_path(&self, key: &CacheKey) -> PathBuf {
        self.manifest_dir().join(format!("{}.manifest", key.hash_hex))
    }

    /// Reads a build manifest. The caller decodes and verifies it.
    pub fn get_manifest(&self, key: &CacheKey) -> Option<Vec<u8>> {
        let _locks = self.lock_for_read(key)?;
        fs::read(self.manifest_path(key)).ok()
    }

    /// Atomically replaces a build manifest.
    pub fn put_manifest(&self, key: &CacheKey, bytes: &[u8]) -> io::Result<()> {
        let _locks = self.lock_for_write(key)?;
        let mut staged = StagedFile::create(self.staging_path(key, "manifest"), bytes)?;
        staged.publish(&self.manifest_path(key))
    }

    pub fn objs_path(&self, key: &CacheKey) -> PathBuf {
        self.obj_dir().join(format!("{}.objs", key.hash_hex))
    }

    /// Reads a cached object set (see [`Self::put_objs`]), in link order.
    pub fn get_objs(&self, key: &CacheKey) -> Option<Vec<Vec<u8>>> {
        let _locks = self.lock_for_read(key)?;
        let path = self.objs_path(key);
        let objects = fs::read(&path).ok().and_then(|bytes| {
            decode_object_set(&bytes).map(|set| set.into_iter().map(<[u8]>::to_vec).collect())
        });
        if objects.is_none() {
            Self::discard_artifact(&path);
        }
        objects
    }

    /// Atomically stores the objects of one compilation unit as a single
    /// artifact, so a hit always yields the complete set.
    pub fn put_objs(&self, key: &CacheKey, objects: &[Vec<u8>]) -> io::Result<PathBuf> {
        let bytes = encode_object_set(objects);
        if !object_set_is_well_formed(&bytes) {
            return Err(invalid_artifact_error("object set"));
        }
        self.put_file(key, "objs", self.objs_path(key), &bytes, object_set_is_well_formed)
    }

    /// Compute summary statistics of the cache store.
    pub fn stats(&self) -> io::Result<CacheStats> {
        let _store_lock = self.lock_store(false)?;
        let mut stats = CacheStats { root_dir: self.root_dir.clone(), ..Default::default() };

        let now = std::time::SystemTime::now();
        let agm = files_in(&self.agm_dir());
        let obj = files_in(&self.obj_dir());
        let size = |files: &[(PathBuf, fs::Metadata)]| {
            files.iter().map(|(_, meta)| meta.len()).sum::<u64>()
        };
        (stats.agm_count, stats.agm_bytes) = (agm.len(), size(&agm));
        (stats.obj_count, stats.obj_bytes) = (obj.len(), size(&obj));
        stats.total_bytes = stats.agm_bytes + stats.obj_bytes;
        stats.total_files = stats.agm_count + stats.obj_count;

        let modified = || agm.iter().chain(&obj).filter_map(|(_, meta)| meta.modified().ok());
        let age =
            |time: std::time::SystemTime| now.duration_since(time).ok().map(|age| age.as_secs());
        stats.oldest_entry_age_secs = modified().min().and_then(age);
        stats.newest_entry_age_secs = modified().max().and_then(age);

        Ok(stats)
    }

    /// Prune cache entries until total disk usage is under `max_bytes`.
    /// Evicts the oldest files first based on modification time (mtime).
    /// Returns the number of files deleted and total bytes freed.
    pub fn prune_to_max_size(&self, max_bytes: u64) -> io::Result<(usize, u64)> {
        let _store_lock = self.lock_store(true)?;
        let mut files: Vec<(PathBuf, u64, std::time::SystemTime)> =
            [self.agm_dir(), self.obj_dir(), self.manifest_dir()]
                .iter()
                .flat_map(|dir| files_in(dir))
                .map(|(path, meta)| {
                    let mtime = meta.modified().unwrap_or(std::time::SystemTime::UNIX_EPOCH);
                    (path, meta.len(), mtime)
                })
                .collect();
        let total_bytes: u64 = files.iter().map(|file| file.1).sum();

        if total_bytes <= max_bytes {
            return Ok((0, 0));
        }

        // Sort oldest first
        files.sort_by_key(|f| f.2);

        let mut deleted_count = 0;
        let mut freed_bytes = 0;

        for (path, size, _) in files {
            if total_bytes.saturating_sub(freed_bytes) <= max_bytes {
                break;
            }
            if fs::remove_file(&path).is_ok() {
                deleted_count += 1;
                freed_bytes += size;
            }
        }

        Ok((deleted_count, freed_bytes))
    }
}

/// The regular files directly in `dir`; unreadable entries are left out.
fn files_in(dir: &Path) -> Vec<(PathBuf, fs::Metadata)> {
    fs::read_dir(dir)
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|entry| Some((entry.path(), entry.metadata().ok()?)))
        .filter(|(_, meta)| meta.is_file())
        .collect()
}

#[derive(Debug, Clone, Default)]
pub struct CacheStats {
    pub root_dir: PathBuf,
    pub agm_count: usize,
    pub agm_bytes: u64,
    pub obj_count: usize,
    pub obj_bytes: u64,
    pub total_bytes: u64,
    pub total_files: usize,
    pub oldest_entry_age_secs: Option<u64>,
    pub newest_entry_age_secs: Option<u64>,
}

/// Parse human-readable size strings like "500M", "1G", "100KB", "1048576" into bytes.
pub fn parse_size_to_bytes(s: &str) -> Option<u64> {
    let s = s.trim();
    if s.is_empty() {
        return None;
    }
    let units: [(&[&str], u64); 4] = [
        (&["G", "g", "GB", "gb"], 1024 * 1024 * 1024),
        (&["M", "m", "MB", "mb"], 1024 * 1024),
        (&["K", "k", "KB", "kb"], 1024),
        (&["B", "b"], 1),
    ];
    let (num_str, unit) = units
        .into_iter()
        .find_map(|(suffixes, unit)| {
            Some((suffixes.iter().find_map(|suffix| s.strip_suffix(suffix))?, unit))
        })
        .unwrap_or((s, 1024 * 1024)); // Default unit is MB
    let num: f64 = num_str.trim().parse().ok()?;
    Some((num * unit as f64) as u64)
}

// ===========================================================================
// Unit Tests
// ===========================================================================

#[cfg(test)]
mod tests {
    use super::*;
    use inkwell::OptimizationLevel;
    use inkwell::context::Context;
    use inkwell::targets::{FileType, InitializationConfig, Target, TargetMachine};

    /// A real, empty object for the host.
    fn host_object() -> Vec<u8> {
        Target::initialize_native(&InitializationConfig::default()).unwrap();
        let triple = TargetMachine::get_default_triple();
        let machine = crate::codegen::llvm_ir::entry::create_target_machine(
            triple.as_str().to_str().unwrap(),
            OptimizationLevel::None,
        )
        .unwrap();
        let context = Context::create();
        let module = context.create_module("empty");
        let buffer = machine.write_to_memory_buffer(&module, FileType::Object).unwrap();
        crate::codegen::llvm_ir::entry::object_bytes(&buffer)
    }

    #[test]
    fn object_set_round_trips_and_a_damaged_set_is_a_miss() {
        let dir = std::env::temp_dir().join(format!("agc-object-set-{}", std::process::id()));
        let store = CacheStore::with_dir(dir.clone()).unwrap();
        let key = CacheKey::new("root", "0123abcd");
        let objects = vec![host_object(), host_object()];

        store.put_objs(&key, &objects).unwrap();
        assert_eq!(store.get_objs(&key), Some(objects));

        let path = store.objs_path(&key);
        let bytes = fs::read(&path).unwrap();
        fs::write(&path, &bytes[..bytes.len() - 1]).unwrap();
        assert_eq!(store.get_objs(&key), None);
        assert!(!path.exists(), "a damaged set is discarded");
        let _ = fs::remove_dir_all(&dir);
    }

    /// `module` as a Windows COFF object.
    fn coff_object(module: &inkwell::module::Module) -> Vec<u8> {
        Target::initialize_x86(&InitializationConfig::default());
        let machine = crate::codegen::llvm_ir::entry::create_target_machine(
            "x86_64-pc-windows-msvc",
            OptimizationLevel::None,
        )
        .unwrap();
        let buffer = machine.write_to_memory_buffer(module, FileType::Object).unwrap();
        crate::codegen::llvm_ir::entry::object_bytes(&buffer)
    }

    /// A COFF object with one COMDAT section per function, as codegen emits
    /// for generic instances.
    fn coff_object_with_comdats(functions: usize) -> Vec<u8> {
        let context = Context::create();
        let module = context.create_module("comdats");
        let fn_type = context.void_type().fn_type(&[], false);
        for index in 0..functions {
            let name = format!("instance_{index}");
            let function = module.add_function(&name, fn_type, None);
            let block = context.append_basic_block(function, "entry");
            let builder = context.create_builder();
            builder.position_at_end(block);
            builder.build_return(None).unwrap();
            let comdat = module.get_or_insert_comdat(&name);
            comdat.set_selection_kind(inkwell::comdat::ComdatSelectionKind::Any);
            function.as_global_value().set_comdat(comdat);
        }
        coff_object(&module)
    }

    #[test]
    fn coff_objects_past_the_image_section_limit_are_well_formed() {
        let object = coff_object_with_comdats(200);
        let section_count = read_u16_at(&object, 2, true).unwrap();
        assert!(section_count > 96, "fixture must exceed 96 sections");
        assert!(object_bytes_are_well_formed(&object));
        assert!(!object_bytes_are_well_formed(&object[..object.len() / 2]));
    }

    #[test]
    fn coff_bss_larger_than_the_file_is_well_formed() {
        let context = Context::create();
        let module = context.create_module("bss");
        let array = context.i8_type().array_type(1 << 20);
        let global = module.add_global(array, None, "zeroed");
        global.set_initializer(&array.const_zero());
        let object = coff_object(&module);
        assert!(object.len() < 1 << 20, "fixture's .bss must outgrow the file");
        assert!(object_bytes_are_well_formed(&object));

        // The same .bss pointing into the file is out of range, not exempt.
        let section_count = read_u16_at(&object, 2, true).unwrap() as usize;
        let table = 20 + read_u16_at(&object, 16, true).unwrap() as usize;
        let bss = (0..section_count)
            .map(|index| table + index * 40)
            .find(|&header| {
                read_u32_at(&object, header + 36, true).unwrap() & COFF_SCN_CNT_UNINITIALIZED_DATA
                    != 0
            })
            .expect("fixture has a .bss section");
        let mut corrupt = object;
        corrupt[bss + 20..bss + 24].copy_from_slice(&1u32.to_le_bytes());
        assert!(!object_bytes_are_well_formed(&corrupt));
    }

    #[test]
    fn coff_bigobj_headers_are_well_formed() {
        // Bigobj header (56 bytes) + one 40-byte empty section header.
        let mut object = vec![0u8; 56 + 40];
        object[2..4].copy_from_slice(&0xFFFFu16.to_le_bytes());
        object[4..6].copy_from_slice(&2u16.to_le_bytes());
        object[6..8].copy_from_slice(&0x8664u16.to_le_bytes());
        object[12..28].copy_from_slice(&COFF_BIGOBJ_CLASS_ID);
        object[44..48].copy_from_slice(&1u32.to_le_bytes());
        assert!(object_bytes_are_well_formed(&object));

        object[44..48].copy_from_slice(&2u32.to_le_bytes());
        assert!(!object_bytes_are_well_formed(&object), "section table overruns");
    }
}
