//! C ABI struct classification for LLVM code generation.
//!
//! A struct crossing an `extern "C"` boundary by value is classified per
//! target into a [`StructPass`]: the LLVM type that carries it in registers,
//! or one of the two by-reference forms. Scalars never come through here.
//!
//! References:
//! - System V AMD64 psABI (https://gitlab.com/x86-psABIs/x86-64-ABI)
//! - Microsoft x64 conventions (https://learn.microsoft.com/en-us/cpp/build/x64-software-conventions)
//! - AAPCS64 (https://github.com/ARM-software/abi-aa/blob/main/aapcs64/aapcs64.rst)
//! - WebAssembly Basic C ABI (https://github.com/WebAssembly/tool-conventions/blob/main/BasicCABI.md)
//!
//! Each handler places a struct in the same registers and stack slots as
//! clang 22. The LLVM carrier type can still differ from clang's, as with
//! `i64` where clang uses `ptr` for an AArch64 struct holding one pointer.
use std::num::NonZeroU32;

use inkwell::AddressSpace;
use inkwell::context::Context;
use inkwell::targets::TargetData;
use inkwell::types::{BasicType, BasicTypeEnum, FloatType, StructType};

/// Which side of a call a C-ABI value is on.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum AbiSlot {
    Argument,
    /// An argument of a struct type that no longer fits in the registers.
    StackArgument,
    Result,
}

/// How one by-value C struct crosses a call.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum StructPass<'ctx> {
    /// As a value of `ty`, reinterpreted from the struct's bytes. `ty` equal to
    /// the struct type means no reinterpretation. `stack_align` is the
    /// `alignstack` attribute for a value that spills to the stack.
    Direct {
        ty: BasicTypeEnum<'ctx>,
        stack_align: Option<u64>,
    },
    /// As a copy in the caller's outgoing argument area (`byval`). Arguments only.
    ByVal,
    /// Through a pointer to a caller-owned copy. For a result this is the
    /// hidden `sret` slot.
    Indirect,
}

impl<'ctx> StructPass<'ctx> {
    fn direct(ty: impl BasicType<'ctx>) -> Self {
        Self::Direct {
            ty: ty.as_basic_type_enum(),
            stack_align: None,
        }
    }

    /// The LLVM type of the argument or result that carries the struct.
    /// By-reference forms are pointers; an `Indirect` result has no LLVM
    /// result type, and callers handle it through the `sret` slot first.
    pub fn llvm_type(self, context: &'ctx Context) -> BasicTypeEnum<'ctx> {
        match self {
            Self::Direct { ty, .. } => ty,
            Self::ByVal | Self::Indirect => context
                .ptr_type(AddressSpace::default())
                .as_basic_type_enum(),
        }
    }
}

/// Target-specific classification of by-value C structs.
pub trait AbiHandler {
    /// How `struct_ty` passes as an argument.
    fn argument<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx>;

    /// The slot of each of a signature's `arguments`, given by the LLVM types
    /// of their C types. `returns_in_memory` is set for an `sret` result.
    fn argument_slots<'ctx>(
        &self,
        _context: &'ctx Context,
        _target_data: &TargetData,
        arguments: &[BasicTypeEnum<'ctx>],
        _returns_in_memory: bool,
    ) -> Vec<AbiSlot> {
        vec![AbiSlot::Argument; arguments.len()]
    }

    /// How `struct_ty` returns. Never `ByVal`.
    fn result<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx>;
}

/// An integer of `bytes` bytes (at least one bit, as LLVM requires).
fn int_of_bytes(context: &Context, bytes: u64) -> BasicTypeEnum<'_> {
    let bits = NonZeroU32::new((bytes * 8).max(1) as u32).expect("nonzero width");
    context
        .custom_width_int_type(bits)
        .expect("valid integer width")
        .as_basic_type_enum()
}

/// The registers an eightbyte passes in, under the SysV classification.
#[derive(Copy, Clone, Debug, PartialEq)]
enum AbiClass {
    Integer,
    Sse,
}

/// System V AMD64 ABI:
///
/// 1. A struct of up to 16 bytes splits into eightbytes by the offsets of its
///    fields. An eightbyte is SSE if it holds only floats, and INTEGER
///    otherwise. One that holds only padding, as `#[align]` can add, passes
///    nothing.
/// 2. Larger structs pass `byval` and return through `sret`.
/// 3. A struct whose eightbytes do not all fit in the registers that are left
///    passes `byval` as well. Its registers stay free for later arguments.
pub struct Amd64Abi;

impl Amd64Abi {
    /// Merges the classes of the scalars in `ty`, which is at `offset` in a
    /// struct of up to 16 bytes, into the eightbytes they occupy.
    fn classify(
        target_data: &TargetData,
        ty: BasicTypeEnum,
        offset: u64,
        eightbytes: &mut [Option<AbiClass>; 2],
    ) {
        let class = match ty {
            BasicTypeEnum::StructType(t) => {
                for (index, field) in t.get_field_types_iter().enumerate() {
                    let field_offset = target_data
                        .offset_of_element(&t, index as u32)
                        .expect("field of a sized struct");
                    Self::classify(target_data, field, offset + field_offset, eightbytes);
                }
                return;
            }
            BasicTypeEnum::ArrayType(t) => {
                let element = t.get_element_type();
                let stride = target_data.get_abi_size(&element);
                // Elements without a size hold no scalars.
                for index in 0..if stride == 0 { 0 } else { t.len() } {
                    let element_offset = offset + stride * u64::from(index);
                    Self::classify(target_data, element, element_offset, eightbytes);
                }
                return;
            }
            BasicTypeEnum::FloatType(_) => AbiClass::Sse,
            BasicTypeEnum::IntType(_) | BasicTypeEnum::PointerType(_) => AbiClass::Integer,
            BasicTypeEnum::VectorType(_) | BasicTypeEnum::ScalableVectorType(_) => {
                panic!("vector types are not yet supported in ABI classification");
            }
        };
        let last = offset + target_data.get_abi_size(&ty) - 1;
        for eightbyte in &mut eightbytes[(offset / 8) as usize..=(last / 8) as usize] {
            if *eightbyte != Some(AbiClass::Integer) {
                *eightbyte = Some(class);
            }
        }
    }

    /// How many INTEGER and SSE registers a value of type `ty` passes in, for
    /// a scalar or the type that carries a struct.
    fn registers(target_data: &TargetData, ty: BasicTypeEnum) -> (usize, usize) {
        match ty {
            BasicTypeEnum::StructType(carrier) => carrier
                .get_field_types_iter()
                .map(|part| Self::registers(target_data, part))
                .fold((0, 0), |sum, part| (sum.0 + part.0, sum.1 + part.1)),
            // `f80` always passes in memory.
            BasicTypeEnum::FloatType(float) => {
                (0, usize::from(target_data.get_abi_size(&float) <= 8))
            }
            _ => (target_data.get_abi_size(&ty).div_ceil(8) as usize, 0),
        }
    }
}

impl AbiHandler for Amd64Abi {
    fn argument<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx> {
        let size = target_data.get_abi_size(&struct_ty);
        if size > 16 {
            return StructPass::ByVal;
        }
        let mut classes = [None; 2];
        Self::classify(target_data, struct_ty.into(), 0, &mut classes);
        let carrier = |class, bytes| match class {
            AbiClass::Integer => int_of_bytes(context, bytes),
            AbiClass::Sse if bytes == 4 => context.f32_type().into(),
            AbiClass::Sse => context.f64_type().into(),
        };
        let first = carrier(classes[0].unwrap_or(AbiClass::Integer), size.min(8));
        match classes[1] {
            None => StructPass::direct(first),
            Some(class) => {
                let second = carrier(class, size - 8);
                StructPass::direct(context.struct_type(&[first, second], false))
            }
        }
    }

    fn argument_slots<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        arguments: &[BasicTypeEnum<'ctx>],
        returns_in_memory: bool,
    ) -> Vec<AbiSlot> {
        // rdi, rsi, rdx, rcx, r8 and r9, of which `sret` takes the first, and
        // xmm0 to xmm7.
        let mut integer = 6 - usize::from(returns_in_memory);
        let mut sse = 8;
        let slot = |&argument: &BasicTypeEnum<'ctx>| {
            let carrier = match argument {
                BasicTypeEnum::StructType(ty) => match self.argument(context, target_data, ty) {
                    StructPass::Direct { ty, .. } => ty,
                    StructPass::ByVal | StructPass::Indirect => return AbiSlot::Argument,
                },
                scalar => scalar,
            };
            let needed = Self::registers(target_data, carrier);
            if needed.0 <= integer && needed.1 <= sse {
                integer -= needed.0;
                sse -= needed.1;
                AbiSlot::Argument
            } else if argument.is_struct_type() {
                AbiSlot::StackArgument
            } else {
                AbiSlot::Argument
            }
        };
        arguments.iter().map(slot).collect()
    }

    fn result<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx> {
        match self.argument(context, target_data, struct_ty) {
            StructPass::ByVal => StructPass::Indirect,
            pass => pass,
        }
    }
}

/// Microsoft x64 ABI: structs of exactly 1, 2, 4 or 8 bytes pass and return
/// as one integer register. Everything else passes as a caller copy and
/// returns through `sret`. There is no eightbyte classification and no
/// float-register case for aggregates.
pub struct Win64Abi;

impl Win64Abi {
    fn in_register<'ctx>(
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> Option<StructPass<'ctx>> {
        let size = target_data.get_abi_size(&struct_ty);
        matches!(size, 1 | 2 | 4 | 8).then(|| StructPass::direct(int_of_bytes(context, size)))
    }
}

impl AbiHandler for Win64Abi {
    fn argument<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx> {
        Self::in_register(context, target_data, struct_ty).unwrap_or(StructPass::ByVal)
    }

    fn result<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx> {
        Self::in_register(context, target_data, struct_ty).unwrap_or(StructPass::Indirect)
    }
}

/// AAPCS64 (aarch64 Linux):
///
/// 1. A homogeneous floating-point aggregate (HFA: one to four members of one
///    float type, through nested structs and arrays) passes as `[N x T]` in
///    consecutive FP registers and returns as itself in `s0`-`s3`/`d0`-`d3`.
/// 2. Other structs of up to 16 bytes pass as `i64`, `[2 x i64]`, or `i128`
///    when a member is 16-byte aligned, and return as an exact-width integer
///    when they fit 8 bytes.
/// 3. Larger structs pass as a pointer to a caller copy (not `byval`) and
///    return through `sret`, which AArch64 places in `x8`.
pub struct Arm64Abi;

impl Arm64Abi {
    /// The member float type and count of an HFA, or `None` when `struct_ty`
    /// is not one.
    fn homogeneous_float<'ctx>(
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> Option<(FloatType<'ctx>, u32)> {
        fn visit<'ctx>(
            ty: BasicTypeEnum<'ctx>,
            base: &mut Option<FloatType<'ctx>>,
            count: &mut u32,
        ) -> bool {
            match ty {
                BasicTypeEnum::FloatType(float) => {
                    // Saturating: a huge array can already have pushed the
                    // count past the four-member limit.
                    *count = count.saturating_add(1);
                    *base.get_or_insert(float) == float
                }
                BasicTypeEnum::StructType(inner) => {
                    inner.get_field_types_iter().all(|f| visit(f, base, count))
                }
                BasicTypeEnum::ArrayType(array) => {
                    // Walk the element once; a huge array must not cost a walk
                    // per element before the four-member limit rejects it.
                    let mut members = 0;
                    if !array.is_empty() && !visit(array.get_element_type(), base, &mut members) {
                        return false;
                    }
                    *count = count.saturating_add(members.saturating_mul(array.len()));
                    true
                }
                _ => false,
            }
        }
        let (mut base, mut count) = (None, 0);
        if !visit(struct_ty.as_basic_type_enum(), &mut base, &mut count) {
            return None;
        }
        let base = base?;
        // Explicit padding between members would disqualify the aggregate.
        let packed = target_data.get_abi_size(&struct_ty)
            == target_data.get_abi_size(&base) * u64::from(count);
        ((1..=4).contains(&count) && packed).then_some((base, count))
    }

    /// The alignment of the most-aligned member, or 1 in a packed struct.
    /// AAPCS64 picks the argument registers by it, whatever alignment the
    /// struct itself declares.
    fn natural_alignment(target_data: &TargetData, struct_ty: StructType) -> u32 {
        if struct_ty.is_packed() {
            return 1;
        }
        let mut fields = struct_ty.get_field_types();
        // `#[align]` ends the LLVM struct with an array of no vectors. Silver
        // has no vector types, so no declared field looks like it.
        if matches!(fields.last(), Some(BasicTypeEnum::ArrayType(array))
            if array.is_empty() && array.get_element_type().is_vector_type())
        {
            fields.pop();
        }
        let alignments = fields.iter().map(|field| target_data.get_abi_alignment(field));
        alignments.max().unwrap_or(1)
    }
}

impl AbiHandler for Arm64Abi {
    fn argument<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx> {
        let size = target_data.get_abi_size(&struct_ty);
        if size == 0 {
            // An empty struct occupies no register or stack slot.
            return StructPass::direct(struct_ty);
        }
        if let Some((base, count)) = Self::homogeneous_float(target_data, struct_ty) {
            return StructPass::Direct {
                ty: base.array_type(count).as_basic_type_enum(),
                stack_align: Some(8),
            };
        }
        if size > 16 {
            return StructPass::Indirect;
        }
        let unit: u64 = if Self::natural_alignment(target_data, struct_ty) >= 16 {
            16
        } else {
            8
        };
        let units = size.div_ceil(unit);
        let unit_ty = int_of_bytes(context, unit);
        if units == 1 {
            StructPass::direct(unit_ty)
        } else {
            StructPass::direct(unit_ty.array_type(units as u32))
        }
    }

    fn result<'ctx>(
        &self,
        context: &'ctx Context,
        target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx> {
        let size = target_data.get_abi_size(&struct_ty);
        if size == 0 || Self::homogeneous_float(target_data, struct_ty).is_some() {
            return StructPass::direct(struct_ty);
        }
        if size > 16 {
            return StructPass::Indirect;
        }
        if size <= 8 {
            return StructPass::direct(int_of_bytes(context, size));
        }
        if target_data.get_abi_alignment(&struct_ty) >= 16 {
            StructPass::direct(context.i128_type())
        } else {
            StructPass::direct(context.i64_type().array_type(2))
        }
    }
}

/// WebAssembly Basic C ABI: a struct with exactly one member, recursively
/// through single-member structs and one-element arrays, passes and returns
/// as that member's type. Every other struct passes as a caller copy and
/// returns through `sret`.
pub struct WasmAbi;

impl WasmAbi {
    /// The scalar a single-member chain bottoms out in, or `None` when the
    /// chain reaches an aggregate with more than one member.
    fn single_scalar(struct_ty: StructType) -> Option<BasicTypeEnum> {
        let mut current = struct_ty.as_basic_type_enum();
        loop {
            match current {
                BasicTypeEnum::ArrayType(array) if array.len() == 1 => {
                    current = array.get_element_type()
                }
                BasicTypeEnum::StructType(inner) if inner.count_fields() == 1 => {
                    current = inner.get_field_types()[0];
                }
                BasicTypeEnum::ArrayType(_) | BasicTypeEnum::StructType(_) => return None,
                scalar => return Some(scalar),
            }
        }
    }
}

impl AbiHandler for WasmAbi {
    fn argument<'ctx>(
        &self,
        _context: &'ctx Context,
        _target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx> {
        Self::single_scalar(struct_ty).map_or(StructPass::ByVal, StructPass::direct)
    }

    fn result<'ctx>(
        &self,
        _context: &'ctx Context,
        _target_data: &TargetData,
        struct_ty: StructType<'ctx>,
    ) -> StructPass<'ctx> {
        Self::single_scalar(struct_ty).map_or(StructPass::Indirect, StructPass::direct)
    }
}

/// The struct ABI handler for `target_triple`, or `None` when struct passing
/// is not implemented for its architecture. Scalar-only C calls still work
/// there; a by-value struct at a C boundary is a compile error rather than a
/// guess.
pub fn get_abi_handler(target_triple: &str) -> Option<Box<dyn AbiHandler>> {
    let triple = target_triple.to_ascii_lowercase();
    let arch = triple.split('-').next().unwrap_or_default();
    if target_is_wasm(Some(&triple)) {
        Some(Box::new(WasmAbi))
    } else if target_is_x86_64(Some(&triple)) {
        if target_is_windows(Some(&triple)) {
            Some(Box::new(Win64Abi))
        } else {
            Some(Box::new(Amd64Abi))
        }
    } else if matches!(arch, "aarch64" | "arm64")
        && !target_is_windows(Some(&triple))
        && !target_is_darwin(&triple)
    {
        // Darwin and Windows arm64 deviate from AAPCS64 (Darwin variadics and
        // stack packing, Windows HFA variadics); neither is a Silver target.
        Some(Box::new(Arm64Abi))
    } else {
        None
    }
}

/// Whether `triple` names an Apple OS, by vendor or by OS component, as LLVM
/// treats `aarch64-unknown-darwin` like `arm64-apple-darwin`.
fn target_is_darwin(triple: &str) -> bool {
    triple.split('-').skip(1).any(|part| {
        part == "apple"
            || [
                "darwin", "macos", "ios", "tvos", "watchos", "xros", "visionos",
            ]
            .iter()
            .any(|os| part.starts_with(os))
    })
}

/// Returns true when the target triple denotes a WebAssembly target.
///
/// Shared by codegen/link/driver passes that must branch on the architecture
/// component of the triple rather than the host OS.
pub fn target_is_wasm(target_triple: Option<&str>) -> bool {
    target_triple.is_some_and(|triple| triple.to_ascii_lowercase().contains("wasm"))
}

/// Returns true when the target triple denotes a Windows target.
///
/// Shared by codegen/link/driver passes that must branch on the OS component
/// of the triple rather than the host OS.
pub fn target_is_windows(target_triple: Option<&str>) -> bool {
    match target_triple {
        Some(triple) => {
            let t = triple.to_ascii_lowercase();
            t.contains("windows") || t.contains("win32") || t.contains("mingw")
        }
        None => cfg!(target_os = "windows"),
    }
}

/// Returns true when the target triple denotes an x86-64 target.
pub fn target_is_x86_64(target_triple: Option<&str>) -> bool {
    match target_triple {
        Some(triple) if !triple.is_empty() => {
            let t = triple.to_ascii_lowercase();
            let arch = t.split('-').next().unwrap_or_default();
            matches!(arch, "x86_64" | "amd64")
        }
        _ => cfg!(target_arch = "x86_64"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn target_is_x86_64_matches_arch_prefix() {
        assert!(target_is_x86_64(Some("x86_64-unknown-linux-gnu")));
        assert!(target_is_x86_64(Some("x86_64-pc-windows-msvc")));
        assert!(target_is_x86_64(Some("AMD64-unknown-freebsd")));
        assert!(!target_is_x86_64(Some("aarch64-unknown-linux-gnu")));
        assert!(!target_is_x86_64(Some("wasm32-unknown-wasi")));
        assert!(!target_is_x86_64(Some("nvptx64-nvidia-cuda")));
    }

    /// How clang passes C structs, `#[align]` ones included. Each last field
    /// `[0 x T]` is what `#[align]` adds to the LLVM type.
    #[test]
    fn small_structs_pass_in_the_registers_of_their_fields() {
        let context = Context::create();
        let (byte, int, long) = (context.i8_type(), context.i32_type(), context.i64_type());
        let (float, double) = (context.f32_type(), context.f64_type());
        let i128_type = context.i128_type();
        let to_16 = byte.vec_type(16).array_type(0);
        let to_32 = byte.vec_type(32).array_type(0);
        let amd64 = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128";
        let arm64 = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i8:8:32-i16:16:32-i64:64-i128:128-n32:64-S128-Fn32";
        let cases: [(&[BasicTypeEnum], &str, &str); 13] = [
            (&[int.into()], "i32", "i64"),
            (&[double.into()], "double", "[1 x double]"),
            (&[float.into(), float.into()], "double", "[2 x float]"),
            (&[byte.into(), int.into(), byte.into()], "{ i64, i32 }", "[2 x i64]"),
            (&[float.into(), int.into(), float.into()], "{ i64, float }", "[2 x i64]"),
            (&[double.into(), long.into()], "{ double, i64 }", "[2 x i64]"),
            (&[i128_type.into()], "{ i64, i64 }", "i128"),
            // `i128 tail[0]` is a member, and aligns the struct as one.
            (&[long.into(), i128_type.array_type(0).into()], "i64", "i128"),
            // The second eightbyte is padding.
            (&[byte.into(), int.into(), to_16.into()], "i64", "[2 x i64]"),
            (&[double.into(), to_16.into()], "double", "[2 x i64]"),
            (&[int.into(), long.into(), to_16.into()], "{ i64, i64 }", "[2 x i64]"),
            // Padded to 32 bytes.
            (&[byte.into(), to_32.into()], "byval", "indirect"),
            (&[long.into(), long.into(), byte.into(), to_16.into()], "byval", "indirect"),
        ];
        let shown = |pass: StructPass| match pass {
            StructPass::Direct { ty, .. } => ty.print_to_string().to_string(),
            StructPass::ByVal => "byval".to_string(),
            StructPass::Indirect => "indirect".to_string(),
        };
        for (fields, on_amd64, on_arm64) in cases {
            let ty = context.struct_type(fields, false);
            let pass = Amd64Abi.argument(&context, &TargetData::create(amd64), ty);
            assert_eq!(shown(pass), on_amd64, "x86_64 {}", ty.print_to_string());
            let pass = Arm64Abi.argument(&context, &TargetData::create(arm64), ty);
            assert_eq!(shown(pass), on_arm64, "aarch64 {}", ty.print_to_string());
        }
        // A packed struct has an alignment of 1, whatever it holds.
        let packed = context.struct_type(&[i128_type.into()], true);
        let pass = Arm64Abi.argument(&context, &TargetData::create(arm64), packed);
        assert_eq!(shown(pass), "[2 x i64]");
    }

    /// A struct that does not fit in the registers left keeps its size on the
    /// stack: its carrier can be smaller than the struct.
    #[test]
    fn a_struct_without_registers_passes_on_the_stack() {
        use AbiSlot::{Argument, StackArgument};
        let context = Context::create();
        let target_data = TargetData::create(
            "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128",
        );
        let long: BasicTypeEnum = context.i64_type().into();
        let double: BasicTypeEnum = context.f64_type().into();
        let to_16 = context.i8_type().vec_type(16).array_type(0).into();
        let raised_double: BasicTypeEnum = context.struct_type(&[double, to_16], false).into();
        let raised_long: BasicTypeEnum = context.struct_type(&[long, to_16], false).into();
        let two_longs: BasicTypeEnum = context.struct_type(&[long, long], false).into();
        let mixed: BasicTypeEnum = context.struct_type(&[long, double], false).into();
        let large: BasicTypeEnum = context.struct_type(&[long, long, long], false).into();
        let i128: BasicTypeEnum = context.i128_type().into();
        let f80: BasicTypeEnum = context.x86_f80_type().into();
        let slots = |arguments: &[BasicTypeEnum], returns_in_memory| {
            Amd64Abi.argument_slots(&context, &target_data, arguments, returns_in_memory)
        };
        let after = |count: usize, scalar, rest: &[BasicTypeEnum], returns_in_memory| {
            let arguments = [vec![scalar; count], rest.to_vec()].concat();
            slots(&arguments, returns_in_memory).split_off(count)
        };
        assert_eq!(after(7, double, &[raised_double], false), [Argument]);
        assert_eq!(after(8, double, &[raised_double, raised_long], false), [StackArgument, Argument]);
        assert_eq!(after(5, long, &[raised_long, raised_long], false), [Argument, StackArgument]);
        // The hidden result pointer takes a register.
        assert_eq!(after(5, long, &[raised_long], true), [StackArgument]);
        // A struct is never split, and the register it skips stays free.
        assert_eq!(after(5, long, &[two_longs, raised_long], false), [StackArgument, Argument]);
        assert_eq!(after(6, long, &[mixed, raised_double], false), [StackArgument, Argument]);
        assert_eq!(after(4, long, &[i128, raised_long], false), [Argument, StackArgument]);
        // These take no registers.
        assert_eq!(after(5, long, &[large, f80, raised_long], false), [Argument; 3]);
    }
}
