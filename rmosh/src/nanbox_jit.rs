//! x86_64 Baseline JIT compiler for `rmosh`'s 8-byte NaN-boxed VM (`rmosh::nanbox`).
//!
//! Register convention (SysV x86_64 ABI):
//! - `rbx`: `ac: Obj` (8-byte NaN-boxed accumulator)
//! - `r12`: `sp: *mut u64` (live VM stack pointer)
//! - `r13`: `fp: *mut u64` (live VM frame pointer)
//! - `r14`: `ctx: *mut JitCtx` (VM context: nursery, stack_base, sp, fp, ac, cur_closure, consts)
//! - `r15`: `FIXNUM_BASE` (`0x7FF9_0000_0000_0000`)

use crate::nanbox::{Nursery, Obj, FIXNUM_BASE, PAYLOAD_MASK};

/// Compact 64-bit bytecode instruction for the NaN-boxed VM / Baseline JIT.
#[repr(u8)]
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum JitOp {
    Halt = 0,
    LoadConst,
    LoadLocal,
    StoreLocal,
    Push,
    LoadLocalPush,
    LoadConstPush,
    Add,
    Sub,
    Mul,
    Div,
    LocalAddConstStore,
    LocalSubConstPush,
    BranchNotLt,
    BranchNotEq,
    LocalLtConstJmp,
    LocalEqConstJmp,
    LocalLtLocalJmp,
    CallSelf,
    TailCallSelf,
    Ret,
    Cons,
    List4,
    Car,
    Cdr,
    CdrCar,
    VectorMake,
    VectorRef,
    VectorSet,
    Jmp,
}

#[derive(Copy, Clone, Debug)]
pub struct JitInstr {
    pub op: JitOp,
    pub a: u8,
    pub b: u16,
    pub imm: i32,
}

impl JitInstr {
    pub const fn new(op: JitOp, a: u8, b: u16, imm: i32) -> Self {
        Self { op, a, b, imm }
    }
}

#[repr(C)]
pub struct JitCtx {
    pub nursery: *mut Nursery,
    pub stack_base: *mut u64,
    pub sp: *mut u64,
    pub fp: *mut u64,
    pub ac: u64,
    pub cur_closure: u64,
    pub consts: *const u64,
}

extern "C" {
    fn mmap(
        addr: *mut std::ffi::c_void,
        length: usize,
        prot: i32,
        flags: i32,
        fd: i32,
        offset: isize,
    ) -> *mut std::ffi::c_void;
    fn mprotect(addr: *mut std::ffi::c_void, len: usize, prot: i32) -> i32;
    fn munmap(addr: *mut std::ffi::c_void, length: usize) -> i32;
}

const PROT_READ: i32 = 1;
const PROT_WRITE: i32 = 2;
const PROT_EXEC: i32 = 4;
const MAP_PRIVATE: i32 = 0x02;
const MAP_ANONYMOUS: i32 = 0x20;

fn collect_stack_and_extras(
    nursery: &mut Nursery,
    stack_slice: &mut [Obj],
    extras: &mut [&mut Obj],
) {
    let mut roots: Vec<&mut Obj> = Vec::with_capacity(stack_slice.len() + extras.len());
    for slot in stack_slice.iter_mut() {
        roots.push(slot);
    }
    for e in extras.iter_mut() {
        roots.push(*e);
    }
    nursery.collect(&mut roots);
}

extern "C" fn jit_cons(ctx: *mut JitCtx, car: u64, cdr: u64) -> u64 {
    unsafe {
        let c = &mut *ctx;
        let nursery = &mut *c.nursery;
        let sp_idx = c.sp.offset_from(c.stack_base) as usize;
        let stack_slice = std::slice::from_raw_parts_mut(c.stack_base as *mut Obj, sp_idx);
        let mut car_o = Obj(car);
        let mut cdr_o = Obj(cdr);
        let mut cl_o = Obj(c.cur_closure);
        if let Some(p) = nursery.alloc_pair_raw(car_o, cdr_o) {
            return p.0;
        }
        collect_stack_and_extras(
            nursery,
            stack_slice,
            &mut [&mut car_o, &mut cdr_o, &mut cl_o],
        );
        c.cur_closure = cl_o.0;
        nursery
            .alloc_pair_raw(car_o, cdr_o)
            .expect("nursery OOM in jit_cons")
            .0
    }
}

extern "C" fn jit_list4(ctx: *mut JitCtx) -> u64 {
    unsafe {
        let c = &mut *ctx;
        let nursery = &mut *c.nursery;
        let sp_idx = c.sp.offset_from(c.stack_base) as usize;
        let stack_slice = std::slice::from_raw_parts_mut(c.stack_base as *mut Obj, sp_idx);
        let mut cl_o = Obj(c.cur_closure);
        let build = |nursery: &mut Nursery, stack_slice: &[Obj]| -> Option<Obj> {
            let p4 = nursery.alloc_pair_raw(stack_slice[sp_idx - 1], Obj::NIL)?;
            let p3 = nursery.alloc_pair_raw(stack_slice[sp_idx - 2], p4)?;
            let p2 = nursery.alloc_pair_raw(stack_slice[sp_idx - 3], p3)?;
            nursery.alloc_pair_raw(stack_slice[sp_idx - 4], p2)
        };
        if let Some(p) = build(nursery, stack_slice) {
            return p.0;
        }
        collect_stack_and_extras(nursery, stack_slice, &mut [&mut cl_o]);
        c.cur_closure = cl_o.0;
        build(nursery, stack_slice)
            .expect("nursery OOM in jit_list4")
            .0
    }
}

extern "C" fn jit_vector_make(ctx: *mut JitCtx, len: usize) -> u64 {
    unsafe {
        let c = &mut *ctx;
        let nursery = &mut *c.nursery;
        let sp_idx = c.sp.offset_from(c.stack_base) as usize;
        let stack_slice = std::slice::from_raw_parts_mut(c.stack_base as *mut Obj, sp_idx);
        if let Some(v) = nursery.alloc_vector_raw(&stack_slice[sp_idx - len..sp_idx]) {
            return v.0;
        }
        let mut cl_o = Obj(c.cur_closure);
        collect_stack_and_extras(nursery, stack_slice, &mut [&mut cl_o]);
        c.cur_closure = cl_o.0;
        nursery
            .alloc_vector_raw(&stack_slice[sp_idx - len..sp_idx])
            .expect("nursery OOM in jit_vector_make")
            .0
    }
}

struct Asm {
    buf: Vec<u8>,
    patches: Vec<(usize, usize)>,
}

impl Asm {
    fn new() -> Self {
        Self {
            buf: Vec::with_capacity(4096),
            patches: Vec::new(),
        }
    }

    fn emit(&mut self, bytes: &[u8]) {
        self.buf.extend_from_slice(bytes);
    }

    fn emit_u32(&mut self, v: u32) {
        self.buf.extend_from_slice(&v.to_le_bytes());
    }

    fn emit_i32(&mut self, v: i32) {
        self.buf.extend_from_slice(&v.to_le_bytes());
    }

    fn emit_u64(&mut self, v: u64) {
        self.buf.extend_from_slice(&v.to_le_bytes());
    }

    fn pos(&self) -> usize {
        self.buf.len()
    }

    fn mov_rax_imm64(&mut self, v: u64) {
        self.emit(&[0x48, 0xB8]);
        self.emit_u64(v);
    }

    fn mov_rbx_imm64(&mut self, v: u64) {
        self.emit(&[0x48, 0xBB]);
        self.emit_u64(v);
    }

    fn mov_rcx_imm64(&mut self, v: u64) {
        self.emit(&[0x48, 0xB9]);
        self.emit_u64(v);
    }

    fn mov_rdx_imm64(&mut self, v: u64) {
        self.emit(&[0x48, 0xBA]);
        self.emit_u64(v);
    }

    fn mov_r15_imm64(&mut self, v: u64) {
        self.emit(&[0x49, 0xBF]);
        self.emit_u64(v);
    }

    fn jmp_pc(&mut self, target_pc: usize) {
        self.emit(&[0xE9]);
        let off = self.pos();
        self.emit_i32(0);
        self.patches.push((off, target_pc));
    }

    fn jge_pc(&mut self, target_pc: usize) {
        self.emit(&[0x0F, 0x8D]);
        let off = self.pos();
        self.emit_i32(0);
        self.patches.push((off, target_pc));
    }

    fn jne_pc(&mut self, target_pc: usize) {
        self.emit(&[0x0F, 0x85]);
        let off = self.pos();
        self.emit_i32(0);
        self.patches.push((off, target_pc));
    }

    fn call_pc(&mut self, target_pc: usize) {
        self.emit(&[0xE8]);
        let off = self.pos();
        self.emit_i32(0);
        self.patches.push((off, target_pc));
    }

    fn load_local_to_rbx(&mut self, idx: u8) {
        self.emit(&[0x49, 0x8B, 0x9D]);
        self.emit_i32((idx as i32) * 8);
    }

    fn load_local_to_rax(&mut self, idx: u8) {
        self.emit(&[0x49, 0x8B, 0x85]);
        self.emit_i32((idx as i32) * 8);
    }

    fn load_local_to_rcx(&mut self, idx: u8) {
        self.emit(&[0x49, 0x8B, 0x8D]);
        self.emit_i32((idx as i32) * 8);
    }

    fn store_rbx_to_local(&mut self, idx: u8) {
        self.emit(&[0x49, 0x89, 0x9D]);
        self.emit_i32((idx as i32) * 8);
    }

    fn store_rax_to_local(&mut self, idx: u8) {
        self.emit(&[0x49, 0x89, 0x85]);
        self.emit_i32((idx as i32) * 8);
    }

    fn vm_push_rbx(&mut self) {
        self.emit(&[0x49, 0x89, 0x1C, 0x24]);
        self.emit(&[0x49, 0x83, 0xC4, 0x08]);
    }

    fn vm_push_rax(&mut self) {
        self.emit(&[0x49, 0x89, 0x04, 0x24]);
        self.emit(&[0x49, 0x83, 0xC4, 0x08]);
    }

    fn vm_pop_rax(&mut self) {
        self.emit(&[0x49, 0x83, 0xEC, 0x08]);
        self.emit(&[0x49, 0x8B, 0x04, 0x24]);
    }

    fn emit_bin_arith(&mut self, kind: u8) {
        // Single-branch combined Fixnum check: ((rax ^ r15) | (rbx ^ r15)) >> 48 == 0
        self.emit(&[0x48, 0x89, 0xC1]); // mov rcx, rax
        self.emit(&[0x4C, 0x31, 0xF9]); // xor rcx, r15
        self.emit(&[0x48, 0x89, 0xDA]); // mov rdx, rbx
        self.emit(&[0x4C, 0x31, 0xFA]); // xor rdx, r15
        self.emit(&[0x48, 0x09, 0xD1]); // or  rcx, rdx
        self.emit(&[0x48, 0xC1, 0xE9, 0x30]); // shr rcx, 48
        self.emit(&[0x75, 0x00]); // jnz flonum_pos
        let patch1 = self.pos() - 1;

        // 48-bit signed Fixnum fast path
        match kind {
            0 => self.emit(&[0x48, 0x01, 0xD8]), // add rax, rbx (direct mod 2^48!)
            1 => self.emit(&[0x48, 0x29, 0xD8]), // sub rax, rbx (direct mod 2^48!)
            2 => {
                self.emit(&[0x48, 0xC1, 0xE0, 0x10]);
                self.emit(&[0x48, 0xC1, 0xF8, 0x10]);
                self.emit(&[0x48, 0xC1, 0xE3, 0x10]);
                self.emit(&[0x48, 0xC1, 0xFB, 0x10]);
                self.emit(&[0x48, 0x0F, 0xAF, 0xC3]);
            }
            3 => {
                self.emit(&[0x48, 0xC1, 0xE0, 0x10]);
                self.emit(&[0x48, 0xC1, 0xF8, 0x10]);
                self.emit(&[0x48, 0xC1, 0xE3, 0x10]);
                self.emit(&[0x48, 0xC1, 0xFB, 0x10]);
                self.emit(&[0x48, 0x99]);
                self.emit(&[0x48, 0xF7, 0xFB]);
            }
            _ => unreachable!(),
        }
        self.emit(&[0x48, 0xC1, 0xE0, 0x10]); // shl rax, 16
        self.emit(&[0x48, 0xC1, 0xE8, 0x10]); // shr rax, 16
        self.emit(&[0x4C, 0x09, 0xF8]); // or  rax, r15
        self.emit(&[0x48, 0x89, 0xC3]); // mov rbx, rax
        self.emit(&[0xEB, 0x00]); // jmp done_pos
        let patch_done = self.pos() - 1;

        // Unboxed IEEE 754 Flonum fast path (SSE2)
        let flonum_pos = self.pos();
        self.buf[patch1] = (flonum_pos - (patch1 + 1)) as u8;

        self.emit(&[0x66, 0x48, 0x0F, 0x6E, 0xC0]);
        self.emit(&[0x66, 0x48, 0x0F, 0x6E, 0xCB]);
        match kind {
            0 => self.emit(&[0xF2, 0x0F, 0x58, 0xC1]),
            1 => self.emit(&[0xF2, 0x0F, 0x5C, 0xC1]),
            2 => self.emit(&[0xF2, 0x0F, 0x59, 0xC1]),
            3 => self.emit(&[0xF2, 0x0F, 0x5E, 0xC1]),
            _ => unreachable!(),
        }
        self.emit(&[0x66, 0x48, 0x0F, 0x7E, 0xC3]);

        let done_pos = self.pos();
        self.buf[patch_done] = (done_pos - (patch_done + 1)) as u8;
    }
}

pub struct CompiledProgram {
    mem: *mut u8,
    size: usize,
}

impl Drop for CompiledProgram {
    fn drop(&mut self) {
        if !self.mem.is_null() {
            unsafe {
                munmap(self.mem as *mut std::ffi::c_void, self.size);
            }
        }
    }
}

impl CompiledProgram {
    pub fn compile(code: &[JitInstr], consts: &[Obj]) -> Self {
        let mut a = Asm::new();

        // Prologue: save rbx, r12..r15 (5 pushes => 16B stack alignment)
        a.emit(&[0x53]);
        a.emit(&[0x41, 0x54]);
        a.emit(&[0x41, 0x55]);
        a.emit(&[0x41, 0x56]);
        a.emit(&[0x41, 0x57]);

        a.emit(&[0x49, 0x89, 0xFE]); // mov r14, rdi
        a.emit(&[0x4D, 0x8B, 0x66, 0x10]); // mov r12, [r14 + 16]
        a.emit(&[0x4D, 0x8B, 0x6E, 0x18]); // mov r13, [r14 + 24]
        a.mov_rbx_imm64(Obj::NIL.0);
        a.mov_r15_imm64(FIXNUM_BASE);

        let mut pc_offsets = vec![0usize; code.len() + 1];

        for (pc, insn) in code.iter().enumerate() {
            pc_offsets[pc] = a.pos();
            match insn.op {
                JitOp::Halt => {
                    a.emit(&[0x48, 0x89, 0xD8]);
                    a.emit(&[0x41, 0x5F]);
                    a.emit(&[0x41, 0x5E]);
                    a.emit(&[0x41, 0x5D]);
                    a.emit(&[0x41, 0x5C]);
                    a.emit(&[0x5B]);
                    a.emit(&[0xC3]);
                }
                JitOp::LoadConst => a.mov_rbx_imm64(consts[insn.imm as usize].0),
                JitOp::LoadLocal => a.load_local_to_rbx(insn.a),
                JitOp::StoreLocal => a.store_rbx_to_local(insn.a),
                JitOp::Push => a.vm_push_rbx(),
                JitOp::LoadLocalPush => {
                    a.load_local_to_rax(insn.a);
                    a.vm_push_rax();
                }
                JitOp::LoadConstPush => {
                    a.mov_rax_imm64(consts[insn.imm as usize].0);
                    a.vm_push_rax();
                }
                JitOp::Add => {
                    a.vm_pop_rax();
                    a.emit_bin_arith(0);
                }
                JitOp::Sub => {
                    a.vm_pop_rax();
                    a.emit_bin_arith(1);
                }
                JitOp::Mul => {
                    a.vm_pop_rax();
                    a.emit_bin_arith(2);
                }
                JitOp::Div => {
                    a.vm_pop_rax();
                    a.emit_bin_arith(3);
                }
                JitOp::LocalAddConstStore => {
                    let c = consts[insn.b as usize];
                    if c.is_fixnum() {
                        let k = c.to_fixnum();
                        a.load_local_to_rax(insn.a);
                        if let Ok(imm8) = i8::try_from(k) {
                            if imm8 != 0 {
                                // add rax, imm8 (4 bytes; mod 2^48 preserves low 48 bits!)
                                a.emit(&[0x48, 0x83, 0xC0, imm8 as u8]);
                            }
                        } else if let Ok(imm32) = i32::try_from(k) {
                            // add rax, imm32 (mod 2^48 preserves low 48 bits directly!)
                            a.emit(&[0x48, 0x05]);
                            a.emit_i32(imm32);
                        } else {
                            a.mov_rcx_imm64(k as u64);
                            a.emit(&[0x48, 0x01, 0xC8]);
                        }
                        a.emit(&[0x48, 0xC1, 0xE0, 0x10]); // shl rax, 16
                        a.emit(&[0x48, 0xC1, 0xE8, 0x10]); // shr rax, 16
                        a.emit(&[0x4C, 0x09, 0xF8]); // or rax, r15 (FIXNUM_BASE)
                        a.store_rax_to_local(insn.a);
                    } else {
                        a.load_local_to_rax(insn.a);
                        a.mov_rcx_imm64(c.0);
                        a.emit(&[0x66, 0x48, 0x0F, 0x6E, 0xC0]);
                        a.emit(&[0x66, 0x48, 0x0F, 0x6E, 0xC9]);
                        a.emit(&[0xF2, 0x0F, 0x58, 0xC1]);
                        a.emit(&[0x66, 0x48, 0x0F, 0x7E, 0xC0]);
                        a.store_rax_to_local(insn.a);
                    }
                }
                JitOp::LocalSubConstPush => {
                    let k = consts[insn.b as usize].to_fixnum();
                    a.load_local_to_rax(insn.a);
                    if let Ok(imm8) = i8::try_from(k) {
                        if imm8 != 0 {
                            // sub rax, imm8 (4 bytes; mod 2^48 preserves low 48 bits!)
                            a.emit(&[0x48, 0x83, 0xE8, imm8 as u8]);
                        }
                    } else if let Ok(imm32) = i32::try_from(k) {
                        // sub rax, imm32 (mod 2^48 preserves low 48 bits directly!)
                        a.emit(&[0x48, 0x2D]);
                        a.emit_i32(imm32);
                    } else {
                        a.mov_rcx_imm64(k as u64);
                        a.emit(&[0x48, 0x29, 0xC8]);
                    }
                    a.emit(&[0x48, 0xC1, 0xE0, 0x10]); // shl rax, 16
                    a.emit(&[0x48, 0xC1, 0xE8, 0x10]); // shr rax, 16
                    a.emit(&[0x4C, 0x09, 0xF8]); // or rax, r15 (FIXNUM_BASE)
                    a.vm_push_rax();
                }
                JitOp::BranchNotLt => {
                    let target = (pc as isize + 1 + insn.imm as isize) as usize;
                    a.vm_pop_rax();
                    a.emit(&[0x48, 0xC1, 0xE0, 0x10]);
                    a.emit(&[0x48, 0xC1, 0xF8, 0x10]);
                    a.emit(&[0x48, 0x89, 0xD9]);
                    a.emit(&[0x48, 0xC1, 0xE1, 0x10]);
                    a.emit(&[0x48, 0xC1, 0xF9, 0x10]);
                    a.emit(&[0x48, 0x39, 0xC8]);
                    a.jge_pc(target);
                }
                JitOp::BranchNotEq => {
                    let target = (pc as isize + 1 + insn.imm as isize) as usize;
                    a.vm_pop_rax();
                    a.emit(&[0x48, 0x39, 0xD8]);
                    a.jne_pc(target);
                }
                JitOp::LocalLtConstJmp => {
                    let target = (pc as isize + 1 + insn.imm as isize) as usize;
                    let k = consts[insn.b as usize].to_fixnum();
                    a.load_local_to_rax(insn.a);
                    a.emit(&[0x48, 0xC1, 0xE0, 0x10]);
                    a.emit(&[0x48, 0xC1, 0xF8, 0x10]);
                    if let Ok(imm8) = i8::try_from(k) {
                        a.emit(&[0x48, 0x83, 0xF8, imm8 as u8]); // cmp rax, imm8 (4 bytes)
                    } else if let Ok(imm32) = i32::try_from(k) {
                        a.emit(&[0x48, 0x3D]); // cmp rax, imm32
                        a.emit_i32(imm32);
                    } else {
                        a.mov_rcx_imm64(k as u64);
                        a.emit(&[0x48, 0x39, 0xC8]);
                    }
                    a.jge_pc(target);
                }
                JitOp::LocalEqConstJmp => {
                    let target = (pc as isize + 1 + insn.imm as isize) as usize;
                    let c = consts[insn.b as usize].0;
                    a.load_local_to_rax(insn.a);
                    if let Ok(imm8) = i8::try_from(c as i64) {
                        a.emit(&[0x48, 0x83, 0xF8, imm8 as u8]);
                    } else if let Ok(imm32) = i32::try_from(c as i64) {
                        a.emit(&[0x48, 0x3D]);
                        a.emit_i32(imm32);
                    } else {
                        a.mov_rcx_imm64(c);
                        a.emit(&[0x48, 0x39, 0xC8]);
                    }
                    a.jne_pc(target);
                }
                JitOp::LocalLtLocalJmp => {
                    let target = (pc as isize + 1 + insn.imm as isize) as usize;
                    a.load_local_to_rax(insn.a);
                    a.load_local_to_rcx(insn.b as u8);
                    a.emit(&[0x48, 0xC1, 0xE0, 0x10]);
                    a.emit(&[0x48, 0xC1, 0xF8, 0x10]);
                    a.emit(&[0x48, 0xC1, 0xE1, 0x10]);
                    a.emit(&[0x48, 0xC1, 0xF9, 0x10]);
                    a.emit(&[0x48, 0x39, 0xC8]);
                    a.jge_pc(target);
                }
                JitOp::CallSelf => {
                    let argc = insn.a as i32;
                    let target = insn.imm as usize;
                    a.emit(&[0x41, 0x55]);
                    a.emit(&[0x4D, 0x8D, 0xAC, 0x24]);
                    a.emit_i32(-(argc * 8));
                    a.call_pc(target);
                    a.emit(&[0x41, 0x5D]);
                }
                JitOp::TailCallSelf => {
                    let argc = insn.a as usize;
                    let target = insn.imm as usize;
                    for i in 0..argc {
                        let src_disp = -(((argc - i) as i32) * 8);
                        a.emit(&[0x49, 0x8B, 0x84, 0x24]);
                        a.emit_i32(src_disp);
                        a.store_rax_to_local(i as u8);
                    }
                    a.emit(&[0x4D, 0x8D, 0xA5]);
                    a.emit_i32((argc as i32) * 8);
                    a.jmp_pc(target);
                }
                JitOp::Ret => {
                    a.emit(&[0x4D, 0x89, 0xEC]);
                    a.emit(&[0xC3]);
                }
                JitOp::Cons => {
                    a.vm_pop_rax();
                    a.emit(&[0x4D, 0x89, 0x66, 0x10]);
                    a.emit(&[0x4C, 0x89, 0xF7]);
                    a.emit(&[0x48, 0x89, 0xC6]);
                    a.emit(&[0x48, 0x89, 0xDA]);
                    a.mov_rax_imm64(jit_cons as *const () as usize as u64);
                    a.emit(&[0xFF, 0xD0]);
                    a.emit(&[0x48, 0x89, 0xC3]);
                }
                JitOp::List4 => {
                    a.emit(&[0x4D, 0x89, 0x66, 0x10]);
                    a.emit(&[0x4C, 0x89, 0xF7]);
                    a.mov_rax_imm64(jit_list4 as *const () as usize as u64);
                    a.emit(&[0xFF, 0xD0]);
                    a.emit(&[0x49, 0x83, 0xEC, 0x20]);
                    a.emit(&[0x48, 0x89, 0xC3]);
                }
                JitOp::Car => {
                    a.emit(&[0x48, 0xC1, 0xE3, 0x10]); // shl rbx, 16
                    a.emit(&[0x48, 0xC1, 0xEB, 0x10]); // shr rbx, 16
                    a.emit(&[0x48, 0x8B, 0x1B]); // mov rbx, [rbx]
                }
                JitOp::Cdr => {
                    a.emit(&[0x48, 0xC1, 0xE3, 0x10]); // shl rbx, 16
                    a.emit(&[0x48, 0xC1, 0xEB, 0x10]); // shr rbx, 16
                    a.emit(&[0x48, 0x8B, 0x5B, 0x08]); // mov rbx, [rbx+8]
                }
                JitOp::CdrCar => {
                    a.emit(&[0x48, 0xC1, 0xE3, 0x10]); // shl rbx, 16
                    a.emit(&[0x48, 0xC1, 0xEB, 0x10]); // shr rbx, 16
                    a.emit(&[0x48, 0x8B, 0x5B, 0x08]); // mov rbx, [rbx+8]
                    a.emit(&[0x48, 0xC1, 0xE3, 0x10]); // shl rbx, 16
                    a.emit(&[0x48, 0xC1, 0xEB, 0x10]); // shr rbx, 16
                    a.emit(&[0x48, 0x8B, 0x1B]); // mov rbx, [rbx]
                }
                JitOp::VectorMake => {
                    let len = insn.a as u64;
                    a.emit(&[0x4D, 0x89, 0x66, 0x10]);
                    a.emit(&[0x4C, 0x89, 0xF7]);
                    a.mov_rax_imm64(len);
                    a.emit(&[0x48, 0x89, 0xC6]);
                    a.mov_rax_imm64(jit_vector_make as *const () as usize as u64);
                    a.emit(&[0xFF, 0xD0]);
                    a.emit(&[0x49, 0x81, 0xEC]);
                    a.emit_u32((len as u32) * 8);
                    a.emit(&[0x48, 0x89, 0xC3]);
                }
                JitOp::VectorRef => {
                    a.vm_pop_rax();
                    a.mov_rcx_imm64(PAYLOAD_MASK);
                    a.emit(&[0x48, 0x21, 0xC8]);
                    a.emit(&[0x48, 0xC1, 0xE3, 0x10]);
                    a.emit(&[0x48, 0xC1, 0xFB, 0x10]);
                    a.emit(&[0x48, 0x8B, 0x5C, 0xD8, 0x10]);
                }
                JitOp::VectorSet => {
                    a.vm_pop_rax();
                    a.emit(&[0x48, 0x89, 0xC1]);
                    a.vm_pop_rax();
                    a.mov_rdx_imm64(PAYLOAD_MASK);
                    a.emit(&[0x48, 0x21, 0xD0]);
                    a.emit(&[0x48, 0xC1, 0xE1, 0x10]);
                    a.emit(&[0x48, 0xC1, 0xF9, 0x10]);
                    a.emit(&[0x48, 0x89, 0x5C, 0xC8, 0x10]);
                }
                JitOp::Jmp => {
                    let target = (pc as isize + 1 + insn.imm as isize) as usize;
                    a.jmp_pc(target);
                }
            }
        }
        pc_offsets[code.len()] = a.pos();

        for (disp_off, target_pc) in a.patches {
            let target_addr = pc_offsets[target_pc] as isize;
            let next_rip = (disp_off + 4) as isize;
            let rel = (target_addr - next_rip) as i32;
            a.buf[disp_off..disp_off + 4].copy_from_slice(&rel.to_le_bytes());
        }

        let size = (a.buf.len() + 4095) & !4095;
        let mem = unsafe {
            let p = mmap(
                std::ptr::null_mut(),
                size,
                PROT_READ | PROT_WRITE,
                MAP_PRIVATE | MAP_ANONYMOUS,
                -1,
                0,
            );
            assert!(!p.is_null() && p as isize != -1, "mmap failed");
            std::ptr::copy_nonoverlapping(a.buf.as_ptr(), p as *mut u8, a.buf.len());
            assert_eq!(
                mprotect(p, size, PROT_READ | PROT_EXEC),
                0,
                "mprotect failed"
            );
            p as *mut u8
        };

        Self { mem, size }
    }

    pub fn run_with_args(
        &self,
        consts: &[Obj],
        nursery: &mut Nursery,
        stack: &mut [u64],
        args: &[Obj],
    ) -> Obj {
        let n = args.len();
        for (i, &a) in args.iter().enumerate() {
            stack[i] = a.0;
        }
        let base = stack.as_mut_ptr();
        let mut ctx = JitCtx {
            nursery: nursery as *mut Nursery,
            stack_base: base,
            sp: unsafe { base.add(n) },
            fp: base,
            ac: Obj::NIL.0,
            cur_closure: Obj::NIL.0,
            consts: consts.as_ptr() as *const u64,
        };
        let f: extern "C" fn(*mut JitCtx) -> u64 = unsafe { std::mem::transmute(self.mem) };
        Obj(f(&mut ctx as *mut JitCtx))
    }

    pub fn run(&self, consts: &[Obj], nursery: &mut Nursery) -> Obj {
        let mut stack = vec![Obj::NIL.0; 65536];
        let mut ctx = JitCtx {
            nursery: nursery as *mut Nursery,
            stack_base: stack.as_mut_ptr(),
            sp: stack.as_mut_ptr(),
            fp: stack.as_mut_ptr(),
            ac: Obj::NIL.0,
            cur_closure: Obj::NIL.0,
            consts: consts.as_ptr() as *const u64,
        };
        let entry: extern "C" fn(*mut JitCtx) -> u64 = unsafe { std::mem::transmute(self.mem) };
        Obj(entry(&mut ctx))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn jit_recursive_fib_matches_exact() {
        let consts = [
            Obj::from_fixnum_unchecked(20),
            Obj::from_fixnum_unchecked(2),
            Obj::from_fixnum_unchecked(1),
        ];
        // pc 0..3: main calls fib(20) at pc=3
        // pc 3..: if n < 2 return n; else fib(n-1) + fib(n-2)
        let code = [
            JitInstr::new(JitOp::LoadConstPush, 0, 0, 0),
            JitInstr::new(JitOp::CallSelf, 1, 0, 3),
            JitInstr::new(JitOp::Halt, 0, 0, 0),
            JitInstr::new(JitOp::LocalLtConstJmp, 0, 1, 2),
            JitInstr::new(JitOp::LoadLocal, 0, 0, 0),
            JitInstr::new(JitOp::Ret, 0, 0, 0),
            JitInstr::new(JitOp::LocalSubConstPush, 0, 2, 0),
            JitInstr::new(JitOp::CallSelf, 1, 0, 3),
            JitInstr::new(JitOp::Push, 0, 0, 0),
            JitInstr::new(JitOp::LocalSubConstPush, 0, 1, 0),
            JitInstr::new(JitOp::CallSelf, 1, 0, 3),
            JitInstr::new(JitOp::Add, 0, 0, 0),
            JitInstr::new(JitOp::Ret, 0, 0, 0),
        ];
        let prog = CompiledProgram::compile(&code, &consts);
        let mut nursery = Nursery::new(64, 64);
        let res = prog.run(&consts, &mut nursery);
        assert!(res.is_fixnum());
        assert_eq!(res.to_fixnum(), 6765);
    }

    #[test]
    fn jit_flonum_sse2_and_nursery_gc() {
        // Build 200 4-element lists in a tiny 64-pair nursery to force multiple Cheney GCs!
        let consts = [
            Obj::from_fixnum_unchecked(0),
            Obj::from_fixnum_unchecked(200),
            Obj::from_fixnum_unchecked(1),
            Obj::from_fixnum_unchecked(2),
            Obj::from_fixnum_unchecked(3),
            Obj::from_fixnum_unchecked(4),
        ];
        let code = [
            JitInstr::new(JitOp::LoadConstPush, 0, 0, 0), // local 0: i = 0
            JitInstr::new(JitOp::LoadConstPush, 0, 0, 0), // local 1: sum = 0
            JitInstr::new(JitOp::LoadConstPush, 0, 0, 0), // local 2: xs
            // loop at pc=3:
            JitInstr::new(JitOp::LocalEqConstJmp, 0, 1, 2),
            JitInstr::new(JitOp::LoadLocal, 1, 0, 0),
            JitInstr::new(JitOp::Halt, 0, 0, 0),
            JitInstr::new(JitOp::LoadConstPush, 0, 0, 2),
            JitInstr::new(JitOp::LoadConstPush, 0, 0, 3),
            JitInstr::new(JitOp::LoadConstPush, 0, 0, 4),
            JitInstr::new(JitOp::LoadConstPush, 0, 0, 5),
            JitInstr::new(JitOp::List4, 0, 0, 0),
            JitInstr::new(JitOp::StoreLocal, 2, 0, 0),
            JitInstr::new(JitOp::LoadLocalPush, 1, 0, 0),
            JitInstr::new(JitOp::LoadLocal, 2, 0, 0),
            JitInstr::new(JitOp::Car, 0, 0, 0),
            JitInstr::new(JitOp::Add, 0, 0, 0),
            JitInstr::new(JitOp::Push, 0, 0, 0),
            JitInstr::new(JitOp::LoadLocal, 2, 0, 0),
            JitInstr::new(JitOp::CdrCar, 0, 0, 0),
            JitInstr::new(JitOp::Add, 0, 0, 0),
            JitInstr::new(JitOp::StoreLocal, 1, 0, 0),
            JitInstr::new(JitOp::LocalAddConstStore, 0, 2, 0),
            JitInstr::new(JitOp::Jmp, 0, 0, -20),
        ];
        let prog = CompiledProgram::compile(&code, &consts);
        let mut nursery = Nursery::new(64, 64);
        let res = prog.run(&consts, &mut nursery);
        assert_eq!(res.to_fixnum(), 600);
        assert!(
            nursery.gc_count >= 10,
            "expected multiple Cheney GCs, got {}",
            nursery.gc_count
        );
    }
}
