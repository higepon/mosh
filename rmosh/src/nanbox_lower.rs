//! Bytecode lowerer and runtime cache bridging `rmosh`'s `Op` closures to the
//! 8-byte NaN-boxed x86_64 Baseline JIT (`crate::nanbox_jit`).
//!
//! Any pure self-recursive or local-looping `Closure` whose reachable bytecode
//! consists of supported arithmetic, comparison, branch, local-variable, and
//! self-call ops is lowered once (with peephole superinstruction fusion),
//! compiled to native x86_64 code, and cached by its `ops` pointer. Unsupported
//! closures or non-immediate arguments transparently fall back to the standard
//! `rmosh` interpreter.

use std::cell::RefCell;
use std::collections::HashMap;

use crate::nanbox::{Nursery, Obj};
use crate::nanbox_jit::{CompiledProgram, JitInstr, JitOp};
use crate::objects::{Closure, Object};
use crate::op::Op;

struct CompiledClosure {
    code: CompiledProgram,
    consts: Vec<Obj>,
}

enum CacheEntry {
    Compiled(CompiledClosure),
    Unsupported,
}

const FAST_CACHE_SIZE: usize = 1024;

struct JitRuntime {
    nursery: Nursery,
    stack: Vec<u64>,
    /// Direct-mapped negative cache for unsupported `ops` pointers (O(1), no hashing).
    unsupported_fast: [usize; FAST_CACHE_SIZE],
    cache: HashMap<usize, CacheEntry>,
}

impl JitRuntime {
    fn new() -> Self {
        Self {
            nursery: Nursery::new(65536, 65536),
            stack: vec![0u64; 131072],
            unsupported_fast: [0; FAST_CACHE_SIZE],
            cache: HashMap::new(),
        }
    }
}

thread_local! {
    static JIT_RUNTIME: RefCell<JitRuntime> = RefCell::new(JitRuntime::new());
}

#[inline]
fn obj_from_rmosh(o: Object) -> Option<Obj> {
    Obj::try_from_object(&o)
}

#[inline]
fn obj_to_rmosh(o: Obj) -> Option<Object> {
    o.try_to_object()
}

/// Lower a single `rmosh` `Closure`'s reachable bytecode into `Vec<JitInstr>` +
/// constant pool, applying peephole superinstruction fusion.
fn lower_closure(self_closure: Object, closure: &Closure) -> Option<(Vec<JitInstr>, Vec<Obj>)> {
    if closure.ops.is_null() || closure.ops_len == 0 || closure.is_optional_arg {
        return None;
    }
    let ops = unsafe { std::slice::from_raw_parts(closure.ops, closure.ops_len) };
    let argc = closure.argc as usize;

    let mut consts: Vec<Obj> = Vec::new();
    let mut add_const = |o: Obj| -> u16 {
        if let Some(pos) = consts.iter().position(|&x| x == o) {
            pos as u16
        } else {
            let idx = consts.len() as u16;
            consts.push(o);
            idx
        }
    };

    // Entry trampoline:
    // [0]: CallSelf(argc, 0, 2)
    // [1]: Halt
    // [2..]: lowered closure body
    let mut instrs: Vec<JitInstr> = Vec::with_capacity(ops.len().min(256) + 2);
    instrs.push(JitInstr::new(JitOp::CallSelf, argc as u8, 0, 2));
    instrs.push(JitInstr::new(JitOp::Halt, 0, 0, 0));

    let mut pc_to_jit: Vec<Option<usize>> = vec![None; ops.len() + 1];
    let mut fixups: Vec<(usize, usize)> = Vec::new();
    let mut max_branch_target = 0usize;

    let mut pc = 0usize;
    while pc < ops.len() {
        pc_to_jit[pc] = Some(instrs.len());
        let op = match ops[pc] {
            Object::Instruction(op) => op,
            _ => return None,
        };
        pc += 1;

        match op {
            Op::Nop => {}
            Op::Frame => {
                pc += 1;
            }
            Op::PushFrame => {
                instrs.push(JitInstr::new(JitOp::Push, 0, 0, 0));
                pc += 1;
            }
            Op::Constant => {
                let c = obj_from_rmosh(*ops.get(pc)?)?;
                pc += 1;
                let idx = add_const(c);
                instrs.push(JitInstr::new(JitOp::LoadConst, 0, 0, idx as i32));
            }
            Op::ConstantPush => {
                let c = obj_from_rmosh(*ops.get(pc)?)?;
                pc += 1;
                let idx = add_const(c);
                instrs.push(JitInstr::new(JitOp::LoadConstPush, 0, 0, idx as i32));
            }
            Op::Push => {
                instrs.push(JitInstr::new(JitOp::Push, 0, 0, 0));
            }
            Op::PushConstant => {
                let c = obj_from_rmosh(*ops.get(pc)?)?;
                pc += 1;
                let idx = add_const(c);
                instrs.push(JitInstr::new(JitOp::Push, 0, 0, 0));
                instrs.push(JitInstr::new(JitOp::LoadConst, 0, 0, idx as i32));
            }
            Op::ReferLocal => {
                let slot = match *ops.get(pc)? {
                    Object::Fixnum(n) if (0..=255).contains(&n) => n as u8,
                    _ => return None,
                };
                pc += 1;

                // Peephole 1: ReferLocal(s) + Push + Constant(c) + BranchNotLt(skip) -> LocalLtConstJmp
                if let (
                    Some(Object::Instruction(Op::Push)),
                    Some(Object::Instruction(Op::Constant)),
                    Some(Object::Fixnum(c_val)),
                    Some(Object::Instruction(Op::BranchNotLt)),
                    Some(Object::Fixnum(skip)),
                ) = (
                    ops.get(pc),
                    ops.get(pc + 1),
                    ops.get(pc + 2),
                    ops.get(pc + 3),
                    ops.get(pc + 4),
                ) {
                    if let Some(nb) = Obj::try_from_fixnum(*c_val as i64) {
                        let c_idx = add_const(nb);
                        pc += 5;
                        let target = (pc as isize - 1 + *skip) as usize;
                        max_branch_target = max_branch_target.max(target);
                        let idx = instrs.len();
                        instrs.push(JitInstr::new(JitOp::LocalLtConstJmp, slot, c_idx, 0));
                        fixups.push((idx, target));
                        continue;
                    }
                }

                // Peephole 2: ReferLocal(s) + Push + Constant(c) + BranchNotNumberEqual(skip) -> LocalEqConstJmp
                if let (
                    Some(Object::Instruction(Op::Push)),
                    Some(Object::Instruction(Op::Constant)),
                    Some(c_obj),
                    Some(Object::Instruction(Op::BranchNotNumberEqual)),
                    Some(Object::Fixnum(skip)),
                ) = (
                    ops.get(pc),
                    ops.get(pc + 1),
                    ops.get(pc + 2),
                    ops.get(pc + 3),
                    ops.get(pc + 4),
                ) {
                    if let Some(nb) = obj_from_rmosh(*c_obj) {
                        let c_idx = add_const(nb);
                        pc += 5;
                        let target = (pc as isize - 1 + *skip) as usize;
                        max_branch_target = max_branch_target.max(target);
                        let idx = instrs.len();
                        instrs.push(JitInstr::new(JitOp::LocalEqConstJmp, slot, c_idx, 0));
                        fixups.push((idx, target));
                        continue;
                    }
                }

                // Peephole 3: ReferLocal(s1) + Push + ReferLocal(s2) + BranchNotLt(skip) -> LocalLtLocalJmp
                if let (
                    Some(Object::Instruction(Op::Push)),
                    Some(Object::Instruction(Op::ReferLocal)),
                    Some(Object::Fixnum(slot2)),
                    Some(Object::Instruction(Op::BranchNotLt)),
                    Some(Object::Fixnum(skip)),
                ) = (
                    ops.get(pc),
                    ops.get(pc + 1),
                    ops.get(pc + 2),
                    ops.get(pc + 3),
                    ops.get(pc + 4),
                ) {
                    if (0..=255).contains(slot2) {
                        pc += 5;
                        let target = (pc as isize - 1 + *skip) as usize;
                        max_branch_target = max_branch_target.max(target);
                        let idx = instrs.len();
                        instrs.push(JitInstr::new(
                            JitOp::LocalLtLocalJmp,
                            slot,
                            *slot2 as u16,
                            0,
                        ));
                        fixups.push((idx, target));
                        continue;
                    }
                }

                // Peephole 4: ReferLocal(s) + Push + Constant(c) + NumberSub + Push -> LocalSubConstPush
                if let (
                    Some(Object::Instruction(Op::Push)),
                    Some(Object::Instruction(Op::Constant)),
                    Some(Object::Fixnum(c_val)),
                    Some(Object::Instruction(Op::NumberSub)),
                    Some(Object::Instruction(Op::Push)),
                ) = (
                    ops.get(pc),
                    ops.get(pc + 1),
                    ops.get(pc + 2),
                    ops.get(pc + 3),
                    ops.get(pc + 4),
                ) {
                    if let Some(nb) = Obj::try_from_fixnum(*c_val as i64) {
                        let c_idx = add_const(nb);
                        pc += 5;
                        instrs.push(JitInstr::new(JitOp::LocalSubConstPush, slot, c_idx, 0));
                        continue;
                    }
                }

                // Peephole 5: ReferLocal(s) + Push -> LoadLocalPush
                if matches!(ops.get(pc), Some(Object::Instruction(Op::Push))) {
                    pc += 1;
                    instrs.push(JitInstr::new(JitOp::LoadLocalPush, slot, 0, 0));
                    continue;
                }

                instrs.push(JitInstr::new(JitOp::LoadLocal, slot, 0, 0));
            }
            Op::ReferLocalPush => {
                let slot = match *ops.get(pc)? {
                    Object::Fixnum(n) if (0..=255).contains(&n) => n as u8,
                    _ => return None,
                };
                pc += 1;
                if let (
                    Some(Object::Instruction(Op::Constant)),
                    Some(Object::Fixnum(c_val)),
                    Some(Object::Instruction(Op::NumberSubPush)),
                ) = (ops.get(pc), ops.get(pc + 1), ops.get(pc + 2))
                {
                    if let Some(nb) = Obj::try_from_fixnum(*c_val as i64) {
                        let idx = add_const(nb);
                        instrs.push(JitInstr::new(JitOp::LocalSubConstPush, slot, idx, 0));
                        pc += 3;
                        continue;
                    }
                }
                instrs.push(JitInstr::new(JitOp::LoadLocalPush, slot, 0, 0));
            }
            Op::ReferLocalPushConstant => {
                let slot = match *ops.get(pc)? {
                    Object::Fixnum(n) if (0..=255).contains(&n) => n as u8,
                    _ => return None,
                };
                let c_obj = *ops.get(pc + 1)?;
                pc += 2;
                if let (Object::Fixnum(c_val), Some(Object::Instruction(Op::NumberSubPush))) =
                    (c_obj, ops.get(pc))
                {
                    if let Some(nb) = Obj::try_from_fixnum(c_val as i64) {
                        let idx = add_const(nb);
                        instrs.push(JitInstr::new(JitOp::LocalSubConstPush, slot, idx, 0));
                        pc += 1;
                        continue;
                    }
                }
                let c = obj_from_rmosh(c_obj)?;
                let idx = add_const(c);
                instrs.push(JitInstr::new(JitOp::LoadLocalPush, slot, 0, 0));
                instrs.push(JitInstr::new(JitOp::LoadConst, 0, 0, idx as i32));
            }
            Op::NumberAdd => {
                instrs.push(JitInstr::new(JitOp::Add, 0, 0, 0));
            }
            Op::NumberAddPush => {
                instrs.push(JitInstr::new(JitOp::Add, 0, 0, 0));
                instrs.push(JitInstr::new(JitOp::Push, 0, 0, 0));
            }
            Op::NumberSub => {
                instrs.push(JitInstr::new(JitOp::Sub, 0, 0, 0));
            }
            Op::NumberSubPush => {
                instrs.push(JitInstr::new(JitOp::Sub, 0, 0, 0));
                instrs.push(JitInstr::new(JitOp::Push, 0, 0, 0));
            }
            Op::NumberMul => {
                instrs.push(JitInstr::new(JitOp::Mul, 0, 0, 0));
            }
            Op::NumberDiv => {
                instrs.push(JitInstr::new(JitOp::Div, 0, 0, 0));
            }
            Op::BranchNotLt => {
                let skip = match *ops.get(pc)? {
                    Object::Fixnum(n) => n,
                    _ => return None,
                };
                pc += 1;
                let target = (pc as isize - 1 + skip) as usize;
                max_branch_target = max_branch_target.max(target);
                let idx = instrs.len();
                instrs.push(JitInstr::new(JitOp::BranchNotLt, 0, 0, 0));
                fixups.push((idx, target));
            }
            Op::BranchNotNumberEqual => {
                let skip = match *ops.get(pc)? {
                    Object::Fixnum(n) => n,
                    _ => return None,
                };
                pc += 1;
                let target = (pc as isize - 1 + skip) as usize;
                max_branch_target = max_branch_target.max(target);
                let idx = instrs.len();
                instrs.push(JitInstr::new(JitOp::BranchNotEq, 0, 0, 0));
                fixups.push((idx, target));
            }
            Op::ReferLocalPushConstantBranchNotLe => {
                let slot = match *ops.get(pc)? {
                    Object::Fixnum(n) if (0..=255).contains(&n) => n as u8,
                    _ => return None,
                };
                let c_val = match *ops.get(pc + 1)? {
                    Object::Fixnum(n) => n as i64,
                    _ => return None,
                };
                let skip = match *ops.get(pc + 2)? {
                    Object::Fixnum(n) => n,
                    _ => return None,
                };
                pc += 3;
                let c_plus_1 = Obj::try_from_fixnum(c_val.checked_add(1)?)?;
                let c_idx = add_const(c_plus_1);
                let target = (pc as isize - 1 + skip) as usize;
                max_branch_target = max_branch_target.max(target);
                let idx = instrs.len();
                instrs.push(JitInstr::new(JitOp::LocalLtConstJmp, slot, c_idx, 0));
                fixups.push((idx, target));
            }
            Op::ReferLocalPushConstantBranchNotNumberEqual => {
                let slot = match *ops.get(pc)? {
                    Object::Fixnum(n) if (0..=255).contains(&n) => n as u8,
                    _ => return None,
                };
                let c_obj = obj_from_rmosh(*ops.get(pc + 1)?)?;
                let skip = match *ops.get(pc + 2)? {
                    Object::Fixnum(n) => n,
                    _ => return None,
                };
                pc += 3;
                let c_idx = add_const(c_obj);
                let target = (pc as isize - 1 + skip) as usize;
                max_branch_target = max_branch_target.max(target);
                let idx = instrs.len();
                instrs.push(JitInstr::new(JitOp::LocalEqConstJmp, slot, c_idx, 0));
                fixups.push((idx, target));
            }
            Op::LocalJmp => {
                let skip = match *ops.get(pc)? {
                    Object::Fixnum(n) => n,
                    _ => return None,
                };
                pc += 1;
                let target = (pc as isize - 1 + skip) as usize;
                max_branch_target = max_branch_target.max(target);
                let idx = instrs.len();
                instrs.push(JitInstr::new(JitOp::Jmp, 0, 0, 0));
                fixups.push((idx, target));
            }
            Op::ReferGlobal => {
                // Match ReferGlobal(self) + Call(argc) or ReferGlobal(self) + TailCall(depth, argc)
                let sym = match *ops.get(pc)? {
                    Object::Symbol(s) => s,
                    _ => return None,
                };
                if sym.global_value != Some(self_closure) {
                    return None;
                }
                pc += 1;
                match *ops.get(pc)? {
                    Object::Instruction(Op::Call) => {
                        let call_argc = match *ops.get(pc + 1)? {
                            Object::Fixnum(n) if n == argc as isize => n as u8,
                            _ => return None,
                        };
                        pc += 2;
                        if matches!(ops.get(pc), Some(Object::Instruction(Op::Return))) {
                            instrs.push(JitInstr::new(JitOp::TailCallSelf, call_argc, 0, 2));
                            // Skip trailing Return(argc) if we're at the end
                            if pc + 2 > max_branch_target {
                                pc += 2;
                                break;
                            }
                        } else {
                            instrs.push(JitInstr::new(JitOp::CallSelf, call_argc, 0, 2));
                        }
                    }
                    Object::Instruction(Op::TailCall) => {
                        let _depth = ops.get(pc + 1)?;
                        let call_argc = match *ops.get(pc + 2)? {
                            Object::Fixnum(n) if n == argc as isize => n as u8,
                            _ => return None,
                        };
                        pc += 3;
                        instrs.push(JitInstr::new(JitOp::TailCallSelf, call_argc, 0, 2));
                        if pc > max_branch_target {
                            break;
                        }
                    }
                    _ => return None,
                }
            }
            Op::ReferGlobalCall => {
                let sym = match *ops.get(pc)? {
                    Object::Symbol(s) => s,
                    _ => return None,
                };
                let call_argc = match *ops.get(pc + 1)? {
                    Object::Fixnum(n) if n == argc as isize => n as u8,
                    _ => return None,
                };
                pc += 2;
                if sym.global_value != Some(self_closure) {
                    return None;
                }
                if matches!(ops.get(pc), Some(Object::Instruction(Op::Return))) {
                    instrs.push(JitInstr::new(JitOp::TailCallSelf, call_argc, 0, 2));
                    if pc + 2 > max_branch_target {
                        pc += 2;
                        break;
                    }
                } else {
                    instrs.push(JitInstr::new(JitOp::CallSelf, call_argc, 0, 2));
                }
            }
            Op::Return => {
                pc += 1; // argc operand
                instrs.push(JitInstr::new(JitOp::Ret, argc as u8, 0, 0));
                if pc > max_branch_target {
                    break;
                }
            }
            Op::Cons => {
                instrs.push(JitInstr::new(JitOp::Cons, 0, 0, 0));
            }
            Op::Car => {
                instrs.push(JitInstr::new(JitOp::Car, 0, 0, 0));
            }
            Op::Cdr => {
                instrs.push(JitInstr::new(JitOp::Cdr, 0, 0, 0));
            }
            Op::Cadr => {
                instrs.push(JitInstr::new(JitOp::CdrCar, 0, 0, 0));
            }
            _ => return None,
        }
    }
    if pc <= ops.len() {
        pc_to_jit[pc] = Some(instrs.len());
    }

    // Only JIT closures that actually contain recursion or a loop.
    let has_loop_or_rec = instrs
        .iter()
        .skip(2)
        .any(|i| matches!(i.op, JitOp::CallSelf | JitOp::TailCallSelf | JitOp::Jmp));
    if !has_loop_or_rec {
        return None;
    }

    // Pass 1.5: Tail-recursion in-place loop fusion (zero stack traffic for 2-arg loops).
    // Pattern: LocalSubConstPush(0, k1) + LoadLocalPush(1) + LoadConst(c2) + Add + Push + TailCallSelf(2, 2)
    //       -> LocalAddConstStore(0, -k1) + LocalAddConstStore(1, c2) + Jmp(2)
    // (preserves exact instruction indices by rewriting in-place with Nop? We only rewrite when no branch jumps inside.)
    let branch_targets: std::collections::HashSet<usize> = fixups
        .iter()
        .filter_map(|&(_, t_pc)| pc_to_jit.get(t_pc).and_then(|x| *x))
        .collect();
    drop(add_const);
    if argc == 2 && instrs.len() >= 8 {
        let mut i = 2usize;
        while i + 5 < instrs.len() {
            let safe_no_inner_target = (i + 1..=i + 5).all(|idx| !branch_targets.contains(&idx));
            if safe_no_inner_target
                && instrs[i].op == JitOp::LocalSubConstPush
                && instrs[i].a == 0
                && instrs[i + 1].op == JitOp::LoadLocalPush
                && instrs[i + 1].a == 1
                && instrs[i + 2].op == JitOp::LoadConst
                && instrs[i + 3].op == JitOp::Add
                && instrs[i + 4].op == JitOp::Push
                && instrs[i + 5].op == JitOp::TailCallSelf
                && instrs[i + 5].a == 2
                && instrs[i + 5].imm == 2
            {
                let k1 = consts[instrs[i].b as usize].to_fixnum();
                if let Some(neg_k1) = k1.checked_neg().and_then(Obj::try_from_fixnum) {
                    let neg_idx = if let Some(pos) = consts.iter().position(|&x| x == neg_k1) {
                        pos as u16
                    } else {
                        let idx = consts.len() as u16;
                        consts.push(neg_k1);
                        idx
                    };
                    let c2_idx = instrs[i + 2].imm as u16;
                    // Rewrite in place: [i]=LocalAddConstStore(0, -k1), [i+1]=LocalAddConstStore(1, c2), [i+2]=Jmp(2)
                    // Shift remaining instructions and update pc_to_jit / fixups: since TailCallSelf is at the end
                    // of the loop body, simply truncating the 3 dead slots after Jmp(2) if at end is super clean!
                    if i + 6 == instrs.len() {
                        instrs[i] = JitInstr::new(JitOp::LocalAddConstStore, 0, neg_idx, 0);
                        instrs[i + 1] = JitInstr::new(JitOp::LocalAddConstStore, 1, c2_idx, 0);
                        let jmp_rel = 2isize - (i as isize + 2 + 1);
                        instrs[i + 2] = JitInstr::new(JitOp::Jmp, 0, 0, jmp_rel as i32);
                        instrs.truncate(i + 3);
                        break;
                    }
                }
            }
            i += 1;
        }
    }

    // Pass 2: resolve relative branch offsets (imm = target_jit - (jit_idx + 1)).
    for (jit_idx, target_pc) in fixups {
        let target_jit = (*pc_to_jit.get(target_pc)?)?;
        instrs[jit_idx].imm = (target_jit as isize - (jit_idx as isize + 1)) as i32;
    }

    Some((instrs, consts))
}

/// Attempt to execute `closure` via the 8-byte NaN-boxing x86_64 Baseline JIT.
/// Returns `Some(result)` on success, or `None` to fall back to the interpreter.
pub fn try_run_closure_jit(
    self_closure: Object,
    closure: &Closure,
    args: &[Object],
) -> Option<Object> {
    if closure.is_optional_arg || !closure.free_vars.is_empty() || args.len() > 8 {
        return None;
    }

    let key = closure.ops as usize;
    let fast_slot = (key >> 4) & (FAST_CACHE_SIZE - 1);

    JIT_RUNTIME.with(|rt_cell| {
        let rt = &mut *rt_cell.borrow_mut();

        // Ultra-fast O(1) negative cache hit for unsupported closures.
        if rt.unsupported_fast[fast_slot] == key {
            return None;
        }

        // Fast-check all arguments are convertible immediates.
        let mut nb_args = [Obj::NIL; 8];
        for (i, &arg) in args.iter().enumerate() {
            nb_args[i] = obj_from_rmosh(arg)?;
        }

        if !rt.cache.contains_key(&key) {
            let entry = match lower_closure(self_closure, closure) {
                Some((instrs, consts)) => {
                    let code = CompiledProgram::compile(&instrs, &consts);
                    CacheEntry::Compiled(CompiledClosure { code, consts })
                }
                None => {
                    rt.unsupported_fast[fast_slot] = key;
                    CacheEntry::Unsupported
                }
            };
            rt.cache.insert(key, entry);
        }

        let compiled = match rt.cache.get(&key)? {
            CacheEntry::Compiled(c) => c,
            CacheEntry::Unsupported => {
                rt.unsupported_fast[fast_slot] = key;
                return None;
            }
        };

        let res = compiled.code.run_with_args(
            &compiled.consts,
            &mut rt.nursery,
            &mut rt.stack,
            &nb_args[..args.len()],
        );
        obj_to_rmosh(res)
    })
}
