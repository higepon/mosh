use crate::numbers::{div, mul, Flonum};
use crate::{
    bug,
    error::SchemeError,
    gc::GcRef,
    numbers::{add, eqv, ge, gt, le, lt, sub, ObjectExt},
    objects::{Closure, Object, Symbol},
    op::Op,
    procs::{self, reg_match_proxy, rxmatch},
};

use super::Vm;

struct SyncReturnCodes([[Object; 2]; 16]);
unsafe impl Sync for SyncReturnCodes {}
static RETURN_CODES: SyncReturnCodes = SyncReturnCodes([
    [Object::Instruction(Op::Return), Object::Fixnum(0)],
    [Object::Instruction(Op::Return), Object::Fixnum(1)],
    [Object::Instruction(Op::Return), Object::Fixnum(2)],
    [Object::Instruction(Op::Return), Object::Fixnum(3)],
    [Object::Instruction(Op::Return), Object::Fixnum(4)],
    [Object::Instruction(Op::Return), Object::Fixnum(5)],
    [Object::Instruction(Op::Return), Object::Fixnum(6)],
    [Object::Instruction(Op::Return), Object::Fixnum(7)],
    [Object::Instruction(Op::Return), Object::Fixnum(8)],
    [Object::Instruction(Op::Return), Object::Fixnum(9)],
    [Object::Instruction(Op::Return), Object::Fixnum(10)],
    [Object::Instruction(Op::Return), Object::Fixnum(11)],
    [Object::Instruction(Op::Return), Object::Fixnum(12)],
    [Object::Instruction(Op::Return), Object::Fixnum(13)],
    [Object::Instruction(Op::Return), Object::Fixnum(14)],
    [Object::Instruction(Op::Return), Object::Fixnum(15)],
]);

impl Vm {
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn push_op(&mut self) {
        self.push(self.ac);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn constant_op(&mut self) {
        let v = self.operand();
        self.set_return_value(v);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_add_op(&mut self) {
        let lhs = self.pop();
        let rhs = self.ac;
        match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => match a.checked_add(b) {
                Some(v) => self.set_return_value(Object::Fixnum(v)),
                None => {
                    let val = add(&mut self.gc, lhs, rhs);
                    self.set_return_value(val);
                }
            },
            (Object::Flonum(a), Object::Flonum(b)) => {
                self.set_return_value(Object::Flonum(Flonum::new(a.value() + b.value())));
            }
            (a, b) => {
                let val = add(&mut self.gc, a, b);
                self.set_return_value(val);
            }
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn enter_op(&mut self, n: isize) {
        self.fp = self.dec(self.sp, n);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn branch_not_null_op(&mut self, skip_offset: isize) {
        if self.ac.is_nil() {
            self.set_return_value(Object::True);
        } else {
            self.set_return_value(Object::False);
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn refer_free_op(&mut self, n: usize) {
        let val = self.dc.to_closure().refer_free(n);
        self.set_return_value(val);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn car_op(&mut self) -> Result<Object, SchemeError> {
        match self.ac {
            Object::Pair(pair) => {
                self.set_return_value(pair.car);
                Ok(Object::Unspecified)
            }
            obj => self.call_assertion_violation_after("car", "pair required", &[obj]),
        }
    }

    pub(super) fn call_assertion_violation_after(
        &mut self,
        who: &str,
        message: &str,
        irritants: &[Object],
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let irritants = self.gc.listn(irritants);
        self.raise_after3("assertion-violation", who, message, irritants)
    }

    pub(super) fn call_assertion_violation_obj_after(
        &mut self,
        who: Object,
        message: Object,
        irritants: Object,
    ) -> Result<Object, SchemeError> {
        self.raise_after3("assertion-violation", who, message, irritants)
    }

    pub(super) fn call_io_decoding_error_after(
        &mut self,
        who: &str,
        message: &str,
        irritants: &[Object],
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let irritants = self.gc.listn(irritants);
        self.raise_after3("raise-i/o-decoding-error", who, message, irritants)
    }

    pub(super) fn call_io_file_not_exist_after(
        &mut self,
        who: &str,
        message: &str,
        irritants: &[Object],
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let irritants = self.gc.listn(irritants);
        self.raise_after3(
            "raise-i/o-file-does-not-exist-error",
            who,
            message,
            irritants,
        )
    }

    pub(super) fn call_io_file_already_exist_after(
        &mut self,
        who: &str,
        message: &str,
        irritants: &[Object],
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let irritants = self.gc.listn(irritants);
        self.raise_after3(
            "raise-i/o-file-already-exists-error",
            who,
            message,
            irritants,
        )
    }

    pub(super) fn call_io_encoding_error_after(
        &mut self,
        who: &str,
        message: &str,
        ch: char,
        irritants: &[Object],
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let ch = Object::Char(ch);
        let irritants = self.gc.listn(irritants);
        self.raise_after4("raise-i/o-encoding-error", who, message, ch, irritants)
    }

    pub(super) fn call_error_after(
        &mut self,
        who: &str,
        message: &str,
        irritants: &[Object],
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let irritants = self.gc.listn(irritants);
        self.raise_after3("error", who, message, irritants)
    }

    pub(super) fn call_io_invalid_position_after(
        &mut self,
        who: &str,
        message: &str,
        irritants: &[Object],
        position: Object,
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let irritants = self.gc.listn(irritants);
        self.raise_after4(
            "raise-i/o-invalid-position-error",
            who,
            message,
            position,
            irritants,
        )
    }

    pub(super) fn implementation_restriction_violation_after(
        &mut self,
        who: &str,
        message: &str,
        irritants: &[Object],
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let irritants = self.gc.listn(irritants);
        self.raise_after3(
            "implementation-restriction-violation",
            who,
            message,
            irritants,
        )
    }

    pub(super) fn call_read_error_after(
        &mut self,
        who: &str,
        message: &str,
        irritants: &[Object],
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        let irritants = self.gc.listn(irritants);
        self.raise_after3("raise-i/o-read-error", who, message, irritants)
    }

    pub(super) fn call_raise_lexical_violation_read_error_after(
        &mut self,
        who: &str,
        message: &str,
    ) -> Result<Object, SchemeError> {
        let who = self.gc.new_string(who);
        let message = self.gc.new_string(message);
        self.raise_after2("raise-lexical-violation-read-error", who, message)
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn refer_local_op(&mut self, n: isize) {
        let obj = self.refer_local(n);
        self.set_return_value(obj);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn refer_global_op(&mut self, symbol: GcRef<Symbol>) -> Result<Object, SchemeError> {
        match symbol.global_value {
            Some(value) => {
                self.set_return_value(value);
            }
            None => {
                self.call_assertion_violation_after(
                    "identifier",
                    "not found",
                    &[Object::Symbol(symbol)],
                )?;
            }
        }
        Ok(Object::Unspecified)
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn cdr_op(&mut self) -> Result<Object, SchemeError> {
        match self.ac {
            Object::Pair(pair) => {
                self.set_return_value(pair.cdr);
                Ok(Object::Unspecified)
            }
            _ => {
                let irritatns = self.gc.list1(self.ac);
                self.call_assertion_violation_after("cdr", "pair required", &[irritatns])
            }
        }
    }

    #[allow(clippy::mut_range_bound)]
    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn call_op(&mut self, argc: isize) -> Result<Object, SchemeError> {
        let mut argc = argc;
        'call: loop {
            match self.ac {
                Object::Closure(closure) => {
                    self.dc = self.ac;
                    self.cl = self.ac;
                    self.pc = closure.ops;
                    if closure.is_optional_arg {
                        let extra_len = argc - closure.argc;
                        if -1 == extra_len {
                            let sp = self.unshift_args(self.sp, 1);
                            self.index_set(sp, 0, Object::Nil);
                            self.sp = sp;
                            self.fp = self.dec(self.sp, closure.argc);
                        } else if extra_len >= 0 {
                            let args = self.stack_to_pair(extra_len + 1);
                            self.index_set(self.sp, extra_len, args);
                            let sp = self.dec(self.sp, extra_len);
                            self.fp = self.dec(sp, closure.argc);
                            self.sp = sp;
                        } else {
                            self.call_assertion_violation_after(
                                "call",
                                &format!(
                                    "wrong number of arguments {} required but got {}",
                                    closure.argc, argc
                                ),
                                &[self.ac],
                            )?;
                        }
                    } else if argc == closure.argc {
                        #[cfg(all(feature = "nanbox", target_arch = "x86_64", unix))]
                        if closure.free_vars.is_empty() {
                            let start = (unsafe { self.sp.offset_from(self.stack.as_ptr()) } - argc)
                                as usize;
                            let args = &self.stack[start..start + argc as usize];
                            if let Some(res) =
                                crate::nanbox_lower::try_run_closure_jit(self.ac, &closure, args)
                            {
                                self.set_return_value(res);
                                self.pc = self.allocate_return_code(argc);
                                break 'call;
                            }
                        }
                        self.fp = self.dec(self.sp, argc);
                    } else {
                        self.call_assertion_violation_after(
                            "call",
                            &format!(
                                "wrong number of arguments {} required but got {}",
                                closure.argc, argc
                            ),
                            &[self.ac],
                        )?;
                    }
                }
                Object::Procedure(procedure) => {
                    let start =
                        (unsafe { self.sp.offset_from(self.stack.as_ptr()) } - argc) as usize;
                    let uargc: usize = argc as usize;
                    self.cl = self.ac;
                    let mut stack_buf = [Object::Unspecified; 8];
                    let mut heap_buf: Vec<Object>;
                    let args: &mut [Object] = if uargc <= 8 {
                        stack_buf[..uargc].copy_from_slice(&self.stack[start..start + uargc]);
                        &mut stack_buf[..uargc]
                    } else {
                        heap_buf = self.stack[start..start + uargc].to_owned();
                        &mut heap_buf[..]
                    };

                    // We convert apply call to Op::Call.
                    if procedure.func as usize == procs::apply as usize {
                        if argc == 1 {
                            self.call_assertion_violation_after(
                                "apply",
                                "need two or more arguments but only 1 argument",
                                &[],
                            )?;
                            return Ok(Object::Unspecified);
                        }
                        self.sp = self.dec(self.sp, argc);
                        self.ac = args[0];
                        // (apply proc arg1 arg2 ... args-as-list)
                        // We push arguments here. The last argument is flatten list.
                        for i in 1..argc {
                            if i == argc - 1 {
                                let mut last_pair = args[i as usize];
                                if !last_pair.is_list() {
                                    self.call_assertion_violation_after(
                                        "apply",
                                        "last arguments shoulbe proper list but got",
                                        &[last_pair],
                                    )?;
                                    return Ok(Object::Unspecified);
                                }
                                let mut j: isize = 0;
                                loop {
                                    if last_pair.is_nil() {
                                        argc = argc - 2 + j;
                                        continue 'call;
                                    } else {
                                        match last_pair {
                                            Object::Pair(pair) => {
                                                self.push(pair.car);
                                                last_pair = pair.cdr;
                                            }
                                            _ => {
                                                bug!("Never reached");
                                            }
                                        }
                                    }
                                    j += 1;
                                }
                            } else {
                                self.push(args[i as usize]);
                            }
                        }
                    } else if procedure.func as usize == procs::eval as usize {
                        self.pc = self.allocate_return_code(argc);
                        (procedure.func)(self, args)?;
                    } else {
                        self.cl = self.ac;
                        self.pc = if (0..16).contains(&argc) {
                            RETURN_CODES.0[argc as usize].as_ptr()
                        } else {
                            self.allocate_return_code(argc)
                        };
                        /*
                        // debug
                        let free_vars = default_free_vars(&mut self.gc);
                        for free_var in free_vars {
                            if free_var.to_procedure().func as usize == procedure.func as usize {
                                println!("free_var={} called", free_var.to_procedure().name)
                            }
                        }
                        */
                        self.ac = (procedure.func)(self, args)?;
                    }
                }
                Object::Continuation(mut c) => {
                    if c.restore_code.is_empty() {
                        let winders = c.winders;
                        let stack = c.stack;
                        let shift_size = c.shift_size;
                        c.restore_code.push(Object::Instruction(Op::ConstantPush));
                        c.restore_code.push(winders);
                        c.restore_code.push(Object::Instruction(Op::DynamicWinders));
                        c.restore_code.push(Object::Instruction(Op::BranchNotEq));
                        c.restore_code.push(Object::Fixnum(3));
                        c.restore_code.push(Object::Instruction(Op::LocalJmp));
                        c.restore_code.push(Object::Fixnum(8));
                        c.restore_code.push(Object::Instruction(Op::Frame));
                        c.restore_code.push(Object::Fixnum(6));
                        c.restore_code.push(Object::Instruction(Op::ConstantPush));
                        c.restore_code.push(winders);
                        c.restore_code
                            .push(Object::Instruction(Op::ReferGlobalCall));
                        c.restore_code
                            .push(self.gc.symbol_intern("perform-dynamic-wind"));
                        c.restore_code.push(Object::Fixnum(1));
                        c.restore_code
                            .push(Object::Instruction(Op::RestoreContinuation));
                        c.restore_code.push(Object::Fixnum(argc));
                        c.restore_code.push(stack);
                        c.restore_code.push(Object::Fixnum(shift_size));
                    }
                    self.pc = c.restore_code.as_ptr();
                }
                Object::Regexp(_) => {
                    let mut args = vec![self.ac, self.index(self.sp, argc - 1)];
                    self.pc = self.allocate_return_code(argc);
                    self.ac = rxmatch(self, &mut args)?;
                }
                Object::RegMatch(_) => {
                    let mut args = if argc == 1 {
                        vec![self.ac, self.index(self.sp, argc - 1)]
                    } else {
                        vec![self.ac]
                    };
                    self.pc = self.allocate_return_code(argc);
                    self.ac = reg_match_proxy(self, &mut args)?;
                }
                _ => {
                    self.call_assertion_violation_after(
                        "call",
                        &format!("can't call {}", self.ac),
                        &[self.ac],
                    )?;
                }
            }
            break;
        }
        Ok(Object::Unspecified)
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn define_global_op(&mut self, symbol: GcRef<Symbol>) {
        let mut sym = symbol;
        sym.global_value = Some(self.ac);
        self.globals.insert(symbol, self.ac);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_sub_op(&mut self) {
        let lhs = self.pop();
        let rhs = self.ac;
        match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => match a.checked_sub(b) {
                Some(v) => self.set_return_value(Object::Fixnum(v)),
                None => {
                    let result = sub(&mut self.gc, lhs, rhs);
                    self.set_return_value(result);
                }
            },
            (Object::Flonum(a), Object::Flonum(b)) => {
                self.set_return_value(Object::Flonum(Flonum::new(a.value() - b.value())));
            }
            _ => {
                let result = sub(&mut self.gc, lhs, rhs);
                self.set_return_value(result);
            }
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn frame_op(&mut self) {
        // Call frame in stack.
        // ======================
        //          pc*
        // ======================
        //          dc
        // ======================
        //          cl
        // ======================
        //          fp
        // ======== sp ==========
        //
        // where pc* = pc + skip_offset -1
        let skip_offset = self.operand().to_isize();
        let next_pc = self.jump(self.pc, skip_offset - 1);
        self.make_frame(next_pc);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn closure_op(&mut self) {
        let size = self.usize_operand();
        let arg_len = self.isize_operand();
        let is_optional_arg = self.bool_operand();
        let num_free_vars = self.isize_operand();
        let _max_stack = self.operand();
        let src_info = self.operand();
        let mut free_vars = vec![];
        let start = self.dec(self.sp, 1);
        for i in 0..num_free_vars {
            let var = unsafe { *start.offset(-i) };
            free_vars.push(var);
        }
        // Don't call self.alloc here.
        // Becase it can trigger gc and free the allocated object *before* it is rooted.
        let c = self.gc.alloc(Closure::new(
            self.pc,
            size - 1,
            arg_len,
            is_optional_arg,
            free_vars,
            src_info,
        ));
        self.set_return_value(Object::Closure(c));
        self.sp = self.dec(self.sp, num_free_vars);
        self.pc = self.jump(self.pc, size as isize - 6);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn branch_not_eq_op(&mut self) {
        let skip_offset = self.isize_operand();
        let lhs = self.pop();
        let rhs = self.ac;
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a == b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() == b.value(),
            _ => eqv(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
        if !op_result {
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn branch_not_gt_op(&mut self) {
        let skip_offset = self.isize_operand();
        let lhs = self.pop();
        let rhs = self.ac;
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a > b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() > b.value(),
            _ => gt(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
        if !op_result {
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn branch_not_lt_op(&mut self) {
        let skip_offset = self.isize_operand();
        let lhs = self.pop();
        let rhs = self.ac;
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a < b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() < b.value(),
            _ => lt(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
        if !op_result {
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn branch_not_ge_op(&mut self) {
        let skip_offset = self.isize_operand();
        let lhs = self.pop();
        let rhs = self.ac;
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a >= b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() >= b.value(),
            _ => ge(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
        if !op_result {
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn branch_not_le_op(&mut self) {
        let skip_offset = self.isize_operand();
        let lhs = self.pop();
        let rhs = self.ac;
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a <= b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() <= b.value(),
            _ => le(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
        if !op_result {
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_equal_op(&mut self) {
        let lhs = self.pop();
        let rhs = self.ac;
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a == b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() == b.value(),
            _ => eqv(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_ge_op(&mut self) -> Result<(), SchemeError> {
        let lhs = self.pop();
        let rhs = self.ac;
        match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => {
                self.set_return_value((a >= b).to_obj());
            }
            (Object::Flonum(a), Object::Flonum(b)) => {
                self.set_return_value((a.value() >= b.value()).to_obj());
            }
            _ => {
                if lhs.is_number() && rhs.is_number() {
                    let op_result = ge(lhs, rhs);
                    self.set_return_value(op_result.to_obj());
                } else {
                    let err_args = self.gc.listn(&[lhs, rhs]);
                    self.arg_err(">=", "numbers", err_args)?;
                }
            }
        }
        Ok(())
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_gt_op(&mut self) -> Result<(), SchemeError> {
        let lhs = self.pop();
        let rhs = self.ac;
        match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => {
                self.set_return_value((a > b).to_obj());
            }
            (Object::Flonum(a), Object::Flonum(b)) => {
                self.set_return_value((a.value() > b.value()).to_obj());
            }
            _ => {
                if lhs.is_number() && rhs.is_number() {
                    let op_result = gt(lhs, rhs);
                    self.set_return_value(op_result.to_obj());
                } else {
                    let err_args = self.gc.listn(&[lhs, rhs]);
                    self.arg_err(">", "numbers", err_args)?;
                }
            }
        }
        Ok(())
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_le_op(&mut self) -> Result<(), SchemeError> {
        let lhs = self.pop();
        let rhs = self.ac;
        match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => {
                self.set_return_value((a <= b).to_obj());
            }
            (Object::Flonum(a), Object::Flonum(b)) => {
                self.set_return_value((a.value() <= b.value()).to_obj());
            }
            _ => {
                if lhs.is_number() && rhs.is_number() {
                    let op_result = le(lhs, rhs);
                    self.set_return_value(op_result.to_obj());
                } else {
                    let err_args = self.gc.listn(&[lhs, rhs]);
                    self.arg_err("<=", "numbers", err_args)?;
                }
            }
        }
        Ok(())
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_lt_op(&mut self) -> Result<(), SchemeError> {
        let lhs = self.pop();
        let rhs = self.ac;
        match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => {
                self.set_return_value((a < b).to_obj());
            }
            (Object::Flonum(a), Object::Flonum(b)) => {
                self.set_return_value((a.value() < b.value()).to_obj());
            }
            _ => {
                if lhs.is_number() && rhs.is_number() {
                    let op_result = lt(lhs, rhs);
                    self.set_return_value(op_result.to_obj());
                } else {
                    let err_args = self.gc.listn(&[lhs, rhs]);
                    self.arg_err("<", "numbers", err_args)?;
                }
            }
        }
        Ok(())
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_mul_op(&mut self) {
        let lhs = self.pop();
        let rhs = self.ac;
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => match a.checked_mul(b) {
                Some(p) => Object::Fixnum(p),
                None => mul(&mut self.gc, lhs, rhs),
            },
            (Object::Flonum(a), Object::Flonum(b)) => {
                Object::Flonum(Flonum::new(a.value() * b.value()))
            }
            _ => mul(&mut self.gc, lhs, rhs),
        };
        self.set_return_value(op_result);
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn number_div_op(&mut self) -> Result<(), SchemeError> {
        let n = self.pop();
        let d = self.ac;
        if let (Object::Flonum(a), Object::Flonum(b)) = (n, d) {
            if b.value() != 0.0 {
                self.set_return_value(Object::Flonum(Flonum::new(a.value() / b.value())));
                return Ok(());
            }
        }
        match div(&mut self.gc, n, d) {
            Ok(result) => self.set_return_value(result),
            Err(SchemeError::Div0) => {
                let irritants = self.gc.list2(n, d);
                self.call_assertion_violation_after("/", "divsion by zero", &[irritants])?;
            }
            _ => bug!("Unknown error"),
        }
        Ok(())
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn refer_local_push_constant_branch_not_le_op(&mut self) {
        let n = self.isize_operand();
        let lhs = self.refer_local(n);
        let rhs = self.operand();
        let skip_offset = self.isize_operand();
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a <= b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() <= b.value(),
            _ => le(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
        if !op_result {
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn refer_local_push_constant_branch_not_ge_op(&mut self) {
        let n = self.isize_operand();
        let lhs = self.refer_local(n);
        let rhs = self.operand();
        let skip_offset = self.isize_operand();
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a >= b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() >= b.value(),
            _ => ge(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
        if !op_result {
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }

    #[cfg_attr(not(debug_assertions), inline(always))]
    pub(super) fn refer_local_branch_not_lt_op(&mut self) {
        let n = self.isize_operand();
        let rhs = self.refer_local(n);
        let lhs = self.pop();
        let skip_offset = self.isize_operand();
        let op_result = match (lhs, rhs) {
            (Object::Fixnum(a), Object::Fixnum(b)) => a < b,
            (Object::Flonum(a), Object::Flonum(b)) => a.value() < b.value(),
            _ => lt(lhs, rhs),
        };
        self.set_return_value(op_result.to_obj());
        if !op_result {
            self.pc = self.jump(self.pc, skip_offset - 1);
        }
    }
}
