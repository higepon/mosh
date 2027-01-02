/*
 * call.inc.cpp -
 *
 *   Copyright (c) 2008  Higepon(Taro Minowa)  <higepon@users.sourceforge.jp>
 *
 *   Redistribution and use in source and binary forms, with or without
 *   modification, are permitted provided that the following conditions
 *   are met:
 *
 *   1. Redistributions of source code must retain the above copyright
 *      notice, this list of conditions and the following disclaimer.
 *
 *   2. Redistributions in binary form must reproduce the above copyright
 *      notice, this list of conditions and the following disclaimer in the
 *      documentation and/or other materials provided with the distribution.
 *
 *   THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
 *   "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
 *   LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
 *   A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
 *   OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
 *   SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
 *   TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
 *   PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
 *   LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
 *   NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
 *   SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 *
 *  $Id: call.inc.cpp 183 2008-07-04 06:19:28Z higepon $
 */

            if (ac_.isCProcedure()) {
                COUNT_CALL(ac_);
                cl_ = ac_;
                CProcedure* const cprocedure = ac_.toCProcedure();
                const auto proc = cprocedure->proc;
                if (!MOSH_UNLIKELY(proc == applyEx || proc == evalEx || proc == internalFfiCallEx || proc == putStringEx)) {
                    // set pc_ before call() for pointing where to return.
                    // we can't "goto return_entry;", since pc_ will be overwritten by cprocedure on error.
                    pc_  = cprocedure->returnCode;
                    pc_[0] = Object::makeRaw(INSTRUCTION(RETURN));
                    pc_[1] = operand;
                    VM_ASSERT(operand.isFixnum());
                    const fixedint argc = operand.toFixnum();
                    ac_ = cprocedure->call(this, argc, sp_ - argc);
                // applyEx is just used for marking
                // We convert the apply request to a call request.
                } else if (proc == applyEx) {
                    const fixedint argc = operand.toFixnum();
                    Object* argv = sp_ - argc;
                    if (argc == 1) {
                        callWrongNumberOfArgumentsAtLeastViolationAfter(this, UC("apply"), 2, argc, L1(argv[0]));
                        NEXT;
                    }
                    sp_ = sp_ - argc;
                    ac_ = argv[0];
                    // (apply proc arg1 arg2 ... argsAsList)
                    // push arguments. The last argument is flatten.
                    for (int i = 1; i < argc; i++) {
                        if (i == argc - 1) {
                            Object lastPair = argv[i];
                            if (!lastPair.isList()) {
                                callAssertionViolationAfter(this, UC("apply"), UC("last argument should be proper list"), L1(lastPair));
                                NEXT;
                            }
                            for (int j = 0;; j++) {
                                if (lastPair.isNil()) {
                                    operand = Object::makeFixnum(argc - 2 + j);
                                    goto call_entry;
                                } else {
                                    push(lastPair.car());
                                    lastPair = lastPair.cdr();
                                }
                                // Check if we need to expand stack.
                                if (stackEnd_ < sp_ + 64) {
                                    int argLength = Pair::length(lastPair);
                                    if (argLength != -1) {
                                        expandStack(argLength + 10000);
                                    }
                                }
                            }
                        } else {
                            push(argv[i]);
                        }
                    }
                } else if (proc == evalEx) {
                    // don't share retCode with others.
                    // because apply's arguments length is not constant.
                    Object* const retCode = Object::makeObjectArray(2);
                    retCode[0] = Object::makeRaw(INSTRUCTION(RETURN));
                    retCode[1] = operand;

                    VM_ASSERT(operand.isFixnum());
                    const fixedint argc = operand.toFixnum();
                    pc_  = retCode;

                    ac_.toCProcedure()->call(this, argc, sp_ - argc);
                } else if (proc == internalFfiCallEx || proc == putStringEx) {
                    // ffi-call may be called recursively by ffi-callback.
                    Object* const retCode = Object::makeObjectArray(2);
                    retCode[0] = Object::makeRaw(INSTRUCTION(RETURN));
                    retCode[1] = operand;

                    VM_ASSERT(operand.isFixnum());
                    const fixedint argc = operand.toFixnum();
                    pc_  = retCode;
                    ac_ = ac_.toCProcedure()->call(this, argc, sp_ - argc);
                }
            } else if (ac_.isClosure()) {
                const Closure* const c = ac_.toClosure();
                if (MOSH_UNLIKELY(c->maxStack + sp_ >= stackEnd_)) {
//                    printf("CALL: stack expansion\n");
                    expandStack(stackSize_);
                }
                COUNT_CALL(ac_);
                VM_ASSERT(operand.isFixnum());
                const fixedint argLength = operand.toFixnum();
                const int requiredLength = c->argLength;
                dc_ = ac_;
                cl_ = ac_;
                pc_ = c->pc;
                if (c->isOptionalArg) {
                    const fixedint extraLength = argLength - requiredLength;
                    if (-1 == extraLength) {
                        Object* const sp = unShiftArgs(sp_, 1);
                        indexSet(sp, 0, Object::Nil);
                        sp_ = sp;
                        fp_ = sp - requiredLength;
                    } else if (extraLength >= 0) {
                        indexSet(sp_, extraLength, stackToPairArgs(sp_, extraLength + 1));
                        Object* const sp = sp_ - extraLength;
                        fp_ = sp - requiredLength;
                        sp_ = sp;
                    } else {
                        callWrongNumberOfArgumentsViolationAfter(this,
                                                                 ac_.toClosure()->sourceInfoString(this),
                                                                 requiredLength - 1,
                                                                 operand.toFixnum());
                    }
                } else if (requiredLength == argLength) {
                    fp_ = sp_ - argLength;
                } else {
                    Object args = Object::Nil;
                    for (int i = 0; i < operand.toFixnum(); i++) {
                        args = Object::cons(index(sp_, i), args);
                    }
                    callWrongNumberOfArgumentsViolationAfter(this,
                                                             ac_.toClosure()->sourceInfoString(this),
                                                             requiredLength,
                                                             operand.toFixnum(),
                                                             args);
                }
            } else if (ac_.isCallable()) {
                COUNT_CALL(ac_);
                cl_ = ac_;
                Callable* const callable = ac_.toCallable();
                VM_ASSERT(operand.isFixnum());
                const fixedint argc = operand.toFixnum();
                // set pc_ before call() for pointing where to return.
                pc_  = callable->returnCode;
                pc_[0] = Object::makeRaw(INSTRUCTION(RETURN));
                pc_[1] = operand;
                ac_ = ac_.toCallable()->call(this, static_cast<int>(argc), sp_ - argc);
//                 returnCode_[1] = operand;
//                pc_  = returnCode_;
//                goto return_entry;
            } else if (ac_.isRegexp()) {
//                extern Object rxmatchEx(Object args);
                VM_ASSERT(operand.isFixnum());
                const fixedint argc = operand.toFixnum();
                Object argv[2];
                argv[0] = ac_;
                argv[1] = sp_[-argc];
                const Object rxmatchProc = Object::makeCProcedure(scheme::rxmatchEx);
                CProcedure* const rxmatchCProc = rxmatchProc.toCProcedure();
                // set pc_ before call() for pointing where to return.
                pc_  = rxmatchCProc->returnCode;
                pc_[0] = Object::makeRaw(INSTRUCTION(RETURN));
                pc_[1] = operand;
                ac_ = rxmatchCProc->call(this, argc + 1, argv);
            } else if (ac_.isRegMatch()) {
//                extern Object regMatchProxy(Object args);
                VM_ASSERT(operand.isFixnum());
                const fixedint argc = operand.toFixnum();
                Object argv[2];
                argv[0] = ac_;
                argv[1] = sp_[-argc];
                ac_ = Object::makeCProcedure(scheme::regMatchProxy).toCProcedure()->call(this, argc + 1, argv);
//                 returnCode_[1] = operand;
//                 pc_  = returnCode_;
                goto return_entry;
            } else if (ac_.isContinuation()) {
                Continuation* const c = ac_.toContinuation();
                const int codeSize = 18;

                // This memory allocation is not time consuming. (I've checked)
                Object* code = Object::makeObjectArray(codeSize);
                code[0] = Object::makeRaw(Instruction::CONSTANT_PUSH);
                code[1] = c->winders();
                code[2] = Object::makeRaw(Instruction::DYNAMIC_WINDERS);
                code[3] = Object::makeRaw(Instruction::BRANCH_NOT_EQ);// (if (not (eq? new (current-dynamic-winders))) perform-dynamic-wind)
                code[4] = Object::makeFixnum(3);
                code[5] = Object::makeRaw(Instruction::LOCAL_JMP);
                code[6] = Object::makeFixnum(8);
                code[7] = Object::makeRaw(Instruction::FRAME);
                code[8] = Object::makeFixnum(6);
                code[9] = Object::makeRaw(Instruction::CONSTANT_PUSH);
                code[10] = c->winders();
//                VM_LOG1("winders=~a\n", c->winders());
                code[11] = Object::makeRaw(Instruction::REFER_GLOBAL_CALL);
                code[12] = Symbol::intern(UC("perform-dynamic-wind"));
                code[13] = Object::makeFixnum(1);
                code[14] = Object::makeRaw(Instruction::RESTORE_CONTINUATION);
                code[15] = operand;         // length of arguments
                code[16] = c->stack();      // stack
                code[17] = c->shiftSize(); // shift size
                Object* nextPc = getDirectThreadedCode(code, codeSize);
                pc_ = nextPc;
            } else {
                callAssertionViolationAfter(this, UC("apply"), UC("invalid application"), L1(ac_));
            }
