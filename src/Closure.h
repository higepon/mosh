/*
 * Closure.h - <closure>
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
 *  $Id$
 */

#ifndef SCHEME_CLOSURE_H_
#define SCHEME_CLOSURE_H_

#include <new>

namespace scheme {

class Closure EXTEND_GC
{
public:
    enum {
        HEADER_SIZE = 9,
    };

    Closure(Object* pc, size_t size, int argLength, bool isOptionalArg, const Object* freeVars, int freeVariablesNum, int maxStack, Object sourceInfo)
        : pc(pc)
        ,size(size)
        ,argLength(argLength)
        ,isOptionalArg(isOptionalArg)
        ,freeVariablesNum(freeVariablesNum)
        ,maxStack(maxStack)
        ,sourceInfo(sourceInfo)
        ,prev(Object::False)
    {
        freeVariables = Object::makeObjectArrayLocal(freeVariablesNum);
        for (int i = 0; i < freeVariablesNum; i++) {
            this->freeVariables[i] = freeVars[freeVariablesNum - i - 1];
        }
    }

    Closure(Object* pc,
            size_t size,
            int argLength,
            bool isOptionalArg,
            const Object* freeVars,
            int freeVariablesNum,
            int maxStack,
            Object sourceInfo,
            Object* preallocFreeVars)
        : pc(pc)
        , size(size)
        , argLength(argLength)
        , isOptionalArg(isOptionalArg)
        , freeVariables(preallocFreeVars)
        , freeVariablesNum(freeVariablesNum)
        , maxStack(maxStack)
        , sourceInfo(sourceInfo)
        , prev(Object::False)
    {
        for (int i = 0; i < freeVariablesNum; i++) {
            this->freeVariables[i] = freeVars[freeVariablesNum - i - 1];
        }
    }

    ~Closure() = default; // not virtual

    inline Object referFree(fixedint n)
    {
#ifdef DEBUG
        if (n >= freeVariablesNum)
        {
            // todo
            fprintf(stderr, "refer free ");
            exit(-1);
        }
#endif
        MOSH_ASSERT(n < freeVariablesNum);
        return freeVariables[n];
    }

    Object sourceInfoString(VM* theVM);

public:
    Object* pc;
    const size_t size;
    const int argLength;
    bool isOptionalArg;
    Object*  freeVariables;
    const int freeVariablesNum;
    const int maxStack;
    Object sourceInfo;
    Object prev;
};

inline Object Object::makeClosure(Object* pc,
                                  int size,
                                  int argLength,
                                  bool isOptionalArg,
                                  const Object* freeVars,
                                  int freeVariablesNum,
                                  int maxStack,
                                  Object sourceInfo)
{
#ifdef USE_BOEHM_GC
    const size_t nfree = freeVariablesNum > 0 ? static_cast<size_t>(freeVariablesNum) : 0;
    const size_t total = sizeof(HeapObject) + sizeof(Closure) + sizeof(Object) * nfree;
    auto* raw = static_cast<char*>(GC_MALLOC_IGNORE_OFF_PAGE(total));
    auto* fvars = reinterpret_cast<Object*>(raw + sizeof(HeapObject) + sizeof(Closure));
    auto* cl = new (raw + sizeof(HeapObject)) Closure(pc,
                                                      size,
                                                      argLength,
                                                      isOptionalArg,
                                                      freeVars,
                                                      freeVariablesNum,
                                                      maxStack,
                                                      sourceInfo,
                                                      fvars);
    auto* ho = new (raw) HeapObject(HeapObject::Closure, reinterpret_cast<intptr_t>(cl));
    return Object(reinterpret_cast<intptr_t>(ho));
#else
    return Object(reinterpret_cast<intptr_t>(new HeapObject(HeapObject::Closure,
                                                        reinterpret_cast<intptr_t>(new Closure(pc,
                                                                                           size,
                                                                                           argLength,
                                                                                           isOptionalArg,
                                                                                           freeVars,
                                                                                           freeVariablesNum,
                                                                                           maxStack,
                                                                                           sourceInfo)))));
#endif
}

inline Object Object::makeClosure(const Closure* closure)
{
    return Object(reinterpret_cast<intptr_t>(new HeapObject(HeapObject::Closure,
                                                        reinterpret_cast<intptr_t>(closure))));
}

} // namespace scheme

#endif // SCHEME_CLOSURE_H_
