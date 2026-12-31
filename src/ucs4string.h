/*
 * ucs4string.h - ucs4string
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

#ifndef SCHEME_UCING_H_
#define SCHEME_UCING_H_

#include <cstring>
#include <cwchar>
#include <ios>
#include <string>
#include <vector>

namespace scheme {

struct ucs4_char_traits {
    using char_type = ucs4char;
    using int_type = int32_t;
    using off_type = std::streamoff;
    using pos_type = std::streampos;
    using state_type = std::mbstate_t;

    static void assign(char_type& c1, const char_type& c2) noexcept {
        c1 = c2;
    }

    static constexpr bool eq(char_type c1, char_type c2) noexcept {
        return c1 == c2;
    }

    static constexpr bool lt(char_type c1, char_type c2) noexcept {
        return c1 < c2;
    }

    static int compare(const char_type* s1, const char_type* s2, size_t n) noexcept {
        for (size_t i = 0; i < n; ++i) {
            if (lt(s1[i], s2[i])) {
                return -1;
            }
            if (lt(s2[i], s1[i])) {
                return 1;
            }
        }
        return 0;
    }

    static size_t length(const char_type* s) noexcept {
        size_t n = 0;
        while (!eq(s[n], char_type(0))) {
            ++n;
        }
        return n;
    }

    static const char_type* find(const char_type* s, size_t n, const char_type& a) noexcept {
        for (size_t i = 0; i < n; ++i) {
            if (eq(s[i], a)) {
                return s + i;
            }
        }
        return nullptr;
    }

    static char_type* move(char_type* s1, const char_type* s2, size_t n) noexcept {
        if (n == 0) {
            return s1;
        }
        return static_cast<char_type*>(std::memmove(s1, s2, n * sizeof(char_type)));
    }

    static char_type* copy(char_type* s1, const char_type* s2, size_t n) noexcept {
        if (n == 0) {
            return s1;
        }
        return static_cast<char_type*>(std::memcpy(s1, s2, n * sizeof(char_type)));
    }

    static char_type* assign(char_type* s, size_t n, char_type a) noexcept {
        for (size_t i = 0; i < n; ++i) {
            s[i] = a;
        }
        return s;
    }

    static constexpr int_type not_eof(int_type c) noexcept {
        return eq_int_type(c, eof()) ? 0 : c;
    }

    static constexpr char_type to_char_type(int_type c) noexcept {
        return static_cast<char_type>(c);
    }

    static constexpr int_type to_int_type(char_type c) noexcept {
        return static_cast<int_type>(c);
    }

    static constexpr bool eq_int_type(int_type c1, int_type c2) noexcept {
        return c1 == c2;
    }

    static constexpr int_type eof() noexcept {
        return -1;
    }
};

#ifdef USE_BOEHM_GC
typedef std::basic_string< ucs4char, ucs4_char_traits, gc_allocator<ucs4char> > ucs4string_base;
//template <class T1>
//class gc_vector : public std::vector<T1, gc_allocator<T1> >, public gc { };

#else
typedef std::basic_string< ucs4char, ucs4_char_traits, std::allocator<ucs4char> > ucs4string_base;
//template <class T1>
//class gc_vector : public std::vector<T1, std::allocator<T1> > {};
#endif


class ucs4string : public ucs4string_base
{
public:
    ucs4string() = default;
    explicit ucs4string(size_t n, ucs4char c = ' ') : ucs4string_base(n, c) {}
    explicit ucs4string(const ucs4char* s) : ucs4string_base(s) {}
    ucs4string(const ucs4char* s, size_t n) : ucs4string_base(s, n) {}
    ucs4string(ucs4string::const_iterator a, ucs4string::const_iterator b) : ucs4string_base(a, b) {}
    char* ascii_c_str() const;
    ucs4string substr(size_t x, size_t size) const;
    void split(ucs4char ch, gc_vector<ucs4string>& v) const;
    ucs4char* strdup();
    bool is_ascii() const;
    static ucs4string from_c_str(const char* s, size_t size);
    static ucs4string from_c_str(const char* s);
    // see R6RS 11.11 Characters
    static bool isValidScalar(fixedint ch)
    {
        return (0 <= ch && ch <= 0xD7FF) || (0xE000 <= ch && ch <= 0x10FFFF);
    }
};

} // namespace scheme

#endif // SCHEME_UCING_H_
