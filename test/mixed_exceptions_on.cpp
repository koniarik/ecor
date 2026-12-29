/// MIT License
///
/// Copyright (c) 2026 koniarik
///
/// Permission is hereby granted, free of charge, to any person obtaining a copy
/// of this software and associated documentation files (the "Software"), to deal
/// in the Software without restriction, including without limitation the rights
/// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
/// copies of the Software, and to permit persons to whom the Software is
/// furnished to do so, subject to the following conditions:
///
/// The above copyright notice and this permission notice shall be included in all
/// copies or substantial portions of the Software.
///
/// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
/// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
/// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
/// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
/// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
/// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
/// SOFTWARE.

#include "ecor/ecor.hpp"
#include "util.hpp"

#include <cstdio>
#include <stdexcept>

ecor::task< int >  plain_int( ecor::task_ctx& ctx );
ecor::task< void > plain_void( ecor::task_ctx& ctx );

static ecor::task< int > throwing_int( ecor::task_ctx& )
{
        throw std::runtime_error( "expected" );
        co_return 2;
}

static ecor::task< void > throwing_void( ecor::task_ctx& )
{
        throw std::runtime_error( "expected" );
        co_return;
}

static ecor::task< int > await_plain( ecor::task_ctx& ctx )
{
        co_await plain_void( ctx );
        co_return co_await plain_int( ctx );
}

enum class outcome
{
        none,
        value,
        unhandled_exception,
        other,
};

struct outcome_recv
{
        using receiver_concept = ecor::receiver_t;

        outcome* out;

        void set_value( auto&&... /*vals*/ ) noexcept
        {
                *out = outcome::value;
        }

        void set_error( ecor::task_error err ) noexcept
        {
                *out = err == ecor::task_error::task_unhandled_exception ?
                           outcome::unhandled_exception :
                           outcome::other;
        }

        void set_stopped() noexcept
        {
                *out = outcome::other;
        }
};

template < typename Task >
static bool completes_with( char const* name, outcome expected, Task ( *make )( ecor::task_ctx& ) )
{
        ecor::nd_mem   mem;
        ecor::task_ctx ctx{ mem };
        outcome        out = outcome::none;
        {
                auto op = make( ctx ).connect( outcome_recv{ &out } );
                op.start();
                ctx.core.run_n( 16 );
        }
        bool const ok = out == expected && mem.live == 0;
        std::printf(
            "%s: %s (outcome %d, live %d)\n",
            name,
            ok ? "ok" : "FAILED",
            static_cast< int >( out ),
            static_cast< int >( mem.live ) );
        return ok;
}

int main()
{
        bool ok = true;
        ok &= completes_with( "plain int", outcome::value, &plain_int );
        ok &= completes_with( "plain void", outcome::value, &plain_void );
        ok &= completes_with( "await plain", outcome::value, &await_plain );
        ok &= completes_with( "throwing int", outcome::unhandled_exception, &throwing_int );
        ok &= completes_with( "throwing void", outcome::unhandled_exception, &throwing_void );
        return ok ? 0 : 1;
}
