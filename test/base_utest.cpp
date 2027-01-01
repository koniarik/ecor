
/// MIT License
///
/// Copyright (c) 2025-2027 koniarik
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
#include <array>
#include <bit>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iostream>
#include <memory>
#include <mutex>
#include <semaphore>
#include <sstream>
#include <stdexcept>
#include <stop_token>
#include <string>
#include <thread>

#define DOCTEST_CONFIG_IMPLEMENT_WITH_MAIN

#include "./util.hpp"
#include "doctest.h"
#include "ecor/ecor.hpp"

#include <algorithm>
#include <deque>
#include <limits>
#include <list>
#include <map>
#include <numeric>
#include <random>
#include <set>
#include <variant>
#include <vector>

namespace ecor
{

using namespace std::chrono_literals;

struct err
{
};

static task< void > idle_waiting_task( task_ctx&, ll_source< unit, set_value_t() >& src )
{
        co_await src.schedule();
}

TEST_CASE( "task_core - idle() is false while a task is ready to run" )
{
        nd_mem                           mem;
        task_ctx                         ctx{ mem };
        ll_source< unit, set_value_t() > src;
        CHECK( ctx.core.idle() );

        auto op = idle_waiting_task( ctx, src ).connect( _dummy_receiver{} );
        op.start();
        CHECK( !ctx.core.idle() );
        ctx.core.run_n( 1 );  // waits for the source
        CHECK( ctx.core.idle() );

        src.query_next()->set_value();
        CHECK( !ctx.core.idle() );
        ctx.core.run_n( 1 );  // ends
        CHECK( ctx.core.idle() );
}

TEST_CASE( "unique_span - basic operations" )
{
        int deleted_count = 0;
        struct track_deleter
        {
                int* count_ptr;
                void operator()( int* p ) noexcept
                {
                        if ( p ) {
                                delete[] p;
                                ( *count_ptr )++;
                        }
                }
        };

        SUBCASE( "construct and delete" )
        {
                int* buf = new int[5]{ 1, 2, 3, 4, 5 };
                {
                        unique_span< int, std::dynamic_extent, track_deleter > sp(
                            buf, 5, track_deleter{ &deleted_count } );
                        CHECK( sp.size() == 5 );
                        CHECK( sp[0] == 1 );
                        CHECK( sp[4] == 5 );
                }
                CHECK( deleted_count == 1 );
        }

        SUBCASE( "move construct" )
        {
                int* buf = new int[3]{ 10, 20, 30 };
                {
                        unique_span< int, std::dynamic_extent, track_deleter > sp1(
                            buf, 3, track_deleter{ &deleted_count } );
                        unique_span< int, std::dynamic_extent, track_deleter > sp2(
                            std::move( sp1 ) );

                        CHECK( sp1.data() == nullptr );
                        CHECK( sp1.size() == 0 );

                        CHECK( sp2.size() == 3 );
                        CHECK( sp2[1] == 20 );
                }
                CHECK( deleted_count == 1 );
        }

        SUBCASE( "move assign" )
        {
                int* buf1 = new int[2]{ 1, 2 };
                int* buf2 = new int[2]{ 3, 4 };
                {
                        unique_span< int, std::dynamic_extent, track_deleter > sp1(
                            buf1, 2, track_deleter{ &deleted_count } );
                        unique_span< int, std::dynamic_extent, track_deleter > sp2(
                            buf2, 2, track_deleter{ &deleted_count } );

                        sp2 = std::move( sp1 );

                        // buf2 should be deleted here due to assignment
                        CHECK( deleted_count == 1 );

                        CHECK( sp1.data() == nullptr );
                        CHECK( sp1.size() == 0 );

                        CHECK( sp2.size() == 2 );
                        CHECK( sp2[0] == 1 );
                }
                // buf1 deleted here on scope exit
                CHECK( deleted_count == 2 );
        }

        SUBCASE( "release" )
        {
                int*             buf = new int[2]{ 42, 84 };
                std::span< int > leaked_span;
                {
                        unique_span< int, std::dynamic_extent, track_deleter > sp1(
                            buf, 2, track_deleter{ &deleted_count } );
                        leaked_span = sp1.release();

                        CHECK( sp1.data() == nullptr );
                        CHECK( sp1.size() == 0 );
                        CHECK( leaked_span.size() == 2 );
                        CHECK( leaked_span[0] == 42 );
                }
                CHECK( deleted_count == 0 );
                delete[] leaked_span.data();  // manual cleanup
        }
}

TEST_CASE( "circular_buffer_allocator - std::allocator requirements" )
{
        using index_t = uint16_t;
        uint8_t                           buffer[1024 * 16];
        circular_buffer_memory< index_t > mem( buffer );
        using alloc_int_t = circular_buffer_allocator< int, index_t, noop_base >;
        alloc_int_t alloc( mem );

        SUBCASE( "basic allocation/deallocation" )
        {
                int* ptr = alloc.allocate( 5 );
                CHECK( ptr != nullptr );

                // Write some values to ensure memory is usable
                for ( int i = 0; i < 5; ++i )
                        ptr[i] = i * 10;
                CHECK( ptr[4] == 40 );

                alloc.deallocate( ptr, 5 );
        }

        SUBCASE( "std::vector usage" )
        {
                std::vector< int, alloc_int_t > vec( alloc );

                for ( int i = 0; i < 100; ++i )
                        vec.push_back( i );

                CHECK( vec.size() == 100 );
                CHECK( vec[50] == 50 );
                CHECK( vec[99] == 99 );

                // Trigger a reallocation explicitly via reserve to test rebind and movement
                vec.reserve( 200 );
                CHECK( vec.capacity() >= 200 );
                CHECK( vec[99] == 99 );
        }

        SUBCASE( "std::list usage (tests rebind)" )
        {
                std::list< int, alloc_int_t > lst( alloc );

                for ( int i = 0; i < 50; ++i )
                        lst.push_back( i );

                CHECK( lst.size() == 50 );
                CHECK( lst.front() == 0 );
                CHECK( lst.back() == 49 );
        }

        SUBCASE( "allocator equality" )
        {
                alloc_int_t alloc_copy( alloc );
                CHECK( alloc == alloc_copy );
                CHECK( !( alloc != alloc_copy ) );

                uint8_t                           other_buffer[1024];
                circular_buffer_memory< index_t > other_mem( other_buffer );
                alloc_int_t                       other_alloc( other_mem );

                CHECK( alloc != other_alloc );
                CHECK( !( alloc == other_alloc ) );
        }

        SUBCASE( "allocate(0) behavior" )
        {
                int* ptr = alloc.allocate( 0 );
                CHECK( ptr == nullptr );
        }
}

static void test_simple_ll_source( task_ctx& ctx, auto& es, auto& val )
{
        int value = 42;
        broadcast( es, [&]( auto& e ) {
                e.set_value( value );
        } );
        ctx.core.run_n( 10 );
        CHECK( value == val );

        value = 666;
        broadcast( es, [&]( auto& e ) {
                e.set_value( value );
        } );
        ctx.core.run_n( 10 );
        CHECK( value == val );
}


static ecor::task< void > dyn_mem_f( task_ctx&, auto& es, int& y )
{
        for ( ;; ) {
                int const x = co_await es.schedule();
                y           = x;
        }
};

TEST_CASE( "dyn_memory_base" )
{
        nd_mem                                                           mem;
        task_ctx                                                         ctx{ mem };
        ll_source< unit, set_value_t( int ), set_error_t( task_error ) > es;
        int                                                              y = -1;


        auto h = dyn_mem_f( ctx, es, y ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_n( 10 );
        test_simple_ll_source( ctx, es, y );
}


static ecor::task< void > void_error_f( task_ctx&, auto& es, int& y )
{
        for ( ;; ) {
                int const x = co_await es.schedule();
                y           = x;
        }
};

TEST_CASE( "void error" )
{
        nd_mem                                mem;
        task_ctx                              ctx{ mem };
        ll_source< unit, set_value_t( int ) > es;
        int                                   y = -1;

        auto h = void_error_f( ctx, es, y ).connect( _dummy_receiver{} );
        h.start();

        ctx.core.run_n( 10 );
        test_simple_ll_source( ctx, es, y );
}

TEST_CASE( "op" )
{
        nd_mem                                mem;
        task_ctx                              ctx{ mem };
        ll_source< unit, set_value_t( int ) > es;
        int                                   y = -1;

        struct
        {
                using receiver_concept = ecor::receiver_t;
                int& y;
                void set_value( int v )
                {
                        y = v;
                }
        } const receiver{ .y = y };

        auto s  = es.schedule();
        auto op = s.connect( receiver );
        op.start();

        ctx.core.run_once();
        int value = 42;
        broadcast( es, [&]( auto& e ) {
                e.set_value( value );
        } );
        CHECK( value == y );
}

namespace
{
        ecor::task< void >
        rec_task( task_ctx& ctx, ll_source< unit, set_value_t( int ) >& es, int& y )
        {
                for ( ;; ) {
                        int const x = co_await es.schedule();
                        y           = x;
                        auto h      = rec_task( ctx, es, y );
                        co_await std::move( h );  // XXX: is the move a bright idea?
                }
        }
}  // namespace

TEST_CASE( "recursive" )
{
        nd_mem                                mem;
        task_ctx                              ctx{ mem };
        ll_source< unit, set_value_t( int ) > es;
        int                                   y = -1;

        auto h = rec_task( ctx, es, y ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_n( 10 );
        test_simple_ll_source( ctx, es, y );
}

namespace
{
        ecor::task< void > trans_g( task_ctx& )
        {
                co_return;
        };
        ecor::task< void > trans_f( task_ctx& ctx, auto& es, int& y )
        {
                for ( ;; ) {
                        int const x = co_await es.schedule();
                        y           = x;
                        auto h      = trans_g( ctx );
                        co_await std::move( h );
                }
        };
}  // namespace

TEST_CASE( "transitive noop" )
{
        nd_mem                                mem;
        task_ctx                              ctx{ mem };
        ll_source< unit, set_value_t( int ) > es;
        int                                   y = -1;


        auto h = trans_f( ctx, es, y ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_n( 10 );
        test_simple_ll_source( ctx, es, y );
}

namespace
{
        struct _terror_receiver
        {
                using receiver_concept = ecor::receiver_t;

                task_error& err;

                void set_value()
                {
                }

                void set_error( task_error e )
                {
                        err = e;
                }

                void set_stopped()
                {
                }
        };

        ecor::task< void > terror_c( task_ctx& )
        {
                co_yield with_error( task_error::task_unfinished );
        }

        ecor::task< void >
        terror_b( task_ctx& ctx, ll_source< unit, set_value_t() >& trig, int& b_count )
        {
                co_await trig.schedule();
                ++b_count;
                co_await terror_c( ctx );
                ++b_count;  // should never be reached
        }

        ecor::task< void > terror_a(
            task_ctx&                         ctx,
            ll_source< unit, set_value_t() >& trig,
            int&                              a_count,
            int&                              b_count )
        {
                co_await trig.schedule();
                ++a_count;
                co_await terror_b( ctx, trig, b_count );
                ++a_count;  // should never be reached
        }
}  // namespace

TEST_CASE( "transitive error propagation" )
{
        nd_mem                           mem;
        task_ctx                         ctx{ mem };
        ll_source< unit, set_value_t() > trig;
        int                              a_count = 0;
        int                              b_count = 0;
        task_error                       err     = task_error::none;

        auto h = terror_a( ctx, trig, a_count, b_count ).connect( _terror_receiver{ err } );
        h.start();
        while ( ctx.core.run_once() )
                ;

        // wake A
        broadcast( trig, []( auto& e ) {
                e.set_value();
        } );
        while ( ctx.core.run_once() )
                ;
        CHECK( a_count == 1 );
        CHECK( b_count == 0 );

        // wake B — B runs, increments b_count, then co_awaits C which errors
        broadcast( trig, []( auto& e ) {
                e.set_value();
        } );
        while ( ctx.core.run_once() )
                ;
        CHECK( b_count == 1 );
        CHECK( a_count == 1 );  // A never resumed after B errored
        CHECK( err == task_error::task_unfinished );
}

struct timer
{

        using time_point = uint32_t;

        auto wait_until( time_point tp ) noexcept
        {
                return _es.schedule( tp );
        }

        void tick( time_point now )
        {
                while ( !_es.empty() && _es.front().key <= now ) {
                        auto* e = _es.query_next();
                        e->set_value( e->key );
                }
        }

private:
        seq_source< time_point, unit, set_value_t( time_point ) > _es;
};

static ecor::task< void > timer_f( task_ctx&, timer& tm, uint32_t& cnt )
{
        uint32_t i = 0;
        for ( ;; ) {
                co_await tm.wait_until( i++ );
                ++cnt;
        }
};

TEST_CASE( "timer" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        timer    tm;
        uint32_t cnt = 0;


        auto h = timer_f( ctx, tm, cnt ).connect( _dummy_receiver{} );
        h.start();

        for ( std::size_t i = 0; i <= 42; i++ ) {
                ctx.core.run_once();
                tm.tick( i );
        }
        CHECK( cnt == 42 );
}

static ecor::task< void > timer_complex_f(
    task_ctx&,
    timer&                                          tm,
    std::vector< std::pair< uint32_t, uint32_t > >& execution_log,
    uint32_t&                                       total_executions,
    uint32_t                                        id,
    std::vector< uint32_t >                         times )
{
        for ( auto time : times ) {
                co_await tm.wait_until( time );
                execution_log.emplace_back( id, time );
                ++total_executions;
        }
};

TEST_CASE( "timer_complex_heap" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        timer    tm;

        std::vector< std::pair< uint32_t, uint32_t > > execution_log;
        uint32_t                                       total_executions = 0;

        auto h1 =
            timer_complex_f( ctx, tm, execution_log, total_executions, 1, { 10, 30, 50, 70, 90 } )
                .connect( _dummy_receiver{} );
        h1.start();
        auto h2 =
            timer_complex_f( ctx, tm, execution_log, total_executions, 2, { 5, 25, 45, 65, 85 } )
                .connect( _dummy_receiver{} );
        h2.start();
        auto h3 =
            timer_complex_f( ctx, tm, execution_log, total_executions, 3, { 15, 35, 55, 75, 95 } )
                .connect( _dummy_receiver{} );
        h3.start();
        auto h4 = timer_complex_f(
                      ctx,
                      tm,
                      execution_log,
                      total_executions,
                      4,
                      { 12, 18, 22, 28, 32, 38, 42, 48, 52, 58 } )
                      .connect( _dummy_receiver{} );
        h4.start();

        for ( uint32_t current_time = 0; current_time <= 100; ++current_time ) {
                tm.tick( current_time );

                ctx.core.run_once();
        }

        CHECK( total_executions == 25 );

        // Verify execution happened in correct time order
        for ( size_t i = 1; i < execution_log.size(); ++i )
                CHECK( execution_log[i].second >= execution_log[i - 1].second );

        // Verify specific execution order for some key times
        std::map< uint32_t, std::vector< uint32_t > > executions_by_time;
        for ( auto& [coroutine_id, time] : execution_log )
                executions_by_time[time].push_back( coroutine_id );

        // Check some specific timing constraints
        CHECK( executions_by_time[5] == std::vector< uint32_t >{ 2 } );
        CHECK( executions_by_time[10] == std::vector< uint32_t >{ 1 } );
        CHECK( executions_by_time[12] == std::vector< uint32_t >{ 4 } );
        CHECK( executions_by_time[15] == std::vector< uint32_t >{ 3 } );

        // Verify overlapping times are handled correctly
        CHECK( executions_by_time[25] == std::vector< uint32_t >{ 2 } );
        CHECK( executions_by_time[28] == std::vector< uint32_t >{ 4 } );
        CHECK( executions_by_time[30] == std::vector< uint32_t >{ 1 } );
}

static ecor::task< void > test_or_f( task_ctx&, auto& es1, auto& es2, int& result, bool& completed )
{
        result    = co_await ( es1.schedule() || es2.schedule() );
        completed = true;
};

static ecor::task< void > test_mixed_or_f(
    task_ctx&,
    auto&                             es_int,
    auto&                             es_string,
    std::variant< int, std::string >& result,
    bool&                             completed )
{
        result    = co_await as_variant( es_int.schedule() || es_string.schedule() );
        completed = true;
};

static ecor::task< void >
test_seq_or_f( task_ctx&, auto& seq1, auto& seq2, uint32_t& result, bool& completed )
{
        result    = co_await ( seq1.schedule( 10 ) || seq2.schedule( 5 ) );
        completed = true;
};

// These sources cannot stop, so every operand fires before the result arrives.
TEST_CASE( "operator||" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        {
                ll_source< unit, set_value_t( int ) > es1;
                ll_source< unit, set_value_t( int ) > es2;
                int                                   result    = -1;
                bool                                  completed = false;


                auto h = test_or_f( ctx, es1, es2, result, completed ).connect( _dummy_receiver{} );
                h.start();
                ctx.core.run_once();  // Initialize coroutine

                CHECK( !completed );

                broadcast( es1, []( auto& e ) {
                        e.set_value( 42 );
                } );
                ctx.core.run_once();
                CHECK( !completed );

                broadcast( es2, []( auto& e ) {
                        e.set_value( 99 );
                } );
                ctx.core.run_once();

                CHECK( completed );
                CHECK( result == 42 );
        }

        {
                ll_source< unit, set_value_t( int ) > es1;
                ll_source< unit, set_value_t( int ) > es2;
                int                                   result    = -1;
                bool                                  completed = false;


                auto h = test_or_f( ctx, es1, es2, result, completed ).connect( _dummy_receiver{} );
                h.start();
                ctx.core.run_once();  // Initialize coroutine

                CHECK( !completed );

                // Second event source fires first
                broadcast( es2, []( auto& e ) {
                        e.set_value( 123 );
                } );
                broadcast( es1, []( auto& e ) {
                        e.set_value( 7 );
                } );
                ctx.core.run_once();

                CHECK( completed );
                CHECK( result == 123 );
        }

        {
                ll_source< unit, set_value_t( int ) >         es_int;
                ll_source< unit, set_value_t( std::string ) > es_string;
                std::variant< int, std::string >              result;
                bool                                          completed = false;


                auto h = test_mixed_or_f( ctx, es_int, es_string, result, completed )
                             .connect( _dummy_receiver{} );
                h.start();
                ctx.core.run_once();  // Initialize coroutine

                CHECK( !completed );

                // String event fires first
                broadcast( es_string, []( auto& e ) {
                        e.set_value( std::string( "hello" ) );
                } );
                broadcast( es_int, []( auto& e ) {
                        e.set_value( 1 );
                } );
                ctx.core.run_once();

                CHECK( completed );
                CHECK( std::holds_alternative< std::string >( result ) );
                CHECK( std::get< std::string >( result ) == "hello" );
        }

        {
                seq_source< uint32_t, unit, set_value_t( uint32_t ) > seq1;
                seq_source< uint32_t, unit, set_value_t( uint32_t ) > seq2;
                uint32_t                                              result    = 0;
                bool                                                  completed = false;


                auto h = test_seq_or_f( ctx, seq1, seq2, result, completed )
                             .connect( _dummy_receiver{} );
                h.start();
                ctx.core.run_once();  // Initialize coroutine

                CHECK( !completed );

                // Process time 5 - seq2 wins, then time 10
                for ( auto* seq : { &seq2, &seq1 } )
                        while ( auto* e = seq->query_next() )
                                e->set_value( e->key );
                ctx.core.run_once();

                CHECK( completed );
                CHECK( result == 5 );
        }
}

using or_source_t = ll_source< unit, set_value_t( int ) >;

static ecor::task< void >
test_or_chain_f( task_ctx&, std::array< or_source_t, 4 >& es, int& result, bool& completed )
{
        result = co_await (
            es[0].schedule() || es[1].schedule() || es[2].schedule() || es[3].schedule() );
        completed = true;
}

TEST_CASE( "operator|| - a chain is one operation over all of its senders" )
{
        using s_t = or_source_t::sender_type;
        static_assert(
            std::same_as<
                decltype( std::declval< s_t >() || std::declval< s_t >() || std::declval< s_t >() || std::declval< s_t >() ),
                _when_any_sender< s_t, s_t, s_t, s_t > > );

        nd_mem                       mem;
        task_ctx                     ctx{ mem };
        std::array< or_source_t, 4 > es;
        int                          result    = -1;
        bool                         completed = false;

        auto h = test_or_chain_f( ctx, es, result, completed ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_once();
        for ( auto& e : es )
                CHECK( !e.empty() );

        broadcast( es[2], []( auto& e ) {
                e.set_value( 2 );
        } );
        ctx.core.run_once();
        CHECK( !completed );

        for ( int i : { 0, 1, 3 } )
                broadcast( es[i], [i]( auto& e ) {
                        e.set_value( i );
                } );
        ctx.core.run_once();
        CHECK( completed );
        CHECK( result == 2 );
}

template < typename A, typename B >
concept or_combinable = requires( A a, B b ) { a || b; };

TEST_CASE( "operator|| - takes senders only" )
{
        static_assert( or_combinable< or_source_t::sender_type, or_source_t::sender_type > );
        static_assert( !or_combinable< unit, bool > );
        static_assert( !or_combinable< unit, or_source_t::sender_type > );
}

namespace
{
        struct _two_absent
        {
                ECOR_NO_UNIQUE_ADDRESS _absent< int > a;
                ECOR_NO_UNIQUE_ADDRESS _absent< double > b;
                int                                      x;
        };

        struct _other_empty
        {
        };

        struct ECOR_EMPTY_BASES _absent_beside_empty_base : _other_empty, _absent< int >
        {
                int x;
        };
}  // namespace

TEST_CASE( "_absent - empty, distinct per type, constructible from anything" )
{
        static_assert( std::is_empty_v< _absent< int > > );
        static_assert( !std::same_as< _absent< int >, _absent< double > > );
        static_assert( std::is_constructible_v< _absent< int >, int, double& > );
        static_assert( std::is_nothrow_constructible_v< _absent< int > > );
        static_assert( std::is_trivially_destructible_v< _absent< std::string > > );
        static_assert( sizeof( _two_absent ) == sizeof( int ) );
        static_assert( sizeof( _absent_beside_empty_base ) == sizeof( int ) );
}

namespace
{
        struct qo_ref_t : _query_object< qo_ref_t >
        {
        };
        struct qo_int_t : _query_object< qo_int_t, std::is_integral >
        {
        };
        struct qo_mutable_t : _query_object< qo_mutable_t >
        {
        };
        struct qo_answers
        {
                std::string name;

                [[nodiscard]] std::string const& query( qo_ref_t /*tag*/ ) const noexcept
                {
                        return name;
                }
                [[nodiscard]] int query( qo_int_t /*tag*/ ) const noexcept
                {
                        return 42;
                }
                [[nodiscard]] int query( qo_mutable_t /*tag*/ ) noexcept
                {
                        return 1;
                }
        };
}  // namespace

TEST_CASE( "_query_object - returns the answer unchanged, callable only where there is one" )
{
        static_assert(
            std::same_as< std::invoke_result_t< qo_ref_t, qo_answers& >, std::string const& > );
        static_assert( std::same_as< std::invoke_result_t< qo_int_t, qo_answers >, int > );
        static_assert( std::is_nothrow_invocable_v< qo_int_t, qo_answers > );
        static_assert( !std::invocable< qo_mutable_t, qo_answers& > );
        static_assert( !std::invocable< qo_int_t, empty_env > );

        qo_answers const o{ "a" };
        CHECK( &qo_ref_t{}( o ) == &o.name );
        CHECK( qo_int_t{}( o ) == 42 );
}

namespace
{
        struct bi_a
        {
        };
        struct bi_b
        {
        };
        struct bi_ab : bi_a, bi_b
        {
        };
        struct bi_a2 : bi_a
        {
        };
        struct bi_private : private bi_a
        {
        };
}  // namespace

namespace
{
        struct ba_command
        {
                virtual void run() = 0;
        };
        struct ba_traced
        {
                virtual void trace()
                {
                }
        };
        struct ba_blink : ba_command
        {
                int pin;
                ~ba_blink()
                {
                }
                void run() override
                {
                }
        };
        struct ba_traced_blink : ba_traced, ba_command
        {
                int  pin;
                void run() override
                {
                }
        };
        struct ba_x
        {
                int x;
        };
        struct ba_y
        {
                int y;
        };
        struct ba_xy : ba_x, ba_y
        {
        };
        struct ba_virtual : virtual ba_traced
        {
                int pin;
        };
        /// Its unary `operator&` must not be what the check takes the address of.
        struct ba_amp : ba_command
        {
                ba_amp* operator&() noexcept
                {
                        return nullptr;
                }
                void run() override
                {
                }
        };
}  // namespace

TEST_CASE( "_base_at_start - whether a base lies at the address of the derived object" )
{
        static_assert( _base_at_start< ba_command, ba_blink > );
        static_assert( !_base_at_start< ba_command, ba_traced_blink > );
        static_assert( _base_at_start< ba_traced, ba_traced_blink > );
        static_assert( _base_at_start< ba_x, ba_xy > );
        static_assert( !_base_at_start< ba_y, ba_xy > );
        static_assert( _base_at_start< ba_blink, ba_blink > );
        static_assert( !_base_at_start< ba_traced, ba_virtual > );
        static_assert( _base_at_start< ba_command, ba_amp > );
}

TEST_CASE( "_base_index - the one type in a pack that a type is or derives from" )
{
        static_assert( _base_index< bi_a, bi_a, bi_b >::value == 0 );
        static_assert( _base_index< bi_a2, bi_b, bi_a >::value == 1 );
        static_assert( _base_index< bi_ab, bi_a, int >::value == 0 );
        static_assert( _base_index< bi_ab, bi_a, bi_b >::value == 2 );
        static_assert( _base_index< bi_private, bi_a >::value == 1 );
        static_assert( _base_index< int, int, bi_a >::value == 2 );
        static_assert( _base_index< bi_a >::value == 0 );
}

TEST_CASE( "_match_index - a type's position in a pack, exactly or by its one base" )
{
        static_assert( _match_index< false, bi_a, bi_a, bi_b > == 0 );
        static_assert( _match_index< false, bi_a2, bi_b, bi_a > == 2 );
        static_assert( _match_index< true, bi_a2, bi_b, bi_a > == 1 );
        static_assert( _match_index< true, bi_a, bi_b, bi_a > == 1 );
        static_assert( _match_index< true, bi_a2 const, bi_b, bi_a > == 2 );
        static_assert( _match_index< true, bi_ab, bi_a, bi_b > == 2 );
        static_assert( _match_index< true, int, bi_a, int > == 1 );
        static_assert( _match_index< true, bi_private, bi_a > == 1 );
}

TEST_CASE( "_none_derived_from_another - no type in a pack derives from another" )
{
        static_assert( _base_count< bi_ab, bi_a, bi_b, int > == 2 );
        static_assert( _base_count< bi_a, bi_a > == 1 );
        static_assert( _base_count< int, int > == 0 );
        static_assert( _none_derived_from_another< bi_a, bi_b, int > );
        static_assert( _none_derived_from_another< bi_private, bi_a > );
        static_assert( _none_derived_from_another<> );
        static_assert( !_none_derived_from_another< bi_a, bi_a2 > );
        static_assert( !_none_derived_from_another< bi_a2, bi_b, bi_a > );
        static_assert( !_none_derived_from_another< bi_b, bi_ab > );
}

template < typename... Ts >
struct ut_list
{
};

TEST_CASE( "_unique_into_t - drops every type after its first occurrence" )
{
        static_assert( std::same_as< _unique_into_t< ut_list >, ut_list<> > );
        static_assert( std::same_as< _unique_into_t< ut_list, int >, ut_list< int > > );
        static_assert( std::same_as<
                       _unique_into_t< ut_list, int, char, int, long, char >,
                       ut_list< int, char, long > > );
        static_assert( std::same_as<
                       _unique_into_t< std::tuple, int const, int >,
                       std::tuple< int const, int > > );
}

TEST_CASE( "_type_list - size, _type_at_t and _type_list_cat_t" )
{
        static_assert( _type_list<>::size == 0 );
        static_assert( _type_list< int, int, void >::size == 3 );

        using list_t = _type_list< int, char&, void >;
        static_assert( std::same_as< _type_at_t< 0, list_t >, int > );
        static_assert( std::same_as< _type_at_t< 1, list_t >, char& > );
        static_assert( std::same_as< _type_at_t< 2, list_t >, void > );

        static_assert( std::same_as< _type_list_cat_t<>, _type_list<> > );
        static_assert( std::same_as< _type_list_cat_t< _type_list< int > >, _type_list< int > > );
        static_assert(
            std::same_as<
                _type_list_cat_t< _type_list< int, char >, _type_list<>, _type_list< int& > >,
                _type_list< int, char, int& > > );
}

struct ut_category
{
        char  operator()( int&, long& );
        short operator()( int&&, long&& );
        int   operator()( int const&, long const& );
        void  operator()();
};

TEST_CASE( "_apply_result_t - the elements have the value category of the tuple" )
{
        using tuple_t = std::tuple< int, long >;
        static_assert( std::same_as< _apply_result_t< ut_category, tuple_t& >, char > );
        static_assert( std::same_as< _apply_result_t< ut_category, tuple_t >, short > );
        static_assert( std::same_as< _apply_result_t< ut_category, tuple_t const& >, int > );
        static_assert( std::same_as< _apply_result_t< ut_category, std::tuple<> >, void > );
}

TEST_CASE( "_is_sig_of and _set_value_of_t" )
{
        static_assert( _is_sig_of< set_value_t, set_value_t() > );
        static_assert( _is_sig_of< set_value_t, set_value_t( int, char ) > );
        static_assert( !_is_sig_of< set_value_t, set_error_t( int ) > );
        static_assert( !_is_sig_of< set_value_t, set_stopped_t() > );
        static_assert( _is_sig_of< set_error_t, set_error_t( int& ) > );
        static_assert( _is_sig_of< set_stopped_t, set_stopped_t() > );
        static_assert( std::same_as<
                       _set_value_of_t< _type_list<> >,
                       completion_signatures< set_value_t() > > );
        static_assert( std::same_as<
                       _set_value_of_t< _type_list< int, char& > >,
                       completion_signatures< set_value_t( int, char& ) > > );
}

TEST_CASE( "_uint_for_t - the smallest unsigned type that holds a value" )
{
        static_assert( std::same_as< _uint_for_t< 0 >, std::uint8_t > );
        static_assert( std::same_as< _uint_for_t< 255 >, std::uint8_t > );
        static_assert( std::same_as< _uint_for_t< 256 >, std::uint16_t > );
        static_assert( std::same_as< _uint_for_t< 65535 >, std::uint16_t > );
        static_assert( std::same_as< _uint_for_t< 65536 >, std::uint32_t > );
        static_assert( std::same_as< _uint_for_t< 4294967296 >, std::uint64_t > );
}

TEST_CASE( "_stop_token_of_t - the stop token type of an environment" )
{
        static_assert( std::same_as< _stop_token_of_t< empty_env >, never_stop_token > );
        static_assert( std::same_as<
                       _stop_token_of_t< stop_token_env< inplace_stop_token > >,
                       inplace_stop_token > );
        static_assert( std::same_as<
                       _stop_token_of_t< stop_token_env< inplace_stop_token const& > >,
                       inplace_stop_token > );
}

TEST_CASE( "_decay_sigs_t - decays every argument of every signature" )
{
        static_assert( std::same_as<
                       _decay_sigs_t< completion_signatures<
                           set_value_t( int const&, std::string&& ),
                           set_error_t( int& ),
                           set_stopped_t() > >,
                       completion_signatures<
                           set_value_t( int, std::string ),
                           set_error_t( int ),
                           set_stopped_t() > > );
        static_assert(
            std::same_as< _decay_sigs_t< completion_signatures<> >, completion_signatures<> > );
}

TEST_CASE( "_filter_out_t - drops the completions of one tag, keeps the others in order" )
{
        using sigs_t = completion_signatures<
            set_stopped_t(),
            set_value_t( int& ),
            set_error_t( char ),
            set_value_t() >;
        static_assert( std::same_as<
                       _filter_out_t< set_value_t, sigs_t >,
                       completion_signatures< set_stopped_t(), set_error_t( char ) > > );
        static_assert(
            std::same_as<
                _filter_out_t< set_stopped_t, sigs_t >,
                completion_signatures< set_value_t( int& ), set_error_t( char ), set_value_t() > > );
        static_assert( std::same_as<
                       _filter_out_t< set_error_t, completion_signatures< set_error_t( int ) > >,
                       completion_signatures<> > );
}

TEST_CASE( "_decayed_args_of_t - one tuple per distinct list of decayed arguments" )
{
        using sigs_t = completion_signatures<
            set_value_t( int& ),
            set_error_t( char const& ),
            set_value_t( int, std::string const& ),
            set_value_t( int const& ),
            set_value_t() >;
        static_assert(
            std::same_as<
                _decayed_args_of_t< set_value_t, sigs_t >,
                _type_list< std::tuple< int >, std::tuple< int, std::string >, std::tuple<> > > );
        static_assert( std::same_as<
                       _decayed_args_of_t< set_error_t, sigs_t >,
                       _type_list< std::tuple< char > > > );
        static_assert( std::same_as< _decayed_args_of_t< set_stopped_t, sigs_t >, _type_list<> > );
}

/// Can be moved but not copied, and keeps what it was completed with.
struct rr_recv
{
        using receiver_concept = receiver_t;

        inplace_stop_source*   stop;
        std::unique_ptr< int > owned   = nullptr;
        int*                   ref     = nullptr;
        std::string            error   = "";
        int                    stopped = 0;

        void set_value( std::unique_ptr< int >&& p, int& r )
        {
                owned = std::move( p );
                ref   = &r;
        }

        void set_error( std::string&& e )
        {
                error = std::move( e );
        }

        void set_stopped()
        {
                ++stopped;
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { stop->get_token() };
        }
};

TEST_CASE( "_receiver_ref - completes the receiver it points at, and has its environment" )
{
        using ref_t = _receiver_ref< rr_recv >;
        static_assert( receiver< ref_t > );
        static_assert( std::is_trivially_copyable_v< ref_t > );
        static_assert( std::same_as< env_type< ref_t >, env_type< rr_recv > > );

        inplace_stop_source stop;
        rr_recv             recv{ .stop = &stop };
        ref_t               ref{ &recv };

        int  x = 1;
        auto p = std::make_unique< int >( 42 );
        ref.set_value( std::move( p ), x );
        CHECK( p == nullptr );
        REQUIRE( recv.owned != nullptr );
        CHECK( *recv.owned == 42 );
        CHECK( recv.ref == &x );

        ref.set_error( std::string{ "failed" } );
        CHECK( recv.error == "failed" );

        CHECK( recv.stopped == 0 );
        ref.set_stopped();
        CHECK( recv.stopped == 1 );

        auto const token = get_stop_token( ecor::get_env( ref ) );
        CHECK( !token.stop_requested() );
        stop.request_stop();
        CHECK( token.stop_requested() );
}

using wa_source_t =
    ll_source< unit, set_value_t( int ), set_error_t( int ), set_stopped_t(), get_stopped_t() >;

struct wa_log
{
        int values = 0;
        int value  = -1;
        int errors = 0;
        int error  = -1;
        int stops  = 0;

        [[nodiscard]] int calls() const
        {
                return values + errors + stops;
        }
};

struct wa_recv
{
        using receiver_concept = receiver_t;

        wa_log*                    log;
        inplace_stop_source const* stop = nullptr;

        void set_value( int v )
        {
                ++log->values;
                log->value = v;
        }

        void set_error( int e )
        {
                ++log->errors;
                log->error = e;
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { stop ? stop->get_token() : inplace_stop_token{} };
        }
};

TEST_CASE( "when_any - the first value wins, delivered after every operand finished" )
{
        wa_source_t a, b;
        wa_log      log;
        auto        op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_recv{ &log } );
        op.start();

        b.query_next()->set_value( 2 );
        CHECK( log.calls() == 0 );

        CHECK( a.query_next() == nullptr );
        CHECK( a.empty() );
        CHECK( log.values == 1 );
        CHECK( log.value == 2 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - an error wins like a value" )
{
        wa_source_t a, b;
        wa_log      log;
        auto        op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_recv{ &log } );
        op.start();

        b.query_next()->set_error( 7 );
        CHECK( a.query_next() == nullptr );
        CHECK( log.errors == 1 );
        CHECK( log.error == 7 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - a stopped operand wins like a value" )
{
        wa_source_t a, b;
        wa_log      log;
        auto        op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_recv{ &log } );
        op.start();

        b.query_next()->set_stopped();
        CHECK( a.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - a value after the first completion is dropped" )
{
        wa_source_t a, b;
        wa_log      log;
        auto        op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_recv{ &log } );
        op.start();

        b.query_next()->set_value( 2 );
        a.query_next_unchecked()->set_value( 1 );
        CHECK( log.value == 2 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - an error after the first completion is dropped" )
{
        wa_source_t a, b;
        wa_log      log;
        auto        op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_recv{ &log } );
        op.start();

        b.query_next()->set_value( 2 );
        a.query_next_unchecked()->set_error( 5 );
        CHECK( log.value == 2 );
        CHECK( log.errors == 0 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - a stop of the receiver stops every operand" )
{
        wa_source_t         a, b;
        wa_log              log;
        inplace_stop_source stop;
        auto op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_recv{ &log, &stop } );
        op.start();

        stop.request_stop();
        CHECK( log.calls() == 0 );
        CHECK( a.query_next() == nullptr );
        CHECK( log.calls() == 0 );
        CHECK( b.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - a receiver stopped after the first completion completes stopped" )
{
        wa_source_t         a, b;
        wa_log              log;
        inplace_stop_source stop;
        auto op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_recv{ &log, &stop } );
        op.start();

        b.query_next()->set_value( 2 );
        stop.request_stop();
        CHECK( a.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.values == 0 );
        CHECK( log.calls() == 1 );
}

struct wa_ref_token_recv
{
        using receiver_concept = receiver_t;

        wa_log*                   log;
        inplace_stop_token const* token;

        void set_value( int /*v*/ )
        {
                ++log->values;
        }

        void set_error( int /*e*/ )
        {
                ++log->errors;
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] stop_token_env< inplace_stop_token const& > get_env() const noexcept
        {
                return { *token };
        }
};

TEST_CASE( "when_any - a receiver whose stop token query returns a reference" )
{
        wa_source_t         a, b;
        wa_log              log;
        inplace_stop_source stop;
        inplace_stop_token  token = stop.get_token();
        auto                op    = ecor::when_any( a.schedule(), b.schedule() )
                                        .connect( wa_ref_token_recv{ &log, &token } );
        op.start();

        stop.request_stop();
        CHECK( a.query_next() == nullptr );
        CHECK( b.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

struct wa_other_token
{
        inplace_stop_token tok;

        [[nodiscard]] bool stop_requested() const noexcept
        {
                return tok.stop_requested();
        }

        [[nodiscard]] bool stop_possible() const noexcept
        {
                return tok.stop_possible();
        }

        bool operator==( wa_other_token const& ) const = default;

        template < typename F >
        struct callback_type
        {
                template < typename I >
                callback_type( wa_other_token t, I&& init )
                  : cb( t.tok, (I&&) init )
                {
                }

                inplace_stop_callback< F > cb;
        };
};

struct wa_other_token_recv
{
        using receiver_concept = receiver_t;

        wa_log*                    log;
        inplace_stop_source const* stop;

        void set_value( int v )
        {
                ++log->values;
                log->value = v;
        }

        void set_error( int /*e*/ )
        {
                ++log->errors;
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] stop_token_env< wa_other_token > get_env() const noexcept
        {
                return { wa_other_token{ stop->get_token() } };
        }
};

TEST_CASE( "when_any - a receiver whose stop token is of another type" )
{
        {
                wa_source_t         a, b;
                wa_log              log;
                inplace_stop_source stop;
                auto                op = ecor::when_any( a.schedule(), b.schedule() )
                                             .connect( wa_other_token_recv{ &log, &stop } );
                op.start();

                stop.request_stop();
                CHECK( a.query_next() == nullptr );
                CHECK( b.query_next() == nullptr );
                CHECK( log.stops == 1 );
                CHECK( log.calls() == 1 );
        }
        {
                wa_source_t         a, b;
                wa_log              log;
                inplace_stop_source stop;
                auto                op = ecor::when_any( a.schedule(), b.schedule() )
                                             .connect( wa_other_token_recv{ &log, &stop } );
                op.start();

                b.query_next()->set_value( 2 );
                CHECK( a.query_next() == nullptr );
                stop.request_stop();
                CHECK( log.value == 2 );
                CHECK( log.calls() == 1 );
        }
}

TEST_CASE( "when_any - a stop requested before start reaches every operand" )
{
        wa_source_t         a, b;
        wa_log              log;
        inplace_stop_source stop;
        stop.request_stop();
        auto op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_recv{ &log, &stop } );
        op.start();

        CHECK( log.calls() == 0 );
        CHECK( a.query_next() == nullptr );
        CHECK( b.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - an operand that completes inside start() wins" )
{
        wa_source_t a;
        wa_log      log;
        auto        op = ecor::when_any( ecor::just( 1 ), a.schedule() ).connect( wa_recv{ &log } );
        op.start();

        CHECK( log.calls() == 0 );
        CHECK( a.query_next() == nullptr );
        CHECK( log.value == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - the receiver may destroy the operation state in its completion" )
{
        wa_source_t                a, b;
        std::vector< std::string > log;
        op_slot                    slot;
        auto&                      op = slot.emplace_from( [&] {
                return ecor::when_any( a.schedule(), b.schedule() )
                    .connect( self_destroying_recv{ &log, &slot } );
        } );
        op.start();

        b.query_next()->set_value( 2 );
        CHECK( log.empty() );
        CHECK( a.query_next() == nullptr );
        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
}

using wa_task_source_t = ll_source< unit, set_value_t( int ), set_stopped_t(), get_stopped_t() >;

static ecor::task< void >
test_when_any_f( task_ctx&, wa_task_source_t& a, wa_task_source_t& b, int& result, bool& completed )
{
        result    = co_await ecor::when_any( a.schedule(), b.schedule() );
        completed = true;
}

TEST_CASE( "when_any - co_await in a task gives the winner's value" )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        wa_task_source_t a, b;
        int              result    = -1;
        bool             completed = false;

        auto h = test_when_any_f( ctx, a, b, result, completed ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_once();
        CHECK( !a.empty() );
        CHECK( !b.empty() );

        b.query_next()->set_value( 2 );
        CHECK( !completed );
        CHECK( a.query_next() == nullptr );
        ctx.core.run_once();
        CHECK( completed );
        CHECK( result == 2 );
}

TEST_CASE( "when_any - completion signatures, and || builds the same sender" )
{
        using s_t = wa_source_t::sender_type;
        static_assert(
            std::same_as<
                decltype( std::declval< s_t >() || std::declval< s_t >() || std::declval< s_t >() ),
                decltype( ecor::when_any(
                    std::declval< s_t >(), std::declval< s_t >(), std::declval< s_t >() ) ) > );

        using int_src_t = ll_source< unit, set_value_t( int ) >;
        using str_src_t = ll_source< unit, set_value_t( std::string ) >;
        using sender_t  = decltype( ecor::when_any(
            std::declval< int_src_t::sender_type >(), std::declval< str_src_t::sender_type >() ) );
        static_assert( std::same_as<
                       _sender_completions_t< sender_t, empty_env >,
                       completion_signatures< set_value_t( int ), set_value_t( std::string ) > > );
        static_assert( std::same_as<
                       _sender_completions_t< sender_t, stop_token_env< inplace_stop_token > >,
                       completion_signatures<
                           set_value_t( int ),
                           set_value_t( std::string ),
                           set_stopped_t() > > );

        using int_ref_src_t = ll_source< unit, set_value_t( int& ) >;
        using merged_t      = decltype( ecor::when_any(
            std::declval< int_ref_src_t::sender_type >(),
            std::declval< int_src_t::sender_type >() ) );
        static_assert( std::same_as<
                       _sender_completions_t< merged_t, empty_env >,
                       completion_signatures< set_value_t( int ) > > );
}

struct wa_flat
{
        static auto make( auto a, auto b, auto c )
        {
                return a || b || c;
        }
};

struct wa_nested
{
        static auto make( auto a, auto b, auto c )
        {
                return a || ( b || c );
        }
};

// Each event order is one that both forms accept: the nested form tells the outer operands only
// once the inner when_any has completed.
TEST_CASE_TEMPLATE( "when_any - a || (b || c) behaves as a || b || c", Shape, wa_flat, wa_nested )
{
        wa_source_t         a, b, c;
        wa_log              log;
        inplace_stop_source stop;
        auto                op = Shape::make( a.schedule(), b.schedule(), c.schedule() )
                                     .connect( wa_recv{ &log, &stop } );
        op.start();

        SUBCASE( "an outer operand wins" )
        {
                a.query_next()->set_value( 1 );
                CHECK( b.query_next() == nullptr );
                CHECK( log.calls() == 0 );
                CHECK( c.query_next() == nullptr );
                CHECK( log.value == 1 );
        }
        SUBCASE( "an inner operand wins" )
        {
                c.query_next()->set_value( 3 );
                CHECK( b.query_next() == nullptr );
                CHECK( log.calls() == 0 );
                CHECK( a.query_next() == nullptr );
                CHECK( log.value == 3 );
        }
        SUBCASE( "an error wins" )
        {
                b.query_next()->set_error( 7 );
                CHECK( c.query_next() == nullptr );
                CHECK( a.query_next() == nullptr );
                CHECK( log.errors == 1 );
                CHECK( log.error == 7 );
        }
        SUBCASE( "the receiver is stopped" )
        {
                stop.request_stop();
                CHECK( a.query_next() == nullptr );
                CHECK( b.query_next() == nullptr );
                CHECK( log.calls() == 0 );
                CHECK( c.query_next() == nullptr );
                CHECK( log.stops == 1 );
        }
        CHECK( log.calls() == 1 );
}

struct wa_queue_cfg : queue_default_cfg< nd_mem >
{
        static constexpr async_queue_api pop_api                 = async_queue_api::cancellable;
        static constexpr async_queue_api push_api                = async_queue_api::cancellable;
        static constexpr bool            is_closeable            = true;
        static constexpr bool            trivially_copyable_only = false;
};

/// Its `pop_value()` completes stopped inside the stop request, from its stop callback.
using wa_queue_t = async_queue< wa_queue_cfg, int >;

TEST_CASE( "when_any - a loser completes inside the winner's stop request" )
{
        nd_mem      mem;
        wa_queue_t  q{ mem };
        wa_source_t a;
        wa_log      log;
        auto        op = ecor::when_any( a.schedule(), q.pop_value() ).connect( wa_recv{ &log } );
        op.start();

        a.query_next()->set_value( 7 );
        CHECK( log.value == 7 );
        CHECK( log.calls() == 1 );
}

TEST_CASE(
    "when_any - a receiver destroys the operation after a loser completed inside the stop request" )
{
        nd_mem                     mem;
        wa_queue_t                 q{ mem };
        wa_source_t                a;
        std::vector< std::string > log;
        op_slot                    slot;
        auto&                      op = slot.emplace_from( [&] {
                return ecor::when_any( a.schedule(), q.pop_value() )
                    .connect( self_destroying_recv{ &log, &slot } );
        } );
        op.start();

        a.query_next()->set_value( 7 );
        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "when_any - every operand completes inside the receiver's stop, which destroys it" )
{
        nd_mem                     mem;
        wa_queue_t                 q1{ mem }, q2{ mem };
        std::vector< std::string > log;
        op_slot                    slot;
        inplace_stop_source        stop;
        auto&                      op = slot.emplace_from( [&] {
                return ecor::when_any( q1.pop_value(), q2.pop_value() )
                    .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
        } );
        op.start();

        stop.request_stop();
        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "when_any - one operand, stopped by the receiver" )
{
        nd_mem              mem;
        wa_queue_t          q{ mem };
        wa_log              log;
        inplace_stop_source stop;
        auto                op = ecor::when_any( q.pop_value() ).connect( wa_recv{ &log, &stop } );
        op.start();

        stop.request_stop();
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - a nested when_any completes inside the outer's stop request" )
{
        nd_mem                     mem;
        wa_queue_t                 q1{ mem }, q2{ mem };
        wa_source_t                a;
        std::vector< std::string > log;
        op_slot                    slot;
        auto&                      op = slot.emplace_from( [&] {
                return ecor::when_any(
                           a.schedule(), ecor::when_any( q1.pop_value(), q2.pop_value() ) )
                    .connect( self_destroying_recv{ &log, &slot } );
        } );
        op.start();

        a.query_next()->set_value( 1 );
        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "when_any - a nested when_any stopped by the receiver, which destroys it" )
{
        nd_mem                     mem;
        wa_queue_t                 q1{ mem }, q2{ mem };
        std::vector< std::string > log;
        op_slot                    slot;
        inplace_stop_source        stop;
        auto&                      op = slot.emplace_from( [&] {
                return ecor::when_any( q1.pop_value(), ecor::when_any( q2.pop_value() ) )
                    .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
        } );
        op.start();

        stop.request_stop();
        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK( slot.untouched() );
}

struct wa_counted
{
        static inline int alive = 0;

        int v;

        explicit wa_counted( int v )
          : v( v )
        {
                ++alive;
        }

        wa_counted( wa_counted const& o )
          : v( o.v )
        {
                ++alive;
        }

        wa_counted( wa_counted&& o ) noexcept
          : v( o.v )
        {
                ++alive;
        }

        ~wa_counted()
        {
                --alive;
        }
};

using wa_counted_source_t =
    ll_source< unit, set_value_t( wa_counted ), set_stopped_t(), get_stopped_t() >;

struct wa_counted_recv
{
        using receiver_concept = receiver_t;

        int* delivered;

        void set_value( wa_counted c )
        {
                *delivered = c.v;
        }

        void set_stopped()
        {
                *delivered = -2;
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

TEST_CASE( "when_any - a stored result is destroyed with the operation, delivered or not" )
{
        wa_counted_source_t a, b;
        int                 delivered = -1;

        SUBCASE( "undelivered" )
        {
                {
                        auto op = ecor::when_any( a.schedule(), b.schedule() )
                                      .connect( wa_counted_recv{ &delivered } );
                        op.start();
                        b.query_next()->set_value( wa_counted{ 5 } );
                        CHECK( wa_counted::alive == 1 );
                        CHECK( !a.empty() );
                }
                CHECK( a.empty() );
                CHECK( delivered == -1 );
        }
        SUBCASE( "delivered" )
        {
                {
                        auto op = ecor::when_any( a.schedule(), b.schedule() )
                                      .connect( wa_counted_recv{ &delivered } );
                        op.start();
                        b.query_next()->set_value( wa_counted{ 5 } );
                        CHECK( a.query_next() == nullptr );
                        CHECK( delivered == 5 );
                        CHECK( wa_counted::alive == 1 );
                }
        }
        CHECK( wa_counted::alive == 0 );
}

using wa_str_source_t = ll_source<
    unit,
    set_value_t( std::string ),
    set_error_t( std::string ),
    set_stopped_t(),
    get_stopped_t() >;

struct wa_str_recv
{
        using receiver_concept = receiver_t;

        std::string* out;

        void set_value( std::string s )
        {
                *out = "value " + s;
        }

        void set_error( std::string s )
        {
                *out = "error " + s;
        }

        void set_stopped()
        {
                *out = "stopped";
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

TEST_CASE( "when_any - a string error wins over a later string value" )
{
        wa_str_source_t a, b;
        std::string     out;
        auto op = ecor::when_any( a.schedule(), b.schedule() ).connect( wa_str_recv{ &out } );
        op.start();

        b.query_next()->set_error( std::string( 64, 'e' ) );
        a.query_next_unchecked()->set_value( std::string( 64, 'v' ) );
        CHECK( out == "error " + std::string( 64, 'e' ) );
}

/// The receiver of a task, whose environment carries `parent`'s stop token.
struct wa_parent_recv
{
        using receiver_concept = receiver_t;

        inplace_stop_source* parent;

        void set_value() noexcept
        {
        }

        void set_error( auto&& /*e*/ ) noexcept
        {
        }

        void set_stopped() noexcept
        {
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { parent->get_token() };
        }
};

static ecor::task< void, _owning_cfg > test_when_any_owning_f(
    task_ctx&,
    wa_task_source_t& a,
    wa_task_source_t& b,
    int&              result,
    bool&             completed )
{
        result    = co_await ecor::when_any( a.schedule(), b.schedule() );
        completed = true;
}

TEST_CASE( "when_any - a task destroyed while it awaits when_any leaves nothing registered" )
{
        nd_mem              mem;
        task_ctx            ctx{ mem };
        wa_task_source_t    a, b;
        int                 result    = -1;
        bool                completed = false;
        inplace_stop_source parent;

        SUBCASE( "default configuration" )
        {
                auto h = test_when_any_f( ctx, a, b, result, completed )
                             .connect( wa_parent_recv{ &parent } );
                h.start();
                ctx.core.run_once();
                CHECK( !a.empty() );
                CHECK( !b.empty() );
        }
        SUBCASE( "promise_owns_operations" )
        {
                auto h = test_when_any_owning_f( ctx, a, b, result, completed )
                             .connect( wa_parent_recv{ &parent } );
                h.start();
                ctx.core.run_once();
                CHECK( !a.empty() );
                CHECK( !b.empty() );
        }
        CHECK( a.empty() );
        CHECK( b.empty() );
        parent.request_stop();
        CHECK( !completed );
}

TEST_CASE( "when_any - a stop of the task's parent completes the task stopped" )
{
        nd_mem              mem;
        task_ctx            ctx{ mem };
        wa_task_source_t    a, b;
        int                 result    = -1;
        bool                completed = false;
        inplace_stop_source parent;
        auto                h =
            test_when_any_f( ctx, a, b, result, completed ).connect( wa_parent_recv{ &parent } );
        h.start();
        ctx.core.run_once();

        parent.request_stop();
        CHECK( a.query_next() == nullptr );
        CHECK( b.query_next() == nullptr );
        ctx.core.run_once();
        CHECK( !completed );
        CHECK( result == -1 );
}

/// Completes with `v`, then requests a stop on `stop`, both inside `start()`.
struct wa_value_then_stop
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t( int ) >;

        inplace_stop_source* stop;
        int                  v;

        template < receiver R >
        struct op
        {
                using operation_state_concept = operation_state_t;

                inplace_stop_source* stop;
                int                  v;
                R                    r;

                void start()
                {
                        auto* s = stop;
                        r.set_value( v );
                        s->request_stop();
                }
        };

        template < receiver R >
        op< R > connect( R r )
        {
                return { stop, v, std::move( r ) };
        }
};

/// Requests a stop on `stop`, then completes stopped, both inside `start()`.
struct wa_stop_then_stopped
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_stopped_t() >;

        inplace_stop_source* stop;

        template < receiver R >
        struct op
        {
                using operation_state_concept = operation_state_t;

                inplace_stop_source* stop;
                R                    r;

                void start()
                {
                        stop->request_stop();
                        r.set_stopped();
                }
        };

        template < receiver R >
        op< R > connect( R r )
        {
                return { stop, std::move( r ) };
        }
};

TEST_CASE( "when_any - a receiver stopped inside the winner's completion completes stopped" )
{
        wa_source_t         b;
        wa_log              log;
        inplace_stop_source stop;
        auto                op = ecor::when_any( wa_value_then_stop{ &stop, 4 }, b.schedule() )
                                     .connect( wa_recv{ &log, &stop } );
        op.start();

        CHECK( log.calls() == 0 );
        CHECK( b.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_any - a stop requested during start() before every operand started" )
{
        wa_log              log;
        inplace_stop_source stop;
        auto                op = ecor::when_any( wa_stop_then_stopped{ &stop }, ecor::just( 2 ) )
                                     .connect( wa_recv{ &log, &stop } );
        op.start();

        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE(
    "when_any - every operand completes inside start() under a stop, the receiver destroys it" )
{
        std::vector< std::string > log;
        op_slot                    slot;
        inplace_stop_source        stop;
        stop.request_stop();
        auto& op = slot.emplace_from( [&] {
                return ecor::when_any( ecor::just( 1 ), ecor::just( 2 ) )
                    .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
        } );
        op.start();

        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK( slot.untouched() );
}

struct _shared_suspend_cfg : task_default_cfg
{
        static constexpr bool shared_await_suspend = true;
};

struct _owning_shared_suspend_cfg : task_default_cfg
{
        static constexpr bool promise_owns_operations = true;
        static constexpr bool shared_await_suspend    = true;
};

struct _debug_shared_suspend_cfg : _shared_suspend_cfg
{
        static constexpr bool debug_parent = true;
};

struct _owning_debug_shared_suspend_cfg : _owning_shared_suspend_cfg
{
        static constexpr bool debug_parent = true;
};

struct _undeclared_flag_cfg
{
        using error_signatures = completion_signatures< set_error_t( task_error ) >;
        using trace_type       = task_default_trace;
};

using ss_source_t = ll_source< unit, set_value_t( int ), set_stopped_t() >;

struct ss_recv
{
        using receiver_concept = receiver_t;

        int* values;
        int* errors;
        int* stops;

        void set_value() noexcept
        {
                ++*values;
        }

        void set_error( task_error /*e*/ ) noexcept
        {
                ++*errors;
        }

        void set_stopped() noexcept
        {
                ++*stops;
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

struct ss_int_recv
{
        using receiver_concept = receiver_t;

        int* out;

        void set_value( int v ) noexcept
        {
                *out = v;
        }

        void set_error( task_error /*e*/ ) noexcept
        {
        }

        void set_stopped() noexcept
        {
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

template < typename Cfg >
static task< int, Cfg > ss_child( task_ctx&, int v )
{
        co_return v;
}

template < typename Cfg >
static task< int, Cfg > ss_failing_child( task_ctx& )
{
        co_yield with_error( task_error::task_unfinished );
        co_return 0;
}

template < typename Cfg >
static task< void, Cfg > ss_parent( task_ctx& ctx, ss_source_t& src, int& out )
{
        int const a = co_await src.schedule();
        int const b = co_await ss_child< Cfg >( ctx, 2 );
        out         = a + b;
}

template < typename Cfg >
static task< void, Cfg > ss_parent_of_failing( task_ctx& ctx, int& out )
{
        out = co_await ss_failing_child< Cfg >( ctx );
}

template < typename Cfg >
static task< int, Cfg > ss_int_awaiter( task_ctx&, ss_source_t& src )
{
        co_return co_await src.schedule();
}

template < typename Cfg >
static task< void, Cfg > ss_void_awaiter( task_ctx&, ss_source_t& src, int& out )
{
        out = co_await src.schedule();
}

/// Logs which completion a task delivered.
struct js_log_recv
{
        using receiver_concept = receiver_t;

        std::vector< std::string >* log;
        inplace_stop_source*        parent = nullptr;

        void set_value() noexcept
        {
                log->push_back( "value" );
        }

        void set_error( auto&& /*e*/ ) noexcept
        {
                log->push_back( "error" );
        }

        void set_stopped() noexcept
        {
                log->push_back( "stopped" );
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { parent ? parent->get_token() : inplace_stop_token{} };
        }
};

static task< void > js_awaits_just_stopped( task_ctx&, bool& after )
{
        co_await ecor::just_stopped();
        after = true;
}

TEST_CASE( "just_stopped - completes stopped when started" )
{
        static_assert( std::same_as<
                       _sender_completions_t< _just_stopped const, empty_env >,
                       completion_signatures< set_stopped_t() > > );

        wa_log log;
        SUBCASE( "through the member" )
        {
                auto op = ecor::just_stopped().connect( wa_recv{ &log } );
                op.start();
        }
        SUBCASE( "through connect() on the variable" )
        {
                auto op = ecor::connect( ecor::just_stopped(), wa_recv{ &log } );
                op.start();
        }
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "just_stopped - co_await in a task ends the task stopped" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        std::vector< std::string > log;
        bool                       after = false;

        auto op = js_awaits_just_stopped( ctx, after ).connect( js_log_recv{ &log } );
        op.start();
        while ( ctx.core.run_once() ) {
        }
        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK_FALSE( after );
}

TEST_CASE( "just_stopped - a receiver may destroy the operation in set_stopped" )
{
        std::vector< std::string > log;
        op_slot                    slot;
        auto&                      op = slot.emplace_from( [&] {
                return ecor::just_stopped().connect( self_destroying_recv{ &log, &slot } );
        } );
        op.start();
        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "just_stopped - as a when_any operand, it stops the others" )
{
        wa_source_t a;
        wa_log      log;
        auto op = ecor::when_any( ecor::just_stopped(), a.schedule() ).connect( wa_recv{ &log } );
        op.start();
        CHECK( log.calls() == 0 );
        CHECK( a.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

struct so_log
{
        int                  values = 0;
        std::optional< int > got;
        int                  errors = 0;
        int                  error  = -1;
        int                  stops  = 0;
};

struct so_recv
{
        using receiver_concept = receiver_t;

        so_log*                    log;
        inplace_stop_source const* stop = nullptr;

        void set_value( std::optional< int > v )
        {
                ++log->values;
                log->got = v;
        }

        void set_error( int e )
        {
                ++log->errors;
                log->error = e;
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { stop ? stop->get_token() : inplace_stop_token{} };
        }
};

struct so_ptr_recv
{
        using receiver_concept = receiver_t;

        std::optional< std::unique_ptr< int > >* got;

        void set_value( std::optional< std::unique_ptr< int > > v )
        {
                *got = std::move( v );
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

/// Only for its completion signatures.
struct so_cref_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t( int const& ) >;
};

static task< void > so_awaits( task_ctx&, wa_task_source_t& a, std::optional< int >& r, bool& done )
{
        r    = co_await ( a.schedule() | ecor::stopped_as_optional );
        done = true;
}

static task< void >
so_cleans_up_then_stops( task_ctx&, wa_task_source_t& a, bool& cleaned, bool& after )
{
        auto r  = co_await ( a.schedule() | ecor::stopped_as_optional );
        cleaned = true;
        if ( !r )
                co_await ecor::just_stopped();
        after = true;
}

TEST_CASE( "stopped_as_optional - a value, a stop and an error" )
{
        wa_source_t         a;
        so_log              log;
        inplace_stop_source stop;
        auto op = ( a.schedule() | ecor::stopped_as_optional ).connect( so_recv{ &log, &stop } );
        op.start();

        SUBCASE( "a value becomes an engaged optional" )
        {
                a.query_next()->set_value( 3 );
                CHECK( log.values == 1 );
                CHECK( log.got == 3 );
        }
        SUBCASE( "a stop becomes an empty optional" )
        {
                stop.request_stop();
                CHECK( a.query_next() == nullptr );
                CHECK( log.values == 1 );
                CHECK_FALSE( log.got );
        }
        SUBCASE( "an error passes through" )
        {
                a.query_next()->set_error( 7 );
                CHECK( log.errors == 1 );
                CHECK( log.error == 7 );
                CHECK( log.values == 0 );
        }
        CHECK( log.stops == 0 );
}

TEST_CASE( "stopped_as_optional - completion signatures and size" )
{
        wa_source_t a;
        using s_t = decltype( a.schedule() | ecor::stopped_as_optional );
        static_assert(
            std::same_as<
                _sender_completions_t< s_t, stop_token_env< inplace_stop_token > >,
                completion_signatures< set_value_t( std::optional< int > ), set_error_t( int ) > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( so_cref_sender{} | ecor::stopped_as_optional ),
                           empty_env >,
                       completion_signatures< set_value_t( std::optional< int > ) > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::just( 1 ) | ecor::stopped_as_optional ),
                           empty_env >,
                       completion_signatures< set_value_t( std::optional< int > ) > > );
        static_assert( std::same_as< s_t, decltype( ecor::stopped_as_optional( a.schedule() ) ) > );
        static_assert(
            sizeof( connect_type< s_t, so_recv > ) ==
            sizeof( connect_type< decltype( a.schedule() ), so_recv > ) );
}

TEST_CASE( "stopped_as_optional - a stop inside the stop callback" )
{
        nd_mem              mem;
        wa_queue_t          q{ mem };
        inplace_stop_source stop;

        SUBCASE( "an empty optional at once" )
        {
                so_log log;
                auto   op =
                    ( q.pop_value() | ecor::stopped_as_optional ).connect( so_recv{ &log, &stop } );
                op.start();
                stop.request_stop();
                CHECK( log.values == 1 );
                CHECK_FALSE( log.got );
        }
        SUBCASE( "a receiver that destroys the operation" )
        {
                std::vector< std::string > log;
                op_slot                    slot;
                auto&                      op = slot.emplace_from( [&] {
                        return ( q.pop_value() | ecor::stopped_as_optional )
                            .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
                } );
                op.start();
                stop.request_stop();
                CHECK( log == std::vector< std::string >{ "value" } );
                CHECK( slot.untouched() );
        }
}

TEST_CASE( "stopped_as_optional - a receiver may destroy the operation in its completion" )
{
        wa_source_t                a;
        std::vector< std::string > log;
        op_slot                    slot;
        auto&                      op = slot.emplace_from( [&] {
                return ( a.schedule() | ecor::stopped_as_optional )
                    .connect( self_destroying_recv{ &log, &slot } );
        } );
        op.start();
        SUBCASE( "a value" )
        {
                a.query_next()->set_value( 3 );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "an error" )
        {
                a.query_next()->set_error( 7 );
                CHECK( log == std::vector< std::string >{ "error" } );
        }
        CHECK( slot.untouched() );
}

TEST_CASE( "stopped_as_optional - a move-only value" )
{
        std::optional< std::unique_ptr< int > > got;
        auto op = ( ecor::just( std::make_unique< int >( 2 ) ) | ecor::stopped_as_optional )
                      .connect( so_ptr_recv{ &got } );
        op.start();
        REQUIRE( got );
        REQUIRE( *got );
        CHECK( **got == 2 );
}

TEST_CASE( "stopped_as_optional - in a task, a stop lets the task carry on" )
{
        nd_mem               mem;
        task_ctx             ctx{ mem };
        wa_task_source_t     a;
        inplace_stop_source  parent;
        std::optional< int > r    = 5;
        bool                 done = false;

        auto op = so_awaits( ctx, a, r, done ).connect( wa_parent_recv{ &parent } );
        op.start();
        ctx.core.run_once();
        CHECK( !a.empty() );

        parent.request_stop();
        CHECK( a.query_next() == nullptr );
        CHECK_FALSE( done );
        ctx.core.run_once();
        CHECK( done );
        CHECK_FALSE( r );
}

TEST_CASE( "stopped_as_optional - a task cleans up after a stop, then ends stopped" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        wa_task_source_t           a;
        inplace_stop_source        parent;
        std::vector< std::string > log;
        bool                       cleaned = false;
        bool                       after   = false;

        auto op = so_cleans_up_then_stops( ctx, a, cleaned, after )
                      .connect( js_log_recv{ &log, &parent } );
        op.start();
        ctx.core.run_once();

        SUBCASE( "stopped" )
        {
                parent.request_stop();
                CHECK( a.query_next() == nullptr );
                while ( ctx.core.run_once() ) {
                }
                CHECK( cleaned );
                CHECK_FALSE( after );
                CHECK( log == std::vector< std::string >{ "stopped" } );
        }
        SUBCASE( "a value" )
        {
                a.query_next()->set_value( 1 );
                while ( ctx.core.run_once() ) {
                }
                CHECK( cleaned );
                CHECK( after );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
}

struct wl_log
{
        int         values = 0;
        int         a      = -1;
        int         b      = -1;
        std::string s;
        int         errors = 0;
        int         error  = -1;
        int         stops  = 0;

        [[nodiscard]] int calls() const
        {
                return values + errors + stops;
        }
};

struct wl_recv
{
        using receiver_concept = receiver_t;

        wl_log*                    log;
        inplace_stop_source const* stop = nullptr;

        void set_value( int a, int b )
        {
                ++log->values;
                log->a = a;
                log->b = b;
        }

        void set_error( int e )
        {
                ++log->errors;
                log->error = e;
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { stop ? stop->get_token() : inplace_stop_token{} };
        }
};

/// Without a stop token in its environment.
struct wl_plain_recv
{
        using receiver_concept = receiver_t;

        wl_log* log;

        void set_value( int a, int b )
        {
                ++log->values;
                log->a = a;
                log->b = b;
        }

        void set_error( int e )
        {
                ++log->errors;
                log->error = e;
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

struct wl_other_token_recv
{
        using receiver_concept = receiver_t;

        wl_log*                    log;
        inplace_stop_source const* stop;

        void set_value( int a, int b )
        {
                ++log->values;
                log->a = a;
                log->b = b;
        }

        void set_error( int e )
        {
                ++log->errors;
                log->error = e;
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] stop_token_env< wa_other_token > get_env() const noexcept
        {
                return { wa_other_token{ stop->get_token() } };
        }
};

struct wl_mixed_recv
{
        using receiver_concept = receiver_t;

        wl_log* log;

        void set_value( int a, std::string s )
        {
                ++log->values;
                log->a = a;
                log->s = std::move( s );
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

struct wl_ptr_recv
{
        using receiver_concept = receiver_t;

        std::unique_ptr< int >* p;
        int*                    i;

        void set_value( std::unique_ptr< int > a, int b )
        {
                *p = std::move( a );
                *i = b;
        }

        void set_error( int /*e*/ )
        {
        }

        void set_stopped()
        {
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

struct wl_counted_recv
{
        using receiver_concept = receiver_t;

        int*         delivered;
        std::string* error = nullptr;

        void set_value( wa_counted a, wa_counted b )
        {
                *delivered = a.v + b.v;
        }

        void set_error( std::string const& e )
        {
                if ( error )
                        *error = e;
        }

        void set_stopped()
        {
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

/// Polled without completing stopped entries, so an operand can fail after a stop request.
using wl_plain_source_t =
    ll_source< unit, set_value_t( int ), set_error_t( int ), set_stopped_t() >;
using wl_int_source_t         = ll_source< unit, set_value_t( int ) >;
using wl_str_source_t         = ll_source< unit, set_value_t( std::string ) >;
using wl_counted_err_source_t = ll_source<
    unit,
    set_value_t( wa_counted ),
    set_error_t( std::string ),
    set_stopped_t(),
    get_stopped_t() >;
/// Polled without completing stopped entries, so an operand can deliver a value after a failure.
using wl_counted_plain_source_t =
    ll_source< unit, set_value_t( wa_counted ), set_error_t( std::string ), set_stopped_t() >;
using wl_counted_error_source_t =
    ll_source< unit, set_value_t( int ), set_error_t( wa_counted ), set_stopped_t() >;

struct wl_counted_error_recv
{
        using receiver_concept = receiver_t;

        int* errors;

        void set_value( int /*a*/, int /*b*/ )
        {
        }

        void set_error( wa_counted /*e*/ )
        {
                ++*errors;
        }

        void set_stopped()
        {
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

static task< void >
wl_awaits_both( task_ctx&, wa_task_source_t& a, wa_task_source_t& b, int& x, int& y, bool& done )
{
        auto [l, r] = co_await ecor::when_all( a.schedule(), b.schedule() );
        x           = l;
        y           = r;
        done        = true;
}

static task< int > wl_child( task_ctx&, wa_task_source_t& s )
{
        co_return co_await s.schedule();
}

static task< void > wl_awaits_children(
    task_ctx&         ctx,
    wa_task_source_t& a,
    wa_task_source_t& b,
    int&              x,
    int&              y,
    bool&             done )
{
        auto [l, r] = co_await ecor::when_all( wl_child( ctx, a ), wl_child( ctx, b ) );
        x           = l;
        y           = r;
        done        = true;
}

template < typename Cfg >
static task< void, Cfg > wl_awaits_both_cfg( task_ctx&, wa_task_source_t& a, wa_task_source_t& b )
{
        co_await ecor::when_all( a.schedule(), b.schedule() );
}

TEST_CASE( "when_all - values arrive in operand order once every operand has one" )
{
        wa_source_t a, b;
        wl_log      log;
        auto        op = ecor::when_all( a.schedule(), b.schedule() ).connect( wl_recv{ &log } );
        op.start();

        b.query_next()->set_value( 2 );
        CHECK( log.calls() == 0 );
        a.query_next()->set_value( 1 );
        CHECK( log.values == 1 );
        CHECK( log.a == 1 );
        CHECK( log.b == 2 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_all - operands of different shapes" )
{
        wl_int_source_t i;
        wl_str_source_t s;
        using sender_t = decltype( ecor::when_all( i.schedule(), ecor::just(), s.schedule() ) );
        static_assert( std::same_as<
                       _sender_completions_t< sender_t, empty_env >,
                       completion_signatures< set_value_t( int, std::string ) > > );

        wl_log log;
        auto   op = ecor::when_all( i.schedule(), ecor::just(), s.schedule() )
                        .connect( wl_mixed_recv{ &log } );
        op.start();
        s.query_next()->set_value( std::string( "s" ) );
        CHECK( log.calls() == 0 );
        i.query_next()->set_value( 1 );
        CHECK( log.values == 1 );
        CHECK( log.a == 1 );
        CHECK( log.s == "s" );
}

TEST_CASE( "when_all - an error stops the rest and arrives once they finished" )
{
        wa_source_t a, b;
        wl_log      log;

        SUBCASE( "with a stop token" )
        {
                auto op = ecor::when_all( a.schedule(), b.schedule() ).connect( wl_recv{ &log } );
                op.start();
                b.query_next()->set_error( 7 );
                CHECK( log.calls() == 0 );
                CHECK( a.query_next() == nullptr );
        }
        SUBCASE( "without a stop token" )
        {
                auto op =
                    ecor::when_all( a.schedule(), b.schedule() ).connect( wl_plain_recv{ &log } );
                op.start();
                b.query_next()->set_error( 7 );
                CHECK( log.calls() == 0 );
                CHECK( a.query_next() == nullptr );
        }
        CHECK( log.errors == 1 );
        CHECK( log.error == 7 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_all - the first error wins, also over an earlier stop" )
{
        wl_plain_source_t a, b;
        wl_log            log;
        auto op = ecor::when_all( a.schedule(), b.schedule() ).connect( wl_recv{ &log } );
        op.start();

        SUBCASE( "an error, then an error" )
        {
                b.query_next()->set_error( 7 );
                a.query_next()->set_error( 5 );
                CHECK( log.errors == 1 );
                CHECK( log.error == 7 );
        }
        SUBCASE( "a stop, then an error" )
        {
                b.query_next()->set_stopped();
                a.query_next()->set_error( 5 );
                CHECK( log.errors == 1 );
                CHECK( log.error == 5 );
                CHECK( log.stops == 0 );
        }
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_all - a stopped operand stops the rest" )
{
        wa_source_t a, b;
        wl_log      log;
        auto        op = ecor::when_all( a.schedule(), b.schedule() ).connect( wl_recv{ &log } );
        op.start();
        b.query_next()->set_stopped();
        CHECK( log.calls() == 0 );
        CHECK( a.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_all - a value after a failure is dropped" )
{
        wl_plain_source_t a, b;
        wl_log            log;
        auto op = ecor::when_all( a.schedule(), b.schedule() ).connect( wl_recv{ &log } );
        op.start();
        b.query_next()->set_error( 7 );
        a.query_next()->set_value( 1 );
        CHECK( log.errors == 1 );
        CHECK( log.error == 7 );
        CHECK( log.values == 0 );
}

TEST_CASE( "when_all - a value after a failure is not kept" )
{
        wa_counted::alive = 0;
        wl_counted_plain_source_t a, b;
        int                       delivered = 0;
        std::string               error;
        {
                auto op = ecor::when_all( a.schedule(), b.schedule() )
                              .connect( wl_counted_recv{ &delivered, &error } );
                op.start();
                a.query_next()->set_error( std::string( "e" ) );
                b.query_next()->set_value( wa_counted{ 5 } );
                CHECK( error == "e" );
                CHECK( wa_counted::alive == 0 );
        }
        CHECK( wa_counted::alive == 0 );
        CHECK( delivered == 0 );
}

TEST_CASE( "when_all - the receiver's stop reaches every operand" )
{
        wa_source_t         a, b;
        wl_log              log;
        inplace_stop_source stop;

        SUBCASE( "inplace_stop_token" )
        {
                auto op =
                    ecor::when_all( a.schedule(), b.schedule() ).connect( wl_recv{ &log, &stop } );
                op.start();
                stop.request_stop();
                CHECK( log.calls() == 0 );
                CHECK( a.query_next() == nullptr );
                CHECK( log.calls() == 0 );
                CHECK( b.query_next() == nullptr );
        }
        SUBCASE( "another token type" )
        {
                auto op = ecor::when_all( a.schedule(), b.schedule() )
                              .connect( wl_other_token_recv{ &log, &stop } );
                op.start();
                stop.request_stop();
                CHECK( log.calls() == 0 );
                CHECK( a.query_next() == nullptr );
                CHECK( log.calls() == 0 );
                CHECK( b.query_next() == nullptr );
        }
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_all - values that arrive after the receiver's stop are delivered" )
{
        wl_int_source_t     a, b;
        wl_log              log;
        inplace_stop_source stop;
        using sender_t = decltype( ecor::when_all( a.schedule(), b.schedule() ) );
        static_assert( std::same_as<
                       _sender_completions_t< sender_t, stop_token_env< inplace_stop_token > >,
                       completion_signatures< set_value_t( int, int ) > > );

        auto op = ecor::when_all( a.schedule(), b.schedule() ).connect( wl_recv{ &log, &stop } );
        op.start();
        stop.request_stop();
        a.query_next()->set_value( 1 );
        b.query_next()->set_value( 2 );
        CHECK( log.values == 1 );
        CHECK( log.a == 1 );
        CHECK( log.b == 2 );
        CHECK( log.stops == 0 );
}

TEST_CASE( "when_all - a stop requested before start()" )
{
        wa_source_t         a, b;
        wl_log              log;
        inplace_stop_source stop;
        stop.request_stop();
        auto op = ecor::when_all( a.schedule(), b.schedule() ).connect( wl_recv{ &log, &stop } );
        op.start();
        CHECK( log.calls() == 0 );
        CHECK( a.query_next() == nullptr );
        CHECK( b.query_next() == nullptr );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_all - operands that complete inside start()" )
{
        wl_log log;
        SUBCASE( "all of them" )
        {
                auto op =
                    ecor::when_all( ecor::just( 1 ), ecor::just( 2 ) ).connect( wl_recv{ &log } );
                op.start();
                CHECK( log.values == 1 );
                CHECK( log.a == 1 );
                CHECK( log.b == 2 );
        }
        SUBCASE( "one of them" )
        {
                wa_source_t a;
                auto        op =
                    ecor::when_all( ecor::just( 1 ), a.schedule() ).connect( wl_recv{ &log } );
                op.start();
                CHECK( log.calls() == 0 );
                a.query_next()->set_value( 2 );
                CHECK( log.values == 1 );
                CHECK( log.a == 1 );
                CHECK( log.b == 2 );
        }
}

TEST_CASE( "when_all - an operand completes inside a failing operand's stop request" )
{
        nd_mem      mem;
        wa_queue_t  q{ mem };
        wa_source_t a;

        SUBCASE( "the receiver destroys the operation" )
        {
                std::vector< std::string > log;
                op_slot                    slot;
                auto&                      op = slot.emplace_from( [&] {
                        return ecor::when_all( a.schedule(), q.pop_value() )
                            .connect( self_destroying_recv{ &log, &slot } );
                } );
                op.start();
                a.query_next()->set_error( 7 );
                CHECK( log == std::vector< std::string >{ "error" } );
                CHECK( slot.untouched() );
        }
        SUBCASE( "the error arrives" )
        {
                wl_log log;
                auto op = ecor::when_all( a.schedule(), q.pop_value() ).connect( wl_recv{ &log } );
                op.start();
                a.query_next()->set_error( 7 );
                CHECK( log.errors == 1 );
                CHECK( log.error == 7 );
        }
}

TEST_CASE( "when_all - a receiver may destroy the operation in its completion" )
{
        nd_mem                     mem;
        std::vector< std::string > log;
        op_slot                    slot;

        SUBCASE( "every operand completes inside the receiver's stop" )
        {
                wa_queue_t          q1{ mem }, q2{ mem };
                inplace_stop_source stop;
                auto&               op = slot.emplace_from( [&] {
                        return ecor::when_all( q1.pop_value(), q2.pop_value() )
                            .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
                } );
                op.start();
                stop.request_stop();
                CHECK( log == std::vector< std::string >{ "stopped" } );
        }
        SUBCASE( "the values" )
        {
                wa_source_t a, b;
                auto&       op = slot.emplace_from( [&] {
                        return ecor::when_all( a.schedule(), b.schedule() )
                            .connect( self_destroying_recv{ &log, &slot } );
                } );
                op.start();
                b.query_next()->set_value( 2 );
                a.query_next()->set_value( 1 );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "every operand completes inside start()" )
        {
                auto& op = slot.emplace_from( [&] {
                        return ecor::when_all( ecor::just( 1 ), ecor::just( 2 ) )
                            .connect( self_destroying_recv{ &log, &slot } );
                } );
                op.start();
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "an error stored on the heap, delivered by the last operand" )
        {
                wl_counted_plain_source_t a, b;
                auto&                     op = slot.emplace_from( [&] {
                        return ecor::when_all( a.schedule(), b.schedule() )
                            .connect( self_destroying_recv{ &log, &slot } );
                } );
                op.start();
                a.query_next()->set_error( std::string( 64, 'e' ) );
                b.query_next()->set_value( wa_counted{ 1 } );
                CHECK( log == std::vector< std::string >{ "error" } );
        }
        CHECK( slot.untouched() );
}

TEST_CASE( "when_all - nested in when_any" )
{
        nd_mem                     mem;
        wa_queue_t                 q1{ mem }, q2{ mem };
        wa_source_t                a;
        std::vector< std::string > log;
        op_slot                    slot;
        inplace_stop_source        stop;
        auto&                      op = slot.emplace_from( [&] {
                return ecor::when_any(
                           ecor::when_all( q1.pop_value(), q2.pop_value() ), a.schedule() )
                    .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
        } );
        op.start();

        SUBCASE( "the other operand wins" )
        {
                a.query_next()->set_value( 1 );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "the receiver's stop" )
        {
                stop.request_stop();
                CHECK( a.query_next() == nullptr );
                CHECK( log == std::vector< std::string >{ "stopped" } );
        }
        CHECK( slot.untouched() );
}

TEST_CASE( "when_all - a stop requested during start() before every operand started" )
{
        inplace_stop_source stop;
        wl_log              log;
        auto                op = ecor::when_all( wa_stop_then_stopped{ &stop }, ecor::just( 2 ) )
                                     .connect( wl_recv{ &log } );
        op.start();
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "when_all - stored values and errors are destroyed with the operation" )
{
        wa_counted::alive = 0;
        SUBCASE( "a value never delivered" )
        {
                wa_counted_source_t a, b;
                int                 delivered = 0;
                {
                        auto op = ecor::when_all( a.schedule(), b.schedule() )
                                      .connect( wl_counted_recv{ &delivered } );
                        op.start();
                        b.query_next()->set_value( wa_counted{ 5 } );
                        CHECK( wa_counted::alive == 1 );
                }
                CHECK( wa_counted::alive == 0 );
                CHECK( a.empty() );
                CHECK( delivered == 0 );
        }
        SUBCASE( "delivered values" )
        {
                wa_counted_source_t a, b;
                int                 delivered = 0;
                {
                        auto op = ecor::when_all( a.schedule(), b.schedule() )
                                      .connect( wl_counted_recv{ &delivered } );
                        op.start();
                        b.query_next()->set_value( wa_counted{ 5 } );
                        a.query_next()->set_value( wa_counted{ 3 } );
                        CHECK( delivered == 8 );
                }
                CHECK( wa_counted::alive == 0 );
        }
        SUBCASE( "an error that allocates, over a pending value" )
        {
                wl_counted_err_source_t a, b;
                int                     delivered = 0;
                {
                        auto op = ecor::when_all( a.schedule(), b.schedule() )
                                      .connect( wl_counted_recv{ &delivered } );
                        op.start();
                        b.query_next()->set_value( wa_counted{ 5 } );
                        a.query_next()->set_error( std::string( 64, 'e' ) );
                }
                CHECK( wa_counted::alive == 0 );
        }
}

TEST_CASE( "when_all - a stored error is destroyed with the operation, delivered or not" )
{
        wa_counted::alive = 0;
        wl_counted_error_source_t a, b;
        int                       errors = 0;
        SUBCASE( "delivered" )
        {
                {
                        auto op = ecor::when_all( a.schedule(), b.schedule() )
                                      .connect( wl_counted_error_recv{ &errors } );
                        op.start();
                        a.query_next()->set_error( wa_counted{ 7 } );
                        b.query_next()->set_value( 1 );
                        CHECK( errors == 1 );
                }
                CHECK( wa_counted::alive == 0 );
        }
        SUBCASE( "never delivered" )
        {
                {
                        auto op = ecor::when_all( a.schedule(), b.schedule() )
                                      .connect( wl_counted_error_recv{ &errors } );
                        op.start();
                        a.query_next()->set_error( wa_counted{ 7 } );
                        CHECK( wa_counted::alive == 1 );
                }
                CHECK( wa_counted::alive == 0 );
                CHECK( b.empty() );
                CHECK( errors == 0 );
        }
}

/// Counts its completions; its stop token comes from `stop`.
struct wl_stop_log_recv
{
        using receiver_concept = receiver_t;

        wl_log*                    log;
        inplace_stop_source const* stop;

        void set_value( int /*a*/, int /*b*/ )
        {
                ++log->values;
        }

        void set_error( int /*e*/ )
        {
                ++log->errors;
        }

        void set_stopped()
        {
                ++log->stops;
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { stop->get_token() };
        }
};

TEST_CASE( "when_all - a stop requested after it completed does not complete it again" )
{
        wl_plain_source_t   a, b;
        inplace_stop_source stop;
        wl_log              log;
        auto                op =
            ecor::when_all( a.schedule(), b.schedule() ).connect( wl_stop_log_recv{ &log, &stop } );
        op.start();
        SUBCASE( "after its values" )
        {
                a.query_next()->set_value( 1 );
                b.query_next()->set_value( 2 );
                CHECK( log.values == 1 );
        }
        SUBCASE( "after an error" )
        {
                a.query_next()->set_error( 7 );
                b.query_next()->set_value( 2 );
                CHECK( log.errors == 1 );
        }
        SUBCASE( "after a stop" )
        {
                a.query_next()->set_stopped();
                b.query_next()->set_value( 2 );
                CHECK( log.stops == 1 );
        }
        CHECK( log.values + log.errors + log.stops == 1 );
        stop.request_stop();
        CHECK( log.values + log.errors + log.stops == 1 );
}

TEST_CASE( "when_all - a move-only value" )
{
        wa_source_t            a;
        std::unique_ptr< int > p;
        int                    i = 0;
        auto op = ecor::when_all( ecor::just( std::make_unique< int >( 3 ) ), a.schedule() )
                      .connect( wl_ptr_recv{ &p, &i } );
        op.start();
        a.query_next()->set_value( 4 );
        REQUIRE( p );
        CHECK( *p == 3 );
        CHECK( i == 4 );
}

TEST_CASE( "when_all - completion signatures" )
{
        wl_int_source_t i;
        wl_str_source_t s;
        wa_source_t     a, b;
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::when_all( i.schedule(), s.schedule() ) ),
                           empty_env >,
                       completion_signatures< set_value_t( int, std::string ) > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::when_all( a.schedule(), b.schedule() ) ),
                           stop_token_env< inplace_stop_token > >,
                       completion_signatures<
                           set_value_t( int, int ),
                           set_error_t( int ),
                           set_stopped_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::when_all( so_cref_sender{}, ecor::just( 2 ) ) ),
                           empty_env >,
                       completion_signatures< set_value_t( int, int ) > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::when_all( ecor::just_error( 1 ), ecor::just( 2 ) ) ),
                           empty_env >,
                       completion_signatures< set_error_t( int ) > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::when_all( ecor::just( 1 ), ecor::just( 2 ) ) ),
                           stop_token_env< inplace_stop_token > >,
                       completion_signatures< set_value_t( int, int ) > > );
}

TEST_CASE( "when_all - co_await in a task" )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        wa_task_source_t a, b;
        int              x = 0, y = 0;
        bool             done = false;

        auto op = wl_awaits_both( ctx, a, b, x, y, done ).connect( _dummy_receiver{} );
        op.start();
        ctx.core.run_once();
        CHECK( !a.empty() );
        CHECK( !b.empty() );
        a.query_next()->set_value( 1 );
        CHECK_FALSE( done );
        b.query_next()->set_value( 2 );
        CHECK_FALSE( done );
        ctx.core.run_once();
        CHECK( done );
        CHECK( x == 1 );
        CHECK( y == 2 );
}

TEST_CASE( "when_all - a task awaits every child task it was given" )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        wa_task_source_t a, b;
        int              x = 0, y = 0;
        bool             done = false;

        auto op = wl_awaits_children( ctx, a, b, x, y, done ).connect( _dummy_receiver{} );
        op.start();
        while ( ctx.core.run_once() ) {
        }
        a.query_next()->set_value( 1 );
        while ( ctx.core.run_once() ) {
        }
        CHECK_FALSE( done );
        b.query_next()->set_value( 2 );
        while ( ctx.core.run_once() ) {
        }
        CHECK( done );
        CHECK( x == 1 );
        CHECK( y == 2 );
}

TEST_CASE( "when_all - the parent's stop ends the task stopped" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        wa_task_source_t           a, b;
        inplace_stop_source        parent;
        std::vector< std::string > log;
        int                        x = 0, y = 0;
        bool                       done = false;

        auto op = wl_awaits_both( ctx, a, b, x, y, done ).connect( js_log_recv{ &log, &parent } );
        op.start();
        ctx.core.run_once();
        parent.request_stop();
        CHECK( a.query_next() == nullptr );
        CHECK( b.query_next() == nullptr );
        ctx.core.run_once();
        CHECK_FALSE( done );
        CHECK( log == std::vector< std::string >{ "stopped" } );
}

TEST_CASE_TEMPLATE(
    "when_all - a task destroyed while it awaits leaves nothing registered",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        nd_mem              mem;
        task_ctx            ctx{ mem };
        wa_task_source_t    a, b;
        inplace_stop_source parent;
        {
                auto op =
                    wl_awaits_both_cfg< Cfg >( ctx, a, b ).connect( wa_parent_recv{ &parent } );
                op.start();
                ctx.core.run_once();
                CHECK( !a.empty() );
                CHECK( !b.empty() );
        }
        CHECK( a.empty() );
        CHECK( b.empty() );
        parent.request_stop();
        CHECK( mem.live == 0 );
}

template < typename Cfg >
static task< int, Cfg > tc_returns_int( task_ctx&, std::vector< std::string >& log );

TEST_CASE( "when_all - a task operand that finishes last may be destroyed by the receiver" )
{
        poison_mem                            mem;
        task_ctx                              ctx{ mem };
        std::vector< std::string >            log;
        op_slot                               slot;
        ll_source< unit, set_value_t( int ) > src;
        auto&                                 op = slot.emplace_from( [&] {
                return ecor::when_all(
                           src.schedule(), tc_returns_int< task_default_cfg >( ctx, log ) )
                    .connect( self_destroying_recv{ &log, &slot } );
        } );
        op.start();
        src.query_next()->set_value( 1 );
        CHECK( log.empty() );
        ctx.core.run_once();
        CHECK( log == std::vector< std::string >{ "local", "value" } );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

struct lt_str_recv
{
        using receiver_concept = receiver_t;

        std::vector< std::string >* got;

        void set_value( std::string s )
        {
                got->push_back( std::move( s ) );
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

struct lt_ptr_recv
{
        using receiver_concept = receiver_t;

        std::unique_ptr< int >* got;

        void set_value( std::unique_ptr< int > p )
        {
                *got = std::move( p );
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

/// Accepts every completion and counts them.
struct lt_any_recv
{
        using receiver_concept = receiver_t;

        int* calls;

        void set_value( auto&&... /*v*/ )
        {
                ++*calls;
        }

        void set_error( auto&& /*e*/ )
        {
                ++*calls;
        }

        void set_stopped()
        {
                ++*calls;
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

using lt_two_values_source_t = ll_source< unit, set_value_t( int ), set_value_t( std::string ) >;

static task< int > lt_double( task_ctx&, int v )
{
        co_return v * 2;
}

static task< void >
lt_awaits( task_ctx&, wa_task_source_t& a, wa_task_source_t& b, int& r, bool& done )
{
        r    = co_await ( a.schedule() | ecor::let_value( [&]( int& v ) {
                               return b.schedule() | ecor::then( [&v]( int x ) {
                                              return v + x;
                                      } );
                          } ) );
        done = true;
}

static task< void > lt_recovers( task_ctx&, int& r, bool& done )
{
        r    = co_await ( ecor::just_error( 4 ) | ecor::let_error( []( int& e ) {
                               return ecor::just( e );
                          } ) );
        done = true;
}

static task< void > lt_child_task( task_ctx& ctx, int& r, bool& done )
{
        r    = co_await ( ecor::just( 3 ) | ecor::let_value( [&]( int& v ) {
                               return lt_double( ctx, v );
                          } ) );
        done = true;
}

/// Registers where each instance lives, so that a test can ask whether one still does without
/// reading it.
struct lt_tracked
{
        static inline std::set< void const* > live;

        lt_tracked()
        {
                live.insert( this );
        }

        lt_tracked( lt_tracked const& /*o*/ )
        {
                live.insert( this );
        }

        ~lt_tracked()
        {
                live.erase( this );
        }
};

/// Completes at once; its operation state records whether `arg` still lives when it is destroyed.
struct lt_checks_arg_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t() >;

        lt_tracked const* arg;
        bool*             arg_lived;

        template < receiver R >
        struct op
        {
                using operation_state_concept = operation_state_t;

                R                 r;
                lt_tracked const* arg;
                bool*             arg_lived;

                void start() noexcept
                {
                        r.set_value();
                }

                ~op()
                {
                        *arg_lived = lt_tracked::live.contains( arg );
                }
        };

        template < receiver R >
        op< R > connect( R r ) &&
        {
                return { std::move( r ), arg, arg_lived };
        }
};

TEST_CASE( "let_value - the function's sender runs on the value" )
{
        wa_log log;
        auto   op = ( ecor::just( 2 ) | ecor::let_value( []( int& v ) {
                            return ecor::just( v * 3 );
                      } ) )
                        .connect( wa_recv{ &log } );
        op.start();
        CHECK( log.value == 6 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "let_value - the arguments live until the returned sender completes" )
{
        wa_source_t a, b;
        wa_log      log;
        int         calls = 0;
        auto        op    = ( a.schedule() | ecor::let_value( [&]( int& v ) {
                            ++calls;
                            return b.schedule() | ecor::then( [&v]( int x ) {
                                           return v + x;
                                   } );
                              } ) )
                                .connect( wa_recv{ &log } );
        op.start();
        a.query_next()->set_value( 2 );
        CHECK( calls == 1 );
        CHECK( log.calls() == 0 );
        b.query_next()->set_value( 5 );
        CHECK( log.value == 7 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "let_value - the arguments outlive the returned sender's operation" )
{
        bool arg_lived = false;
        int  calls     = 0;
        {
                auto op = ( ecor::just( lt_tracked{} ) | ecor::let_value( [&]( lt_tracked& a ) {
                                    return lt_checks_arg_sender{ &a, &arg_lived };
                            } ) )
                              .connect( lt_any_recv{ &calls } );
                op.start();
                CHECK( calls == 1 );
        }
        CHECK( arg_lived );
        CHECK( lt_tracked::live.empty() );
}

TEST_CASE( "let_value - the other channels pass through without calling the function" )
{
        wa_source_t         a;
        wa_log              log;
        inplace_stop_source stop;
        int                 calls = 0;
        auto                op    = ( a.schedule() | ecor::let_value( [&]( int& v ) {
                            ++calls;
                            return ecor::just( v );
                                      } ) )
                                        .connect( wa_recv{ &log, &stop } );
        op.start();

        SUBCASE( "an error" )
        {
                a.query_next()->set_error( 7 );
                CHECK( log.errors == 1 );
                CHECK( log.error == 7 );
        }
        SUBCASE( "a stop" )
        {
                stop.request_stop();
                CHECK( a.query_next() == nullptr );
                CHECK( log.stops == 1 );
        }
        CHECK( calls == 0 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "let_error - the function's sender runs on the error" )
{
        wa_source_t a;
        wa_log      log;
        int         calls = 0;
        auto        op    = ( a.schedule() | ecor::let_error( [&]( int& e ) {
                            ++calls;
                            return ecor::just( e + 1 );
                              } ) )
                                .connect( wa_recv{ &log } );
        op.start();

        SUBCASE( "an error" )
        {
                a.query_next()->set_error( 4 );
                CHECK( log.value == 5 );
                CHECK( calls == 1 );
        }
        SUBCASE( "a value passes through" )
        {
                a.query_next()->set_value( 3 );
                CHECK( log.value == 3 );
                CHECK( calls == 0 );
        }
        CHECK( log.calls() == 1 );
}

TEST_CASE( "let_stopped - the function's sender runs on the stop" )
{
        wa_log log;
        SUBCASE( "just_stopped" )
        {
                auto op = ( ecor::just_stopped() | ecor::let_stopped( [] {
                                    return ecor::just( 9 );
                            } ) )
                              .connect( wa_recv{ &log } );
                op.start();
                CHECK( log.value == 9 );
        }
        SUBCASE( "a source stopped through the receiver's token" )
        {
                wa_source_t         a;
                inplace_stop_source stop;
                auto                op = ( a.schedule() | ecor::let_stopped( [] {
                                    return ecor::just( 9 );
                                           } ) )
                                             .connect( wa_recv{ &log, &stop } );
                op.start();
                stop.request_stop();
                CHECK( a.query_next() == nullptr );
                CHECK( log.value == 9 );
                CHECK( log.stops == 0 );
        }
        SUBCASE( "a value passes through" )
        {
                wa_source_t a;
                auto        op = ( a.schedule() | ecor::let_stopped( [] {
                                    return ecor::just( 9 );
                                   } ) )
                                     .connect( wa_recv{ &log } );
                op.start();
                a.query_next()->set_value( 3 );
                CHECK( log.value == 3 );
        }
        CHECK( log.calls() == 1 );
}

TEST_CASE( "let_value - the returned sender's error and stop reach the receiver" )
{
        wa_log log;
        SUBCASE( "an error" )
        {
                auto op = ( ecor::just( 1 ) | ecor::let_value( []( int& /*v*/ ) {
                                    return ecor::just_error( 8 );
                            } ) )
                              .connect( wa_recv{ &log } );
                op.start();
                CHECK( log.errors == 1 );
                CHECK( log.error == 8 );
        }
        SUBCASE( "a stop" )
        {
                auto op = ( ecor::just( 1 ) | ecor::let_value( []( int& /*v*/ ) {
                                    return ecor::just_stopped();
                            } ) )
                              .connect( wa_recv{ &log } );
                op.start();
                CHECK( log.stops == 1 );
        }
        CHECK( log.calls() == 1 );
}

TEST_CASE( "let_value, let_error, let_stopped - captures live as long as the operation" )
{
        auto                 owner = std::make_shared< int >( 5 );
        std::weak_ptr< int > alive = owner;
        wa_log               log;
        auto const           run = [&]( auto s ) {
                auto op = std::move( s ).connect( wa_recv{ &log } );
                CHECK( !alive.expired() );
                op.start();
                CHECK( log.calls() == 1 );
                CHECK( !alive.expired() );
        };

        SUBCASE( "let_value - called" )
        {
                run( ecor::just( 1 ) | ecor::let_value( [o = std::move( owner )]( int& /*v*/ ) {
                             return ecor::just( 2 );
                     } ) );
        }
        SUBCASE( "let_value - no value to be called with" )
        {
                run( ecor::just_error( 3 ) | ecor::let_value( [o = std::move( owner )] {
                             return ecor::just( 2 );
                     } ) );
        }
        SUBCASE( "let_error - no error to be called with" )
        {
                run( ecor::just( 1 ) | ecor::let_error( [o = std::move( owner )]( int& /*e*/ ) {
                             return ecor::just( 2 );
                     } ) );
        }
        SUBCASE( "let_stopped - a predecessor that cannot stop" )
        {
                run( ecor::just( 1 ) | ecor::let_stopped( [o = std::move( owner )] {
                             return ecor::just( 2 );
                     } ) );
        }
        CHECK( alive.expired() );
}

/// Can be called only as an rvalue.
struct lt_once
{
        auto operator()( int& v ) &&
        {
                return ecor::just( v + 1 );
        }

        auto operator()() &&
        {
                return ecor::just( 7 );
        }
};

TEST_CASE( "let_value, let_error, let_stopped - the function is called as an rvalue" )
{
        wa_log log;
        SUBCASE( "let_value" )
        {
                auto op =
                    ( ecor::just( 1 ) | ecor::let_value( lt_once{} ) ).connect( wa_recv{ &log } );
                op.start();
                CHECK( log.value == 2 );
        }
        SUBCASE( "let_error" )
        {
                auto op = ( ecor::just_error( 3 ) | ecor::let_error( lt_once{} ) )
                              .connect( wa_recv{ &log } );
                op.start();
                CHECK( log.value == 4 );
        }
        SUBCASE( "let_stopped" )
        {
                auto op = ( ecor::just_stopped() | ecor::let_stopped( lt_once{} ) )
                              .connect( wa_recv{ &log } );
                op.start();
                CHECK( log.value == 7 );
        }
        CHECK( log.calls() == 1 );
}

TEST_CASE( "let_value - a predecessor with no completion on the channel" )
{
        auto f = []( int& v ) {
                return ecor::just( v );
        };
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::just_error( 3 ) | ecor::let_value( f ) ),
                           empty_env >,
                       completion_signatures< set_error_t( int ) > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::just( 1 ) | ecor::let_stopped( [] {
                                             return ecor::just( 2 );
                                     } ) ),
                           empty_env >,
                       completion_signatures< set_value_t( int ) > > );

        wa_log log;
        auto   op = ( ecor::just_error( 3 ) | ecor::let_value( f ) ).connect( wa_recv{ &log } );
        op.start();
        CHECK( log.errors == 1 );
        CHECK( log.error == 3 );
}

TEST_CASE( "let_value - a predecessor that completes in several ways on the channel" )
{
        lt_two_values_source_t src;
        int                    calls = 0;
        auto                   f     = [&]( auto& v ) {
                ++calls;
                if constexpr ( std::same_as< std::remove_cvref_t< decltype( v ) >, int > )
                        return ecor::just( std::to_string( v ) );
                else
                        return ecor::just( v );
        };
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( src.schedule() | ecor::let_value( f ) ),
                           empty_env >,
                       completion_signatures< set_value_t( std::string ) > > );

        std::vector< std::string > got;
        auto op = ( src.schedule() | ecor::let_value( f ) ).connect( lt_str_recv{ &got } );
        op.start();
        SUBCASE( "an int" )
        {
                src.query_next()->set_value( 4 );
                CHECK( got == std::vector< std::string >{ "4" } );
        }
        SUBCASE( "a string" )
        {
                src.query_next()->set_value( std::string( "s" ) );
                CHECK( got == std::vector< std::string >{ "s" } );
        }
        CHECK( calls == 1 );
}

TEST_CASE( "let_value - completion signatures" )
{
        wa_source_t a;
        auto        to_string = []( int& v ) {
                return ecor::just( std::to_string( v ) );
        };
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::just( 1 ) | ecor::let_value( to_string ) ),
                           empty_env >,
                       completion_signatures< set_value_t( std::string ) > > );
        auto fail = []( int& /*v*/ ) {
                return ecor::just_error( std::string() );
        };
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( a.schedule() | ecor::let_value( fail ) ),
                           stop_token_env< inplace_stop_token > >,
                       completion_signatures<
                           set_error_t( int ),
                           set_stopped_t(),
                           set_error_t( std::string ) > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( so_cref_sender{} | ecor::let_value( []( int& v ) {
                                             return ecor::just( v );
                                     } ) ),
                           empty_env >,
                       completion_signatures< set_value_t( int ) > > );
        static_assert( std::same_as<
                       decltype( ecor::just( 1 ) | ecor::let_value( to_string ) ),
                       decltype( ecor::let_value( ecor::just( 1 ), to_string ) ) > );
}

TEST_CASE( "let_value - stored arguments are destroyed with the operation" )
{
        wa_counted::alive = 0;
        wa_counted_source_t a;
        wa_source_t         b;
        int                 calls = 0;
        SUBCASE( "before the returned sender completed" )
        {
                {
                        auto op = ( a.schedule() | ecor::let_value( [&]( wa_counted& /*c*/ ) {
                                            return b.schedule();
                                    } ) )
                                      .connect( lt_any_recv{ &calls } );
                        op.start();
                        a.query_next()->set_value( wa_counted{ 5 } );
                        CHECK( wa_counted::alive == 1 );
                }
                CHECK( wa_counted::alive == 0 );
                CHECK( calls == 0 );
        }
        SUBCASE( "after it completed" )
        {
                {
                        auto op = ( a.schedule() | ecor::let_value( [&]( wa_counted& /*c*/ ) {
                                            return b.schedule();
                                    } ) )
                                      .connect( lt_any_recv{ &calls } );
                        op.start();
                        a.query_next()->set_value( wa_counted{ 5 } );
                        b.query_next()->set_value( 1 );
                        CHECK( calls == 1 );
                }
                CHECK( wa_counted::alive == 0 );
        }
}

TEST_CASE( "let_value - a move-only value" )
{
        std::unique_ptr< int > got;
        auto op = ( ecor::just( std::make_unique< int >( 4 ) ) | ecor::let_value( []( auto& p ) {
                            return ecor::just( std::move( p ) );
                    } ) )
                      .connect( lt_ptr_recv{ &got } );
        op.start();
        REQUIRE( got );
        CHECK( *got == 4 );
}

TEST_CASE( "let_value - a stop requested before start()" )
{
        wa_source_t         a;
        wa_log              log;
        inplace_stop_source stop;
        stop.request_stop();

        SUBCASE( "let_value completes stopped" )
        {
                auto op = ( a.schedule() | ecor::let_value( []( int& v ) {
                                    return ecor::just( v );
                            } ) )
                              .connect( wa_recv{ &log, &stop } );
                op.start();
                CHECK( a.query_next() == nullptr );
                CHECK( log.stops == 1 );
        }
        SUBCASE( "let_stopped turns the stop into a value" )
        {
                auto op = ( a.schedule() | ecor::let_stopped( [] {
                                    return ecor::just( 9 );
                            } ) )
                              .connect( wa_recv{ &log, &stop } );
                op.start();
                CHECK( a.query_next() == nullptr );
                CHECK( log.value == 9 );
        }
        CHECK( log.calls() == 1 );
}

TEST_CASE( "let_value - a stop while the returned sender runs" )
{
        nd_mem              mem;
        wa_queue_t          q{ mem };
        wa_source_t         a, b;
        wa_log              log;
        inplace_stop_source stop;

        SUBCASE( "polled" )
        {
                auto op = ( a.schedule() | ecor::let_value( [&]( int& /*v*/ ) {
                                    return b.schedule();
                            } ) )
                              .connect( wa_recv{ &log, &stop } );
                op.start();
                a.query_next()->set_value( 2 );
                stop.request_stop();
                CHECK( b.query_next() == nullptr );
        }
        SUBCASE( "inside the stop callback" )
        {
                auto op = ( a.schedule() | ecor::let_value( [&]( int& /*v*/ ) {
                                    return q.pop_value();
                            } ) )
                              .connect( wa_recv{ &log, &stop } );
                op.start();
                a.query_next()->set_value( 2 );
                stop.request_stop();
        }
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE(
    "let_value, let_error, let_stopped - a receiver may destroy the operation in its completion" )
{
        nd_mem                     mem;
        wa_queue_t                 q{ mem };
        wa_source_t                a;
        std::vector< std::string > log;
        op_slot                    slot;
        inplace_stop_source        stop;
        auto                       same = []( int& v ) {
                return ecor::just( v );
        };

        SUBCASE( "the value" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_value( same ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                a.query_next()->set_value( 1 );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "an error passed through" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_value( same ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                a.query_next()->set_error( 3 );
                CHECK( log == std::vector< std::string >{ "error" } );
        }
        SUBCASE( "inside start()" )
        {
                slot.emplace_from( [&] {
                            return ( ecor::just( 1 ) | ecor::let_value( same ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "a stop through the returned sender's callback" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_value( [&]( int& /*v*/ ) {
                                             return q.pop_value();
                                     } ) )
                                .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
                    } )
                    .start();
                a.query_next()->set_value( 1 );
                stop.request_stop();
                CHECK( log == std::vector< std::string >{ "stopped" } );
        }
        SUBCASE( "let_error - the error" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_error( same ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                a.query_next()->set_error( 3 );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "let_error - a value passed through" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_error( same ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                a.query_next()->set_value( 1 );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "let_error - a stop passed through" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_error( same ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                a.query_next()->set_stopped();
                CHECK( log == std::vector< std::string >{ "stopped" } );
        }
        SUBCASE( "let_error - inside start()" )
        {
                slot.emplace_from( [&] {
                            return ( ecor::just_error( 3 ) | ecor::let_error( same ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "let_stopped - a stop" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_stopped( [] {
                                             return ecor::just( 9 );
                                     } ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                a.query_next()->set_stopped();
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "let_stopped - a value passed through" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_stopped( [] {
                                             return ecor::just( 9 );
                                     } ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                a.query_next()->set_value( 1 );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "let_stopped - an error passed through" )
        {
                slot.emplace_from( [&] {
                            return ( a.schedule() | ecor::let_stopped( [] {
                                             return ecor::just( 9 );
                                     } ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                a.query_next()->set_error( 3 );
                CHECK( log == std::vector< std::string >{ "error" } );
        }
        SUBCASE( "a function that is never called" )
        {
                slot.emplace_from( [&] {
                            return ( ecor::just_error( 3 ) | ecor::let_value( same ) )
                                .connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                CHECK( log == std::vector< std::string >{ "error" } );
        }
        SUBCASE( "the predecessor completes stopped inside its own stop callback" )
        {
                slot.emplace_from( [&] {
                            return ( q.pop_value() | ecor::let_stopped( [] {
                                             return ecor::just( 9 );
                                     } ) )
                                .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
                    } )
                    .start();
                stop.request_stop();
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        CHECK( slot.untouched() );
}

TEST_CASE( "let_value - co_await in a task" )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        wa_task_source_t a, b;
        int              r    = 0;
        bool             done = false;

        auto op = lt_awaits( ctx, a, b, r, done ).connect( _dummy_receiver{} );
        op.start();
        ctx.core.run_once();
        CHECK( !a.empty() );
        a.query_next()->set_value( 2 );
        CHECK( !b.empty() );
        CHECK_FALSE( done );
        b.query_next()->set_value( 3 );
        CHECK_FALSE( done );
        ctx.core.run_once();
        CHECK( done );
        CHECK( r == 5 );
}

TEST_CASE( "let_error - a task recovers an error into a value" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      r    = 0;
        bool     done = false;

        auto op = lt_recovers( ctx, r, done ).connect( _dummy_receiver{} );
        op.start();
        ctx.core.run_once();
        ctx.core.run_once();
        CHECK( done );
        CHECK( r == 4 );
}

TEST_CASE( "let_value - the function returns a child task" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      r    = 0;
        bool     done = false;

        auto op = lt_child_task( ctx, r, done ).connect( _dummy_receiver{} );
        op.start();
        while ( ctx.core.run_once() ) {
        }
        CHECK( done );
        CHECK( r == 6 );
}

TEST_CASE( "let_value - a task predecessor that finishes with co_return" )
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        std::vector< std::string > log;
        op_slot                    slot;
        slot.emplace_from( [&] {
                    return ( tc_returns_int< task_default_cfg >( ctx, log ) |
                             ecor::let_value( []( int& v ) {
                                     return ecor::just( v );
                             } ) )
                        .connect( self_destroying_recv{ &log, &slot } );
            } )
            .start();
        ctx.core.run_once();
        CHECK( log == std::vector< std::string >{ "local", "value" } );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

TEST_CASE( "_task_cfg_shared_await_suspend - false unless the configuration sets it" )
{
        static_assert( !_task_cfg_shared_await_suspend< task_default_cfg > );
        static_assert( !_task_cfg_shared_await_suspend< _undeclared_flag_cfg > );
        static_assert( _task_cfg_shared_await_suspend< _shared_suspend_cfg > );
        static_assert( _task_cfg_shared_await_suspend< _owning_shared_suspend_cfg > );
}

TEST_CASE_TEMPLATE(
    "shared_await_suspend - awaits behave as without it",
    Cfg,
    _shared_suspend_cfg,
    _owning_shared_suspend_cfg,
    _debug_shared_suspend_cfg,
    _owning_debug_shared_suspend_cfg )
{
        nd_mem      mem;
        task_ctx    ctx{ mem };
        ss_source_t src;
        int         out = -1, values = 0, errors = 0, stops = 0;

        SUBCASE( "a source's value, then a child task's" )
        {
                auto h = ss_parent< Cfg >( ctx, src, out )
                             .connect( ss_recv{ &values, &errors, &stops } );
                h.start();
                ctx.core.run_once();
                REQUIRE( !src.empty() );
                src.query_next()->set_value( 1 );
                ctx.core.run_once();  // the parent resumes and awaits the child
                ctx.core.run_once();  // the child completes
                ctx.core.run_once();  // the parent resumes and completes
                CHECK( out == 3 );
                CHECK( values == 1 );
        }
        SUBCASE( "a stopped source stops the task" )
        {
                auto h = ss_parent< Cfg >( ctx, src, out )
                             .connect( ss_recv{ &values, &errors, &stops } );
                h.start();
                ctx.core.run_once();
                REQUIRE( !src.empty() );
                src.query_next()->set_stopped();
                CHECK( stops == 1 );
                CHECK( out == -1 );
        }
        SUBCASE( "a child task's error reaches the receiver" )
        {
                auto h = ss_parent_of_failing< Cfg >( ctx, out )
                             .connect( ss_recv{ &values, &errors, &stops } );
                h.start();
                ctx.core.run_once();  // the parent awaits the child
                ctx.core.run_once();  // the child fails
                CHECK( errors == 1 );
                CHECK( out == -1 );
        }
}

TEST_CASE_TEMPLATE(
    "shared_await_suspend - two task types await one source type",
    Cfg,
    _shared_suspend_cfg,
    _owning_shared_suspend_cfg,
    _debug_shared_suspend_cfg,
    _owning_debug_shared_suspend_cfg )
{
        nd_mem      mem;
        task_ctx    ctx{ mem };
        ss_source_t src;
        int         from_int = -1, from_void = -1, values = 0, errors = 0, stops = 0;

        auto hi = ss_int_awaiter< Cfg >( ctx, src ).connect( ss_int_recv{ &from_int } );
        auto hv = ss_void_awaiter< Cfg >( ctx, src, from_void )
                      .connect( ss_recv{ &values, &errors, &stops } );
        hi.start();
        hv.start();
        ctx.core.run_once();
        ctx.core.run_once();

        broadcast( src, []( auto& e ) {
                e.set_value( 5 );
        } );
        ctx.core.run_once();
        ctx.core.run_once();
        CHECK( from_int == 5 );
        CHECK( from_void == 5 );
        CHECK( values == 1 );
}

struct sr_ptr_recv
{
        using receiver_concept = receiver_t;

        std::unique_ptr< int >* out;

        void set_value( std::unique_ptr< int > p ) noexcept
        {
                *out = std::move( p );
        }

        void set_error( task_error /*e*/ ) noexcept
        {
        }

        void set_stopped() noexcept
        {
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

template < typename Cfg >
static task< int, Cfg > sr_value( task_ctx& )
{
        co_return 42;
}

template < typename Cfg >
static task< std::unique_ptr< int >, Cfg > sr_move_only( task_ctx& )
{
        co_return std::make_unique< int >( 7 );
}

template < typename Cfg >
static task< int, Cfg > sr_parent( task_ctx& ctx )
{
        co_return co_await sr_value< Cfg >( ctx ) + 1;
}

template < typename Cfg >
static task< void, Cfg > sr_void( task_ctx& )
{
        co_return;
}

TEST_CASE_TEMPLATE( "task - co_return delivers its value", Cfg, task_default_cfg, _owning_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        SUBCASE( "a value" )
        {
                int  out = -1;
                auto op  = sr_value< Cfg >( ctx ).connect( ss_int_recv{ &out } );
                op.start();
                ctx.core.run_once();
                CHECK( out == 42 );
        }
        SUBCASE( "a move-only value" )
        {
                std::unique_ptr< int > out;
                auto op = sr_move_only< Cfg >( ctx ).connect( sr_ptr_recv{ &out } );
                op.start();
                ctx.core.run_once();
                REQUIRE( out );
                CHECK( *out == 7 );
        }
        SUBCASE( "a child's value" )
        {
                int  out = -1;
                auto op  = sr_parent< Cfg >( ctx ).connect( ss_int_recv{ &out } );
                op.start();
                ctx.core.run_once();  // the parent starts the child
                ctx.core.run_once();  // the child returns 42
                CHECK( out == -1 );
                ctx.core.run_once();  // the parent returns 43
                CHECK( out == 43 );
        }
        SUBCASE( "a task< void >" )
        {
                int  values = 0, errors = 0, stops = 0;
                auto op = sr_void< Cfg >( ctx ).connect( ss_recv{ &values, &errors, &stops } );
                op.start();
                ctx.core.run_once();
                CHECK( values == 1 );
        }
}

/// Logs `name` when destroyed, so a test sees where a coroutine's local ends.
struct tc_local
{
        std::vector< std::string >* log;
        std::string                 name;

        ~tc_local()
        {
                log->push_back( name );
        }
};

template < typename Cfg >
static task< int, Cfg > tc_returns_int( task_ctx&, std::vector< std::string >& log )
{
        tc_local local{ &log, "local" };
        co_return 42;
}

template < typename Cfg >
static task< void, Cfg > tc_returns_void( task_ctx&, std::vector< std::string >& log )
{
        tc_local local{ &log, "local" };
        co_return;
}

template < typename Cfg >
static task< int, Cfg > tc_throws( task_ctx&, std::vector< std::string >& log )
{
        tc_local local{ &log, "local" };
        throw std::runtime_error( "tc" );
        co_return 1;
}

template < typename Cfg >
static task< int, Cfg > tc_awaits_thrower( task_ctx& ctx, std::vector< std::string >& log )
{
        co_return co_await tc_throws< Cfg >( ctx, log );
}

/// Receiver that records its completion after the task's locals, and destroys its own operation
/// state, which lives in `slot`.
struct tc_destroying_recv
{
        using receiver_concept = receiver_t;

        std::vector< std::string >* log;
        op_slot*                    slot;
        int*                        value = nullptr;

        void set_value( int v )
        {
                if ( value )
                        *value = v;
                log->push_back( "value" );
                slot->destroy();
        }

        void set_value()
        {
                log->push_back( "value" );
                slot->destroy();
        }

        void set_error( auto&& /*err*/ )
        {
                log->push_back( "error" );
                slot->destroy();
        }

        void set_stopped()
        {
                log->push_back( "stopped" );
                slot->destroy();
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

TEST_CASE_TEMPLATE(
    "task - a receiver may destroy the operation in the completion of co_return",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        std::vector< std::string > log;
        op_slot                    slot;
        int                        value = 0;

        SUBCASE( "a value" )
        {
                slot.emplace_from( [&] {
                            return tc_returns_int< Cfg >( ctx, log )
                                .connect( tc_destroying_recv{ &log, &slot, &value } );
                    } )
                    .start();
                ctx.core.run_once();
                CHECK( value == 42 );
        }
        SUBCASE( "void" )
        {
                slot.emplace_from( [&] {
                            return tc_returns_void< Cfg >( ctx, log )
                                .connect( tc_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                ctx.core.run_once();
        }

        // The receiver is completed after the coroutine's locals are destroyed.
        CHECK( log == std::vector< std::string >{ "local", "value" } );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

TEST_CASE_TEMPLATE(
    "task - a receiver may destroy the operation in the completion of an exception",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        std::vector< std::string > log;
        op_slot                    slot;

        SUBCASE( "the task's own exception" )
        {
                slot.emplace_from( [&] {
                            return tc_throws< Cfg >( ctx, log )
                                .connect( tc_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                ctx.core.run_once();
        }
        SUBCASE( "a child task's exception reaching its parent" )
        {
                slot.emplace_from( [&] {
                            return tc_awaits_thrower< Cfg >( ctx, log )
                                .connect( tc_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                while ( ctx.core.run_once() ) {
                }
        }

        CHECK( log == std::vector< std::string >{ "local", "error" } );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

template < typename Cfg >
static task< int, Cfg > tc_ends_stopped( task_ctx&, std::vector< std::string >& log )
{
        tc_local local{ &log, "local" };
        co_await just_stopped();
        co_return 1;
}

template < typename Cfg >
static task< int, Cfg > tc_yields_error( task_ctx&, std::vector< std::string >& log )
{
        tc_local local{ &log, "local" };
        co_yield with_error( task_error::task_unfinished );
        co_return 1;
}

template < typename Cfg >
static task< int, Cfg > tc_awaits_error( task_ctx&, std::vector< std::string >& log )
{
        tc_local local{ &log, "local" };
        co_await just_error( task_error::task_unfinished );
        co_return 1;
}

template < typename Cfg >
static task< int, Cfg > tc_suspends_twice( task_ctx&, std::vector< std::string >& log )
{
        tc_local local{ &log, "local" };
        co_await suspend;
        co_await suspend;
        co_return 1;
}

template < auto V >
struct tc_constant
{
};

template < typename Cfg, auto Child >
static task< int, Cfg > tc_awaits_child( task_ctx& ctx, std::vector< std::string >& log )
{
        tc_local local{ &log, "parent" };
        co_return co_await Child( ctx, log );
}

/// Runs `Coro` with a receiver that destroys the operation in its completion. A stop is requested
/// after the first step.
template < auto Coro >
static std::vector< std::string > tc_run_destroying()
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        std::vector< std::string > log;
        op_slot                    slot;
        inplace_stop_source        stop;
        slot.emplace_from( [&] {
                    return Coro( ctx, log )
                        .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
            } )
            .start();
        ctx.core.run_once();
        stop.request_stop();
        while ( ctx.core.run_once() ) {
        }
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
        return log;
}

TEST_CASE_TEMPLATE(
    "task - a receiver may destroy the operation when the body does not finish",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        using log_t = std::vector< std::string >;

        // The frame, with its locals, goes inside the completion.
        SUBCASE( "the task's own completion" )
        {
                log_t const stopped{ "stopped", "local" };
                log_t const error{ "error", "local" };
                CHECK( tc_run_destroying< &tc_ends_stopped< Cfg > >() == stopped );
                CHECK( tc_run_destroying< &tc_yields_error< Cfg > >() == error );
                CHECK( tc_run_destroying< &tc_awaits_error< Cfg > >() == error );
                CHECK( tc_run_destroying< &tc_suspends_twice< Cfg > >() == stopped );
        }
        SUBCASE( "a child's completion that ends its parent" )
        {
                auto run = []< auto Child >( tc_constant< Child > ) {
                        auto log = tc_run_destroying< &tc_awaits_child< Cfg, Child > >();
                        REQUIRE( log.size() == 3 );
                        std::string const completion = log.front();
                        CHECK( std::ranges::count( log, "local" ) == 1 );
                        CHECK( std::ranges::count( log, "parent" ) == 1 );
                        return completion;
                };
                CHECK( run( tc_constant< &tc_ends_stopped< Cfg > >{} ) == "stopped" );
                CHECK( run( tc_constant< &tc_yields_error< Cfg > >{} ) == "error" );
                CHECK( run( tc_constant< &tc_awaits_error< Cfg > >{} ) == "error" );
                CHECK( run( tc_constant< &tc_suspends_twice< Cfg > >{} ) == "stopped" );
        }
}

TEST_CASE( "task - a task that finishes last may be destroyed by its combinator's receiver" )
{
        poison_mem                            mem;
        task_ctx                              ctx{ mem };
        std::vector< std::string >            log;
        op_slot                               slot;
        ll_source< unit, set_value_t( int ) > src;

        SUBCASE( "when_any" )
        {
                slot.emplace_from( [&] {
                            return when_any(
                                       src.schedule(),
                                       tc_returns_int< task_default_cfg >( ctx, log ) )
                                .connect( tc_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                // The source wins before the task has run; the task then finishes last.
                src.query_next()->set_value( 1 );
                CHECK( log.empty() );
                ctx.core.run_once();
        }
        SUBCASE( "then" )
        {
                slot.emplace_from( [&] {
                            return ( tc_returns_int< task_default_cfg >( ctx, log ) |
                                     then( []( int v ) {
                                             return v;
                                     } ) )
                                .connect( tc_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                ctx.core.run_once();
        }

        CHECK( log == std::vector< std::string >{ "local", "value" } );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

template < typename Cfg >
static task< wa_counted, Cfg > tc_returns_counted( task_ctx& )
{
        co_return wa_counted{ 5 };
}

struct tc_counted_recv
{
        using receiver_concept = receiver_t;

        int* delivered;

        void set_value( wa_counted c )
        {
                *delivered = c.v;
        }

        void set_error( auto&& /*err*/ )
        {
                *delivered = -1;
        }

        void set_stopped()
        {
                *delivered = -2;
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

TEST_CASE_TEMPLATE(
    "task - the value stored at co_return is destroyed once delivered",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        static_assert( !std::is_trivially_copyable_v< wa_counted > );
        wa_counted::alive = 0;
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      delivered = 0;
        {
                auto op = tc_returns_counted< Cfg >( ctx ).connect( tc_counted_recv{ &delivered } );
                op.start();
                ctx.core.run_once();
                CHECK( delivered == 5 );
                CHECK( wa_counted::alive == 0 );
        }
        CHECK( wa_counted::alive == 0 );
        CHECK( mem.live == 0 );
}

template < typename Cfg >
static task< std::string, Cfg > tc_returns_string( task_ctx& )
{
        co_return std::string( 64, 'x' );
}

/// Destroys its operation state, which lives in `slot`, and only then reads the value it was
/// handed by reference.
template < typename T >
struct tc_late_reader
{
        using receiver_concept = receiver_t;

        op_slot* slot;
        T*       out;

        void set_value( T&& v )
        {
                auto* o = out;
                slot->destroy();
                *o = std::move( v );
        }

        void set_error( auto&& /*err*/ )
        {
                slot->destroy();
        }

        void set_stopped()
        {
                slot->destroy();
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

TEST_CASE_TEMPLATE(
    "task - a result in storage of its own outlives the operation the receiver destroys",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem  mem;
        task_ctx    ctx{ mem };
        op_slot     slot;
        std::string out;
        slot.emplace_from( [&] {
                    return tc_returns_string< Cfg >( ctx ).connect(
                        tc_late_reader< std::string >{ &slot, &out } );
            } )
            .start();
        ctx.core.run_once();
        CHECK( out == std::string( 64, 'x' ) );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

/// Records where the string it is given lives.
template < typename T >
struct tc_reference_recv
{
        using receiver_concept = receiver_t;

        std::string const** out;

        void set_value( T v ) noexcept
        {
                *out = std::addressof( v );
        }

        void set_error( task_error /*err*/ ) noexcept
        {
        }

        void set_stopped() noexcept
        {
        }

        [[nodiscard]] empty_env get_env() const noexcept
        {
                return {};
        }
};

template < typename T, typename Cfg >
static task< T, Cfg > tc_returns_reference( task_ctx&, std::string& s )
{
        co_return static_cast< T >( s );
}

template < typename T, typename Cfg >
static task< void, Cfg >
tc_awaits_reference( task_ctx& ctx, std::string& s, std::string const*& out )
{
        decltype( auto ) r = co_await tc_returns_reference< T, Cfg >( ctx, s );
        static_assert( std::same_as< decltype( r ), T > );
        out = std::addressof( r );
}

TEST_CASE_TEMPLATE(
    "task - a reference value type",
    T,
    std::string&,
    std::string const&,
    std::string&& )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        std::string        s   = "abc";
        std::string const* out = nullptr;
        SUBCASE( "delivered to a receiver" )
        {
                auto op = tc_returns_reference< T, task_default_cfg >( ctx, s ).connect(
                    tc_reference_recv< T >{ &out } );
                op.start();
                ctx.core.run_once();
                CHECK( out == &s );
        }
        SUBCASE( "awaited by a task" )
        {
                auto op = tc_awaits_reference< T, task_default_cfg >( ctx, s, out )
                              .connect( _dummy_receiver{} );
                op.start();
                while ( ctx.core.run_once() ) {
                }
                CHECK( out == &s );
        }
        SUBCASE( "awaited by a task that owns the operation" )
        {
                auto op = tc_awaits_reference< T, _owning_cfg >( ctx, s, out )
                              .connect( _dummy_receiver{} );
                op.start();
                while ( ctx.core.run_once() ) {
                }
                CHECK( out == &s );
        }
        CHECK( s == "abc" );
}

/// Holds a task that returns this type, which is incomplete where the task is named.
struct tc_node
{
        int                              value = 0;
        std::optional< task< tc_node > > next;
};

static task< tc_node > tc_returns_node( task_ctx& ctx, int depth )
{
        tc_node n{ .value = depth, .next = {} };
        if ( depth > 0 )
                n.next.emplace( tc_returns_node( ctx, depth - 1 ) );
        co_return n;
}

static task< void > tc_walks_nodes( task_ctx& ctx, std::vector< int >& seen )
{
        tc_node n = co_await tc_returns_node( ctx, 2 );
        seen.push_back( n.value );
        while ( n.next ) {
                task< tc_node > next = std::move( *n.next );
                n                    = co_await std::move( next );
                seen.push_back( n.value );
        }
}

TEST_CASE( "task - a value type that holds a task returning it" )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        std::vector< int > seen;
        {
                auto op = tc_walks_nodes( ctx, seen ).connect( _dummy_receiver{} );
                op.start();
                while ( ctx.core.run_once() )
                        ;
        }
        CHECK( seen == std::vector< int >{ 2, 1, 0 } );
        CHECK( mem.live == 0 );
}

struct tc_two_pointers
{
        void* a;
        void* b;

        bool operator==( tc_two_pointers const& ) const = default;
};

struct tc_three_pointers
{
        void* a;
        void* b;
        void* c;

        bool operator==( tc_three_pointers const& ) const = default;
};

template < typename T, typename Cfg >
static task< T, Cfg > tc_returns_given( task_ctx&, T v )
{
        co_return v;
}

template < typename T, typename Cfg >
static task< T, Cfg > tc_returns_child_result( task_ctx& ctx, T v )
{
        co_return co_await tc_returns_given< T, Cfg >( ctx, v );
}

/// A child returns `v` to a parent that returns it to a receiver destroying the operation.
template < typename T, typename Cfg >
static void tc_check_result_roundtrip( T v )
{
        poison_mem mem;
        task_ctx   ctx{ mem };
        op_slot    slot;
        T          out{};
        slot.emplace_from( [&] {
                    return tc_returns_child_result< T, Cfg >( ctx, v ).connect(
                        tc_late_reader< T >{ &slot, &out } );
            } )
            .start();
        ctx.core.run_once();  // the parent starts the child
        ctx.core.run_once();  // the child returns
        ctx.core.run_once();  // the parent returns
        CHECK( !ctx.core.run_once() );
        CHECK( out == v );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

TEST_CASE_TEMPLATE(
    "task - trivially copyable results of several sizes",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        int x = 0, y = 0, z = 0;
        tc_check_result_roundtrip< std::uint64_t, Cfg >( 0x1122334455667788ULL );
        tc_check_result_roundtrip< tc_two_pointers, Cfg >( { &x, &y } );
        tc_check_result_roundtrip< tc_three_pointers, Cfg >( { &x, &y, &z } );
        tc_check_result_roundtrip< long double, Cfg >( 1.5L );
}

/// Throws from its destructor, so that an exception escapes after `co_return` stored the value.
struct tc_throws_when_destroyed
{
        ~tc_throws_when_destroyed() noexcept( false )
        {
                throw std::runtime_error( "tc" );
        }
};

template < typename Cfg >
static task< int, Cfg > tc_returns_then_throws( task_ctx& )
{
        tc_throws_when_destroyed local;
        co_return 42;
}

TEST_CASE_TEMPLATE(
    "task - an exception after co_return stored the value delivers the error",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        std::vector< std::string > log;
        op_slot                    slot;
        slot.emplace_from( [&] {
                    return tc_returns_then_throws< Cfg >( ctx ).connect(
                        tc_destroying_recv{ &log, &slot } );
            } )
            .start();
        ctx.core.run_once();
        CHECK( log == std::vector< std::string >{ "error" } );
        CHECK( slot.untouched() );
        CHECK( mem.live == 0 );
}

/// Never finishes; an exception ends it, on any resumption but the first.
template < typename Cfg >
static task< void, Cfg > tc_endless( task_ctx&, ll_source< unit, set_value_t( int ) >& src )
{
        wa_counted local{ 1 };
        for ( ;; ) {
                int v = co_await src.schedule();
                if ( v < 0 )
                        throw std::runtime_error( "tc" );
        }
}

TEST_CASE_TEMPLATE(
    "task - an exception out of an endless body destroys its locals once",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem                            mem;
        task_ctx                              ctx{ mem };
        ll_source< unit, set_value_t( int ) > src;
        std::vector< std::string >            log;
        op_slot                               slot;
        wa_counted::alive = 0;

        auto throws_on_second_value = [&]( auto recv ) {
                slot.emplace_from( [&] {
                            return tc_endless< Cfg >( ctx, src ).connect( recv );
                    } )
                    .start();
                ctx.core.run_once();
                CHECK( wa_counted::alive == 1 );
                src.query_next()->set_value( 1 );
                ctx.core.run_once();
                CHECK( wa_counted::alive == 1 );
                src.query_next()->set_value( -1 );
                ctx.core.run_once();
                CHECK( log == std::vector< std::string >{ "error" } );
        };

        SUBCASE( "the receiver destroys the operation" )
        {
                throws_on_second_value( tc_destroying_recv{ &log, &slot } );
        }
        SUBCASE( "the owner destroys the operation later" )
        {
                throws_on_second_value( js_log_recv{ &log } );
                CHECK( wa_counted::alive == 0 );
                slot.destroy();
        }
        CHECK( wa_counted::alive == 0 );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

/// Hands the handle of the coroutine that awaits it to whoever resumes it.
struct tc_handle_awaiter
{
        std::coroutine_handle<>* out;

        [[nodiscard]] static bool await_ready() noexcept
        {
                return false;
        }

        void await_suspend( std::coroutine_handle<> h ) const noexcept
        {
                *out = h;
        }

        void await_resume() const noexcept
        {
        }
};

template < typename Cfg >
static task< void, Cfg > tc_throws_when_resumed( task_ctx&, std::coroutine_handle<>& waiting )
{
        co_await tc_handle_awaiter{ &waiting };
        throw std::runtime_error( "tc" );
}

TEST_CASE_TEMPLATE(
    "task - an exception reaches the receiver also when an awaiter resumed the coroutine",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        std::coroutine_handle<>    waiting;
        std::vector< std::string > log;
        op_slot                    slot;
        slot.emplace_from( [&] {
                    return tc_throws_when_resumed< Cfg >( ctx, waiting )
                        .connect( tc_destroying_recv{ &log, &slot } );
            } )
            .start();
        ctx.core.run_once();
        CHECK( log.empty() );
        REQUIRE( waiting );
        CHECK_NOTHROW( waiting.resume() );
        CHECK( log == std::vector< std::string >{ "error" } );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

template < typename T, typename Cfg >
static task< T, Cfg > tc_catches_after_return( task_ctx&, T first, T second, int& caught )
{
        try {
                tc_throws_when_destroyed local;
                co_return first;
        }
        catch ( std::runtime_error const& ) {
                ++caught;
        }
        co_await ecor::suspend;
        co_return second;
}

TEST_CASE_TEMPLATE(
    "task - a body that catches an exception thrown after co_return carries on",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      caught = 0;
        SUBCASE( "a result without a destructor" )
        {
                int  out = 0;
                auto op  = tc_catches_after_return< int, Cfg >( ctx, 1, 2, caught )
                               .connect( ss_int_recv{ &out } );
                op.start();
                ctx.core.run_once();  // the body catches, then suspends
                CHECK( caught == 1 );
                CHECK( out == 0 );
                ctx.core.run_once();  // it returns the second value
                CHECK( out == 2 );
        }
        SUBCASE( "a result with a destructor" )
        {
                wa_counted::alive = 0;
                int delivered     = 0;
                {
                        auto op = tc_catches_after_return< wa_counted, Cfg >(
                                      ctx, wa_counted{ 1 }, wa_counted{ 2 }, caught )
                                      .connect( tc_counted_recv{ &delivered } );
                        op.start();
                        ctx.core.run_once();
                        CHECK( caught == 1 );
                        ctx.core.run_once();
                        CHECK( delivered == 2 );
                }
                CHECK( wa_counted::alive == 0 );
        }
        CHECK( mem.live == 0 );
}

TEST_CASE_TEMPLATE(
    "task - a stored value is destroyed with a frame destroyed before it is delivered",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      caught    = 0;
        int      delivered = 0;
        wa_counted::alive  = 0;
        {
                auto op = tc_catches_after_return< wa_counted, Cfg >(
                              ctx, wa_counted{ 1 }, wa_counted{ 2 }, caught )
                              .connect( tc_counted_recv{ &delivered } );
                op.start();
                ctx.core.run_once();  // the first value is stored, and the body suspends
                CHECK( caught == 1 );
                CHECK( wa_counted::alive == 3 );  // the stored value and the two parameters
        }
        CHECK( wa_counted::alive == 0 );
        CHECK( delivered == 0 );
        CHECK( mem.live == 0 );
}

/// Completes with 5 at once; its operation state records, when destroyed, whether its receiver's
/// stop token is still the one it was started with.
struct tc_token_checking_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t( int ) >;

        bool* same;

        template < receiver R >
        struct op
        {
                using operation_state_concept = operation_state_t;

                R                  r;
                bool*              same;
                inplace_stop_token started{};

                void start() noexcept
                {
                        started = get_stop_token( ecor::get_env( r ) );
                        r.set_value( 5 );
                }

                ~op()
                {
                        *same = get_stop_token( ecor::get_env( r ) ) == started;
                }
        };

        template < receiver R >
        op< R > connect( R r ) &&
        {
                return { std::move( r ), same };
        }
};

template < typename Cfg >
static task< int, Cfg > tc_returns_awaited( task_ctx&, bool& same )
{
        co_return co_await tc_token_checking_sender{ &same };
}

TEST_CASE_TEMPLATE(
    "task - in co_return co_await, the awaited operation's destructor sees its environment",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        bool     same = false;
        int      out  = 0;
        auto     op   = tc_returns_awaited< Cfg >( ctx, same ).connect( ss_int_recv{ &out } );
        op.start();
        ctx.core.run_once();  // the sender completes inside start()
        ctx.core.run_once();  // the body resumes and returns
        CHECK( out == 5 );
        CHECK( same );
}

/// A value-less sender whose operation state holds only its receiver, the smallest awaitable a
/// task builds. It completes once `tc_later_fire()` is called.
struct tc_later_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t() >;

        static inline void* pending                   = nullptr;
        static inline void ( *fire_pending )( void* ) = nullptr;

        template < receiver R >
        struct op
        {
                using operation_state_concept = operation_state_t;

                R r;

                void start() noexcept
                {
                        pending      = this;
                        fire_pending = []( void* self ) {
                                static_cast< op* >( self )->r.set_value();
                        };
                }
        };

        template < receiver R >
        op< R > connect( R r ) &&
        {
                return { std::move( r ) };
        }
};

static void tc_later_fire()
{
        auto* op = std::exchange( tc_later_sender::pending, nullptr );
        REQUIRE( op );
        tc_later_sender::fire_pending( op );
}

template < typename Cfg >
static task< void, Cfg > tc_awaits_later( task_ctx&, bool& after )
{
        co_await tc_later_sender{};
        after = true;
}

template < typename Cfg >
using tc_core_t = _promise_core_of< Cfg, typename task< void, Cfg >::_error_completions >;

template < typename Cfg, typename S >
using tc_awaitable_t = _task_awaitable<
    tc_core_t< Cfg >,
    void,
    connect_type< S, typename _task_awaitable_base< tc_core_t< Cfg >, void >::_receiver > >;

TEST_CASE_TEMPLATE(
    "task - the smallest awaitable is not trivially copyable, so it is built in place",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        // The receiver of its operation state points at it; a trivially copyable awaitable may be
        // returned from await_transform through a temporary.
        static_assert( !std::is_trivially_copyable_v< tc_awaitable_t< Cfg, tc_later_sender > > );
        static_assert( !std::is_trivially_copyable_v< tc_awaitable_t< Cfg, _just_stopped > > );
}

TEST_CASE_TEMPLATE(
    "task - the smallest awaitable is resumed through the object the frame holds",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        bool     after = false;

        auto op = tc_awaits_later< Cfg >( ctx, after ).connect( _dummy_receiver{} );
        op.start();
        ctx.core.run_once();
        CHECK_FALSE( after );
        tc_later_fire();
        ctx.core.run_once();
        CHECK( after );
}

template < typename Cfg >
static task< void, Cfg > tc_awaits_just( task_ctx&, bool& after )
{
        co_await ecor::just();
        after = true;
}

template < typename Cfg >
static task< void, Cfg > tc_awaits_just_stopped( task_ctx&, bool& after )
{
        co_await ecor::just_stopped();
        after = true;
}

TEST_CASE_TEMPLATE(
    "task - a value-less sender that completes inside start() reaches the task",
    Cfg,
    task_default_cfg,
    _owning_cfg )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        std::vector< std::string > log;
        bool                       after = false;

        SUBCASE( "set_value() resumes it" )
        {
                auto op = tc_awaits_just< Cfg >( ctx, after ).connect( js_log_recv{ &log } );
                op.start();
                while ( ctx.core.run_once() ) {
                }
                CHECK( after );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "set_stopped() ends it stopped" )
        {
                auto op =
                    tc_awaits_just_stopped< Cfg >( ctx, after ).connect( js_log_recv{ &log } );
                op.start();
                while ( ctx.core.run_once() ) {
                }
                CHECK_FALSE( after );
                CHECK( log == std::vector< std::string >{ "stopped" } );
        }
}

TEST_CASE( "_align_idx" )
{
        // Create a test buffer with known alignment
        alignas( 64 ) uint8_t test_buffer[256];

        // Test 1: Already aligned index
        {
                auto result = _align_idx( test_buffer, 0, 8 );
                CHECK( result == 0 );  // Should remain 0 as it's already aligned

                // Verify the actual pointer is aligned
                void const* ptr = test_buffer + result;
                CHECK( ( (uintptr_t) ptr % 8 ) == 0 );
        }

        // Test 2: Unaligned index that needs adjustment
        {
                auto result = _align_idx( test_buffer, 1, 8 );
                // Should round up to next 8-byte boundary
                void const* ptr = test_buffer + result;
                CHECK( ( (uintptr_t) ptr % 8 ) == 0 );
                CHECK( result >= 1 );  // Must be at least the input index
        }

        // Test 3: Various alignment requirements
        struct AlignTest
        {
                uint32_t    input_idx;
                std::size_t alignment;
        };

        std::vector< AlignTest > const tests = {
            { .input_idx = 0, .alignment = 1 },    // 1-byte alignment (should be no-op)
            { .input_idx = 1, .alignment = 1 },    // 1-byte alignment (should be no-op)
            { .input_idx = 42, .alignment = 1 },   // 1-byte alignment (should be no-op)
            { .input_idx = 1, .alignment = 2 },    // 2-byte alignment
            { .input_idx = 3, .alignment = 4 },    // 4-byte alignment
            { .input_idx = 5, .alignment = 8 },    // 8-byte alignment
            { .input_idx = 17, .alignment = 16 },  // 16-byte alignment
            { .input_idx = 33, .alignment = 32 },  // 32-byte alignment
            { .input_idx = 65, .alignment = 64 }   // 64-byte alignment
        };

        for ( auto test : tests ) {
                auto result = _align_idx( test_buffer, test.input_idx, test.alignment );

                // Check that result is properly aligned
                void const* ptr = test_buffer + result;
                CHECK( ( (uintptr_t) ptr % test.alignment ) == 0 );

                // Check that result is >= input (alignment never moves backwards)
                CHECK( result >= test.input_idx );

                // Check that the difference is less than alignment size
                CHECK( ( result - test.input_idx ) < test.alignment );
        }

        // Test 4: Edge case - index at end of buffer
        {
                auto result = _align_idx( test_buffer, 250, 8 );
                CHECK( result <= 256 );  // Should not exceed buffer size
                if ( result < 256 ) {
                        void const* ptr = test_buffer + result;
                        CHECK( ( (uintptr_t) ptr % 8 ) == 0 );
                }
        }

        // Test 5: Different index types
        {
                uint8_t const idx8    = 7;
                auto          result8 = _align_idx( test_buffer, idx8, 4 );
                CHECK( ( (uintptr_t) ( test_buffer + result8 ) % 4 ) == 0 );

                uint16_t const idx16    = 15;
                auto           result16 = _align_idx( test_buffer, idx16, 8 );
                CHECK( ( (uintptr_t) ( test_buffer + result16 ) % 8 ) == 0 );

                uint32_t const idx32    = 31;
                auto           result32 = _align_idx( test_buffer, idx32, 16 );
                CHECK( ( (uintptr_t) ( test_buffer + result32 ) % 16 ) == 0 );
        }
}

TEST_CASE( "_fits_in" )
{
        constexpr std::size_t max = std::numeric_limits< std::size_t >::max();

        CHECK( _fits_in( 0, 0, 0 ) );
        CHECK( _fits_in( 0, 8, 8 ) );
        CHECK( _fits_in( 3, 5, 8 ) );
        CHECK( _fits_in( 8, 0, 8 ) );
        CHECK_FALSE( _fits_in( 0, 9, 8 ) );
        CHECK_FALSE( _fits_in( 3, 6, 8 ) );
        CHECK_FALSE( _fits_in( 9, 0, 8 ) );

        // Offsets and sizes whose sum wraps around.
        CHECK( _fits_in( 0, max, max ) );
        CHECK( _fits_in( max, 0, max ) );
        CHECK_FALSE( _fits_in( 1, max, max ) );
        CHECK_FALSE( _fits_in( max, 1, max ) );
        CHECK_FALSE( _fits_in( max, 1, 8 ) );
        CHECK_FALSE( _fits_in( 1, max, 8 ) );
        CHECK_FALSE( _fits_in( 8, max - 7, 16 ) );
        CHECK_FALSE( _fits_in( 9, max - 7, 16 ) );

        static_assert( _fits_in( 2, 2, 4 ) && !_fits_in( 2, 3, 4 ) );
}

/// The elements of `range`, for a CAPTURE of a container doctest cannot print.
template < typename Range >
static std::string to_text( Range const& range )
{
        std::ostringstream os;
        os << '{';
        char const* separator = " ";
        for ( auto const& element : range ) {
                os << separator << +element;
                separator = ", ";
        }
        os << " }";
        return os.str();
}

TEST_CASE( "circular_buffer_memory" )
{
        alignas( std::max_align_t ) uint8_t buffer_storage[1024];

        std::span< uint8_t, 1024 > const buffer_span{ buffer_storage };
        using it = smallest_index_type< 1024 >;
        circular_buffer_memory< it, noop_base > mem{ buffer_span };

        // Test 1: Basic single allocation
        void* p1 = mem.allocate( 32, 8 );
        CHECK( p1 != nullptr );
        CHECK( ( (uintptr_t) p1 % 8 ) == 0 );

        // Test 2: Multiple allocations
        void* p2 = mem.allocate( 16, 4 );
        void* p3 = mem.allocate( 64, 16 );
        CHECK( p2 != nullptr );
        CHECK( p3 != nullptr );
        CHECK( ( (uintptr_t) p2 % 4 ) == 0 );
        CHECK( ( (uintptr_t) p3 % 16 ) == 0 );

        // Test 3: Deallocate middle block
        mem.deallocate( p2, 16, 4 );

        // Test 4: Allocate after deallocation (should not reuse space immediately due to circular
        // nature)
        void* p4 = mem.allocate( 8, 1 );
        CHECK( p4 != nullptr );

        // Test 5: Deallocate all
        mem.deallocate( p1, 32, 8 );
        mem.deallocate( p3, 64, 16 );
        mem.deallocate( p4, 8, 1 );

        // Test 6: Large allocation that should fail
        void const* large = mem.allocate( 2048, 1 );  // Larger than buffer
        CHECK( large == nullptr );
}


TEST_CASE( "circular_buffer_memory_alignment" )
{
        std::array< uint8_t, 512 >      buffer_storage;
        std::span< uint8_t, 512 > const buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 512 >, noop_base > mem{ buffer_span };

        // Test various alignment requirements
        std::vector< std::pair< void*, std::size_t > > ptrs;

        // Test alignments: 1, 2, 4, 8, 16, 32, 64
        for ( std::size_t align = 1; align <= 64; align *= 2 ) {
                void* p = mem.allocate( 8, align );
                CAPTURE( align );
                CHECK( p != nullptr );
                CHECK( ( (uintptr_t) p % align ) == 0 );
                ptrs.emplace_back( p, align );
        }

        // Clean up
        for ( auto [ptr, align] : ptrs )
                mem.deallocate( ptr, 8, align );
}

TEST_CASE( "circular_buffer_memory_wraparound" )
{
        std::array< uint8_t, 256 >      buffer_storage;
        std::span< uint8_t, 256 > const buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 256 >, noop_base > mem{ buffer_span };

        std::vector< void* > pointers;

        // Fill up most of the buffer with small allocations
        for ( int i = 0; i < 20; ++i ) {
                void* p = mem.allocate( 8, 1 );
                if ( p )
                        pointers.push_back( p );
        }

        // Should have allocated several blocks
        CHECK( pointers.size() > 5 );

        // Deallocate all blocks to free up space
        // The circular buffer will now have _next near the end
        for ( void* p : pointers )
                mem.deallocate( p, 8, 1 );

        // Try to allocate - should succeed and wrap around to beginning
        // since there's no space at the end but plenty at the start
        void* wrap_ptr = mem.allocate( 16, 1 );
        CHECK( wrap_ptr != nullptr );

        // Clean up
        mem.deallocate( wrap_ptr, 16, 1 );
}

TEST_CASE(
    "circular_buffer_memory - freeing the newest block gives back the blocks freed before it" )
{
        std::array< uint8_t, 64 >         buffer;
        circular_buffer_memory< uint8_t > mem{ std::span{ buffer } };

        void* older = mem.allocate( 8, 1 );
        REQUIRE( older );
        std::size_t const before = mem.used_bytes();
        void*             middle = mem.allocate( 8, 1 );
        void*             newest = mem.allocate( 8, 1 );
        REQUIRE( ( middle && newest ) );
        mem.deallocate( middle, 8, 1 );
        mem.deallocate( newest, 8, 1 );
        CHECK( mem.used_bytes() == before );

        void* again = mem.allocate( 8, 1 );
        CHECK( again == middle );
        mem.deallocate( again, 8, 1 );
        mem.deallocate( older, 8, 1 );
        CHECK( mem.used_bytes() == 0 );
}

TEST_CASE(
    "circular_buffer_memory - blocks freed in any order behind a live one come back together" )
{
        std::array< int, 3 > order{ 0, 1, 2 };
        do {
                CAPTURE( to_text( order ) );
                std::array< uint8_t, 64 >         buffer;
                circular_buffer_memory< uint8_t > mem{ std::span{ buffer } };

                void* older = mem.allocate( 8, 1 );
                REQUIRE( older );
                std::size_t const      before = mem.used_bytes();
                std::array< void*, 3 > middle{};
                for ( void*& p : middle ) {
                        p = mem.allocate( 8, 1 );
                        REQUIRE( p );
                }
                void* newest = mem.allocate( 8, 1 );
                REQUIRE( newest );

                for ( int i : order )
                        mem.deallocate( middle[i], 8, 1 );
                mem.deallocate( newest, 8, 1 );
                CHECK( mem.used_bytes() == before );

                void* again = mem.allocate( 8, 1 );
                CHECK( again == middle[0] );
                mem.deallocate( again, 8, 1 );
                mem.deallocate( older, 8, 1 );
                CHECK( mem.used_bytes() == 0 );
        } while ( std::next_permutation( order.begin(), order.end() ) );
}

TEST_CASE( "circular_buffer_memory - the oldest block goes while a freed one stands behind it" )
{
        std::array< uint8_t, 64 >         buffer;
        circular_buffer_memory< uint8_t > mem{ std::span{ buffer } };

        void* a = mem.allocate( 8, 1 );
        REQUIRE( a );
        std::size_t const one = mem.used_bytes();
        void*             b   = mem.allocate( 8, 1 );
        void*             c   = mem.allocate( 8, 1 );
        REQUIRE( ( b && c ) );
        mem.deallocate( b, 8, 1 );
        mem.deallocate( a, 8, 1 );
        CHECK( mem.used_bytes() == one );

        void* d = mem.allocate( 8, 1 );
        REQUIRE( d );
        CHECK( mem.used_bytes() == 2 * one );
        mem.deallocate( c, 8, 1 );
        mem.deallocate( d, 8, 1 );
        CHECK( mem.used_bytes() == 0 );
}

TEST_CASE( "circular_buffer_memory - a wrapped block freed before the newest one comes back" )
{
        std::array< uint8_t, 64 >         buffer;
        circular_buffer_memory< uint8_t > mem{ std::span{ buffer } };

        void* a = mem.allocate( 18, 1 );
        void* b = mem.allocate( 18, 1 );
        void* c = mem.allocate( 18, 1 );
        REQUIRE( ( a && b && c ) );
        mem.deallocate( a, 18, 1 );
        void* d = mem.allocate( 4, 1 );
        void* e = mem.allocate( 4, 1 );
        REQUIRE( ( d && e ) );
        REQUIRE( d < b );

        mem.deallocate( d, 4, 1 );
        mem.deallocate( e, 4, 1 );
        void* f = mem.allocate( 4, 1 );
        CHECK( f == d );

        mem.deallocate( f, 4, 1 );
        mem.deallocate( b, 18, 1 );
        mem.deallocate( c, 18, 1 );
        CHECK( mem.used_bytes() == 0 );
}

TEST_CASE( "circular_buffer_memory - a wrapped block that ends at the oldest one fills the ring" )
{
        // Three blocks of 18 bytes fill it exactly.
        std::array< uint8_t, 3 * ( 18 + sizeof( circular_buffer_memory< uint8_t >::_node ) ) >
                                          buffer;
        circular_buffer_memory< uint8_t > mem{ std::span{ buffer } };

        void* a = mem.allocate( 18, 1 );
        void* b = mem.allocate( 18, 1 );
        void* c = mem.allocate( 18, 1 );
        REQUIRE( ( a && b && c ) );
        mem.deallocate( a, 18, 1 );
        void* d = mem.allocate( 18, 1 );
        REQUIRE( d );
        CHECK( mem.allocate( 18, 1 ) == nullptr );
        CHECK( mem.allocate( 1, 1 ) == nullptr );
        CHECK( mem.used_bytes() == mem.capacity() );

        mem.deallocate( b, 18, 1 );
        void* e = mem.allocate( 18, 1 );
        CHECK( e == b );
}

TEST_CASE(
    "circular_buffer_memory - used_bytes() after the newest block of a wrapped ring goes first" )
{
        std::array< uint8_t, 64 >         buffer;
        circular_buffer_memory< uint8_t > mem{ std::span{ buffer } };

        void* a = mem.allocate( 18, 1 );
        void* b = mem.allocate( 18, 1 );
        void* c = mem.allocate( 18, 1 );
        REQUIRE( ( a && b && c ) );
        mem.deallocate( a, 18, 1 );
        void* d = mem.allocate( 8, 1 );
        REQUIRE( d );
        mem.deallocate( d, 8, 1 );
        CHECK( mem.used_bytes() >= 40 );
        CHECK( mem.used_bytes() <= mem.capacity() );

        mem.deallocate( b, 18, 1 );
        mem.deallocate( c, 18, 1 );
        CHECK( mem.used_bytes() == 0 );
}

TEST_CASE( "circular_buffer_memory - an index near the index type's maximum stays in the buffer" )
{
        alignas( 8 ) std::array< uint8_t, 250 >              buffer;
        circular_buffer_memory< smallest_index_type< 250 > > mem{ std::span{ buffer } };
        static_assert( std::same_as< smallest_index_type< 250 >, uint8_t > );

        REQUIRE( mem.allocate( 230, 8 ) );
        REQUIRE( mem.allocate( 1, 8 ) );
        void* p = mem.allocate( 1, 8 );
        void* q = mem.allocate( 1, 8 );
        for ( void* r : { p, q } )
                if ( r )
                        CHECK( static_cast< uint8_t* >( r ) + 1 <= buffer.data() + buffer.size() );
}

TEST_CASE( "circular_buffer_memory - a request larger than an int refuses rather than wraps" )
{
        alignas( 8 ) std::array< uint8_t, 64 > buffer;
        circular_buffer_memory< uint8_t >      mem{ std::span{ buffer } };

        CHECK( mem.allocate( ( std::size_t{ 1 } << 31 ) + 16, 1 ) == nullptr );
        if constexpr ( sizeof( std::size_t ) > 4 )
                CHECK( mem.allocate( ( std::size_t{ 1 } << 32 ) + 16, 1 ) == nullptr );
        void* p = mem.allocate( 16, 1 );
        REQUIRE( p );
        CHECK( mem.allocate( ( std::size_t{ 1 } << 31 ) + 16, 1 ) == nullptr );
        mem.deallocate( p, 16, 1 );
}

TEST_CASE( "circular_buffer_memory_wraparound_partial" )
{
        // FIFO pattern: allocate until full, free only the oldest blocks, then allocate again.
        // The buffer never becomes empty, so this exercises the wrap into the span in front of
        // the oldest live block rather than the empty-buffer path.
        std::array< uint8_t, 128 >                                      buffer_storage{};
        circular_buffer_memory< smallest_index_type< 128 >, noop_base > mem{
            std::span< uint8_t, 128 >{ buffer_storage } };

        std::vector< void* > ptrs;
        while ( void* p = mem.allocate( 24, 8 ) )
                ptrs.push_back( p );
        REQUIRE( ptrs.size() >= 2 );

        // Free the oldest block only; the rest stay live at the end of the buffer.
        mem.deallocate( ptrs.front(), 24, 8 );
        ptrs.erase( ptrs.begin() );

        void* reused = mem.allocate( 24, 8 );
        CHECK( reused != nullptr );

        if ( reused )
                mem.deallocate( reused, 24, 8 );
        for ( void* p : ptrs )
                mem.deallocate( p, 24, 8 );
        CHECK( mem.used_bytes() == 0 );
}

TEST_CASE( "circular_buffer_memory_fragmentation" )
{
        std::array< uint8_t, 512 > buffer_storage;
        std::span< uint8_t, 512 >  buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 512 >, noop_base > mem{ buffer_span };

        // Create fragmentation by allocating and deallocating alternating blocks
        std::vector< void* > keep_ptrs;
        std::vector< void* > dealloc_ptrs;

        // Allocate 10 blocks
        for ( int i = 0; i < 10; ++i ) {
                void* p = mem.allocate( 16, 4 );
                CHECK( p != nullptr );

                if ( i % 2 == 0 )
                        keep_ptrs.push_back( p );
                else
                        dealloc_ptrs.push_back( p );
        }

        // Deallocate every other block to create fragmentation
        for ( void* p : dealloc_ptrs )
                mem.deallocate( p, 16, 4 );

        // Try to allocate a larger block - might fail due to fragmentation
        void* large_block = mem.allocate( 80, 1 );
        // This might be nullptr due to fragmentation, which is expected

        // Clean up
        for ( void* p : keep_ptrs )
                mem.deallocate( p, 16, 4 );
        if ( large_block )
                mem.deallocate( large_block, 80, 1 );
}

TEST_CASE( "circular_buffer_memory_edge_cases" )
{
        std::array< uint8_t, 258 > buffer_storage;
        std::span< uint8_t, 258 >  buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 258 >, noop_base > mem{ buffer_span };

        // Test 1: Zero-size allocation
        void* zero_ptr = mem.allocate( 0, 1 );
        // Behavior may vary - could be nullptr or valid pointer

        // Test 2: Very large alignment
        void* aligned_ptr = mem.allocate( 8, 64 );
        if ( aligned_ptr ) {
                CHECK( ( (uintptr_t) aligned_ptr % 64 ) == 0 );
                mem.deallocate( aligned_ptr, 8, 64 );
        }

        // Test 3: Allocation that exactly fits remaining space
        // First, use up most space
        std::vector< void* > ptrs;
        while ( true ) {
                void* p = mem.allocate( 8, 1 );
                if ( !p )
                        break;
                CHECK( p <= buffer_storage.data() + buffer_storage.size() );
                ptrs.push_back( p );
        }

        // Clean up
        for ( void* p : ptrs )
                mem.deallocate( p, 8, 1 );

        if ( zero_ptr )
                mem.deallocate( zero_ptr, 0, 1 );
}

TEST_CASE( "circular_buffer_memory_double_deallocation" )
{
        std::array< uint8_t, 256 > buffer_storage;
        std::span< uint8_t, 256 >  buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 256 >, noop_base > mem{ buffer_span };

        void* p = mem.allocate( 32, 8 );
        CHECK( p != nullptr );

        // First deallocation - should be fine
        mem.deallocate( p, 32, 8 );

        // Second deallocation of same pointer - undefined behavior
        // We won't test this as it's incorrect usage, but just documenting
}

TEST_CASE( "circular_buffer_memory_different_sizes" )
{
        // Test different buffer sizes and their index types

        // Small buffer - should use uint8_t index
        {
                std::array< uint8_t, 200 > buffer_storage;
                std::span< uint8_t, 200 >  buffer_span{ buffer_storage };
                circular_buffer_memory< smallest_index_type< 200 >, noop_base > small_mem{
                    buffer_span };
                static_assert(
                    std::is_same_v< typename decltype( small_mem )::index_type, uint8_t > );

                void* p = small_mem.allocate( 32, 1 );
                CHECK( p != nullptr );
                small_mem.deallocate( p, 32, 1 );
        }

        // Medium buffer - should use uint16_t index
        {
                std::array< uint8_t, 50000 > buffer_storage;
                std::span< uint8_t, 50000 >  buffer_span{ buffer_storage };
                circular_buffer_memory< smallest_index_type< 50000 >, noop_base > med_mem{
                    buffer_span };
                static_assert(
                    std::is_same_v< typename decltype( med_mem )::index_type, uint16_t > );

                void* p = med_mem.allocate( 1000, 1 );
                CHECK( p != nullptr );
                med_mem.deallocate( p, 1000, 1 );
        }
}

TEST_CASE( "circular_buffer_memory_allocation_pattern" )
{
        std::array< uint8_t, 1024 > buffer_storage;
        std::span< uint8_t, 1024 >  buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 1024 >, noop_base > mem{ buffer_span };

        // Test allocation pattern and verify pointers are within buffer bounds
        std::vector< void* > ptrs;

        for ( int i = 0; i < 50; ++i ) {
                void* p = mem.allocate( 10, 2 );
                if ( p ) {
                        // Verify pointer is within buffer bounds
                        auto      buf_start = (uintptr_t) buffer_span.data();
                        uintptr_t buf_end   = buf_start + buffer_span.size();
                        auto      ptr_addr  = (uintptr_t) p;

                        CHECK( ptr_addr >= buf_start );
                        CHECK( ptr_addr < buf_end );

                        ptrs.push_back( p );
                }
        }

        // Deallocate in reverse order
        std::reverse( ptrs.begin(), ptrs.end() );
        for ( void* p : ptrs )
                mem.deallocate( p, 10, 2 );
}

static ecor::task< void > data_processor_f(
    task_ctx&,
    auto&               data_source,
    std::vector< int >& processed_numbers,
    int&                computation_result,
    auto&               message_source )
{
        int count = 0;
        while ( count < 3 ) {
                int value = co_await data_source.schedule();
                processed_numbers.push_back( value );
                computation_result += value * 2;  // Some computation
                count++;
        }

        // Signal completion by sending a message
        broadcast( message_source, []( auto& e ) {
                e.set_value( "data_processing_complete" );
        } );
};

static ecor::task< void > message_handler_f(
    task_ctx&,
    auto&                       message_source,
    std::vector< std::string >& processed_messages,
    bool&                       tasks_completed )
{
        int message_count = 0;
        while ( message_count < 4 ) {  // Expect 3 regular messages + 1 completion
                                       // message
                std::string msg = co_await message_source.schedule();
                processed_messages.push_back( msg );

                if ( msg == "data_processing_complete" )
                        tasks_completed = true;
                message_count++;
        }
};

static ecor::task< void > data_sender_f( task_ctx&, auto& message_source, auto& data_source )
{
        // Send some test data
        std::vector< int > test_data = { 10, 20, 30 };
        for ( int value : test_data ) {
                // Yield control to allow other tasks to run
                co_await message_source.schedule();  // Wait for any message to proceed
                broadcast( data_source, [&]( auto& e ) {
                        e.set_value( value );
                } );
        }
};

TEST_CASE( "task_coroutine_with_circular_buffer_memory" )
{
        // Use circular buffer memory instead of regular allocator
        std::array< uint8_t, 2048 > buffer_storage;
        std::span< uint8_t, 2048 >  buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 2048 >, noop_base > mem{ buffer_span };
        task_ctx                                                         ctx{ mem };

        // Create event sources for inter-task communication
        ll_source< unit, set_value_t( int ) >         data_source;
        ll_source< unit, set_value_t( std::string ) > message_source;

        // Shared state to verify task execution
        std::vector< int >         processed_numbers;
        std::vector< std::string > processed_messages;
        int                        computation_result = 0;
        bool                       tasks_completed    = false;


        // Start all tasks
        auto h1 = data_processor_f(
                      ctx, data_source, processed_numbers, computation_result, message_source )
                      .connect( _dummy_receiver{} );
        h1.start();
        auto h2 = message_handler_f( ctx, message_source, processed_messages, tasks_completed )
                      .connect( _dummy_receiver{} );
        h2.start();
        auto h3 = data_sender_f( ctx, message_source, data_source ).connect( _dummy_receiver{} );
        h3.start();

        // Test execution sequence
        ctx.core.run_n( 10 );  // Initialize tasks

        // Send initial messages to trigger data sender
        broadcast( message_source, []( auto& e ) {
                e.set_value( "start" );
        } );
        ctx.core.run_n( 10 );

        // Send more trigger messages to continue the sequence
        broadcast( message_source, []( auto& e ) {
                e.set_value( "continue1" );
        } );
        ctx.core.run_n( 10 );

        broadcast( message_source, []( auto& e ) {
                e.set_value( "continue2" );
        } );
        ctx.core.run_n( 10 );

        // Allow final processing
        ctx.core.run_n( 10 );

        // Verify the results
        CHECK( processed_numbers.size() == 3 );
        CHECK( processed_numbers[0] == 10 );
        CHECK( processed_numbers[1] == 20 );
        CHECK( processed_numbers[2] == 30 );

        CHECK( computation_result == 120 );  // (10 + 20 + 30) * 2 = 120

        CHECK( processed_messages.size() == 4 );
        CHECK( processed_messages[0] == "start" );
        CHECK( processed_messages[1] == "continue1" );
        CHECK( processed_messages[2] == "continue2" );
        CHECK( processed_messages[3] == "data_processing_complete" );

        CHECK( tasks_completed == true );
}

static ecor::task< void > stress_task(
    task_ctx&,
    int                 task_id,
    auto&               trigger,
    std::vector< int >& execution_order,
    int&                task_counter )
{
        // Wait for trigger
        // std::cout << "Task " << task_id << " waiting for trigger\n";
        [[maybe_unused]] int value = co_await trigger.schedule();
        execution_order.push_back( task_id );
        task_counter++;

        // Do some work that might allocate memory
        if ( task_id % 2 == 0 ) {
                // Even tasks wait for another trigger
                co_await trigger.schedule();
                execution_order.push_back( task_id + 100 );  // Mark second
                                                             // execution
        }
};

TEST_CASE( "task_coroutine_circular_buffer_memory_stress" )
{
        // Smaller buffer to test memory management under pressure
        std::array< uint8_t, 2048 > buffer_storage;
        std::span< uint8_t, 2048 >  buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 2048 >, noop_base > mem{ buffer_span };
        task_ctx                                                         ctx{ mem };

        ll_source< unit, set_value_t( int ) > trigger;
        std::vector< int >                    execution_order;
        int                                   task_counter = 0;


        // Create several tasks
        using C = connect_type< ecor::task< void >, _dummy_receiver >;
        std::list< C > tasks;
        for ( int i = 1; i <= 5; ++i )
                tasks.emplace_back( stress_task( ctx, i, trigger, execution_order, task_counter )
                                        .connect( _dummy_receiver{} ) );
        for ( C& c : tasks )
                c.start();

        // Run initial setup
        ctx.core.run_n( 10 );

        // Trigger all tasks
        broadcast( trigger, []( auto& e ) {
                e.set_value( 1 );
        } );
        ctx.core.run_n( 10 );

        // Trigger even tasks for second execution
        broadcast( trigger, []( auto& e ) {
                e.set_value( 2 );
        } );
        ctx.core.run_n( 10 );

        // Verify execution
        CHECK( task_counter >= 5 );  // All tasks executed at least once
        CHECK( execution_order.size() >= 5 );

        // Check that even tasks executed twice (they should have entries > 100)
        bool found_second_execution = false;
        for ( int val : execution_order ) {
                if ( val > 100 ) {
                        found_second_execution = true;
                        break;
                }
        }
        CHECK( found_second_execution );
}

// ============================================================================
// Circular Buffer Memory Stress Test
// ============================================================================

// Event types for stress testing
enum class event_type : uint8_t
{
        alloc,        // Allocation that should succeed
        dealloc,      // Deallocation
        failed_alloc  // Allocation that should fail (buffer full)
};

struct event
{
        event_type  type;
        std::size_t size;
        std::size_t align;
        int         id;
};

struct allocated_block
{
        void*       ptr;
        std::size_t size;
        std::size_t align;
        int         id;
};

static bool is_aligned( void* ptr, std::size_t alignment )
{
        return reinterpret_cast< std::uintptr_t >( ptr ) % alignment == 0;
}

// The bytes of a block start at a value that follows from its id and grow by seven, so that
// bytes moved within a block or from another block show.
static uint8_t first_block_byte( int id )
{
        return static_cast< uint8_t >( static_cast< unsigned >( id ) * 31U + 1U );
}

static void fill_block( allocated_block const& block )
{
        auto*   bytes = static_cast< uint8_t* >( block.ptr );
        uint8_t byte  = first_block_byte( block.id );
        for ( std::size_t i = 0; i < block.size; ++i ) {
                bytes[i] = byte;
                byte     = static_cast< uint8_t >( byte + 7 );
        }
}

static bool block_intact( allocated_block const& block )
{
        auto const* bytes = static_cast< uint8_t const* >( block.ptr );
        uint8_t     byte  = first_block_byte( block.id );
        for ( std::size_t i = 0; i < block.size; ++i ) {
                if ( bytes[i] != byte )
                        return false;
                byte = static_cast< uint8_t >( byte + 7 );
        }
        return true;
}

// Checks the ring against its live blocks, given in allocation order and filled by
// fill_block(). `max_align` is the largest alignment any block of the ring was allocated with.
// No link of the ring is followed: each header is read where a live block puts it, so a broken
// list cannot keep the test walking. The first thing found wrong ends the test case, since
// another call on such a ring may write anywhere.
template < typename IndexType, typename Base >
static void sanity_check_buffer(
    circular_buffer_memory< IndexType, Base >& buffer,
    std::span< uint8_t >                       buff_span,
    std::vector< allocated_block > const&      allocated_blocks,
    std::string const&                         context,
    std::size_t                                max_align )
{
        using buffer_type        = circular_buffer_memory< IndexType, Base >;
        std::size_t const npos   = buffer_type::npos;
        std::size_t const header = sizeof( typename buffer_type::_node );
        std::size_t const size   = buff_span.size();
        std::size_t const count  = allocated_blocks.size();
        std::size_t const first  = buffer._first;
        std::size_t const last   = buffer._last;
        std::size_t const next   = buffer._next;

        // Ends the test case with `what` unless `ok`.
        auto const expect = [&]( bool ok, auto const&... what ) {
                if ( ok )
                        return;
                std::ostringstream os;
                ( os << ... << what );
                FAIL( context << ": " << os.str() );
        };

        if ( count == 0 ) {
                expect( first == npos, "_first is ", first, " in an empty ring" );
                expect( last == npos, "_last is ", last, " in an empty ring" );
                expect( next == npos, "_next is ", next, " in an empty ring" );
                expect( buffer.used_bytes() == 0, "an empty ring has bytes in use" );
                return;
        }

        // 1. Each block lies in the buffer behind its header, aligned and with its bytes intact.
        auto const buff_start = reinterpret_cast< std::uintptr_t >( buff_span.data() );
        std::vector< std::size_t > at;  // Offset of each block's header.
        at.reserve( count );
        for ( auto const& block : allocated_blocks ) {
                auto const ptr_val = reinterpret_cast< std::uintptr_t >( block.ptr );
                expect(
                    ptr_val >= buff_start + header && ptr_val + block.size <= buff_start + size,
                    "Block ",
                    block.id,
                    " out of bounds" );
                at.push_back( ptr_val - buff_start - header );
                expect( is_aligned( block.ptr, block.align ), "Block ", block.id, " misaligned" );
                expect( block_intact( block ), "Block ", block.id, " was overwritten" );
        }

        // 2. Counted from the oldest block, the blocks follow each other in allocation order
        // and end within one lap. No two of them overlap then, headers included.
        std::size_t const origin = at.front();
        auto const        lap    = [&]( std::size_t idx ) {
                return idx >= origin ? idx - origin : idx + size - origin;
        };
        auto const lap_end = [&]( std::size_t i ) {
                return lap( at[i] ) + header + allocated_blocks[i].size;
        };
        for ( std::size_t i = 1; i < count; ++i )
                expect(
                    lap( at[i] ) >= lap_end( i - 1 ),
                    "Block ",
                    allocated_blocks[i].id,
                    " starts in front of the end of block ",
                    allocated_blocks[i - 1].id );
        expect( lap_end( count - 1 ) <= size, "the blocks take more than one lap" );

        // 3. Each header names the live block before it and the one after it, the latter
        // directly or through one gap marker that lies between the two.
        expect( first == at.front(), "_first is ", first, ", the oldest block at ", at.front() );
        expect( last == at.back(), "_last is ", last, ", the newest block at ", at.back() );
        for ( std::size_t i = 0; i < count; ++i ) {
                int const         id   = allocated_blocks[i].id;
                auto const        node = buffer._get_node( buff_span.data(), (IndexType) at[i] );
                std::size_t const prev = i == 0 ? npos : at[i - 1];
                std::size_t const succ = i + 1 == count ? npos : at[i + 1];
                expect(
                    node.prev_idx == prev,
                    "Block ",
                    id,
                    " has prev_idx ",
                    std::size_t{ node.prev_idx },
                    " in place of ",
                    prev );
                std::size_t const marker = node.next_idx;
                if ( marker == succ )
                        continue;
                expect(
                    succ != npos && marker <= size && size - marker >= header,
                    "Block ",
                    id,
                    " has next_idx ",
                    marker,
                    " in place of ",
                    succ );
                auto const m = buffer._get_node( buff_span.data(), (IndexType) marker );
                expect(
                    m.prev_idx == npos && m.next_idx == succ,
                    "the gap marker behind block ",
                    id,
                    " holds ",
                    std::size_t{ m.next_idx },
                    " and ",
                    std::size_t{ m.prev_idx },
                    " in place of ",
                    succ,
                    " and npos" );
                expect(
                    lap( marker ) >= lap_end( i ) && lap( marker ) + header <= lap( succ ),
                    "the gap marker behind block ",
                    id,
                    " lies outside the gap, at ",
                    marker );
        }

        // 4. Free space starts behind every block: at the newest block's end or at the header
        // of a block freed behind it. That header is less than an alignment away from the end,
        // or from the buffer's start when its block had wrapped.
        std::size_t const newest_end = at.back() + header + allocated_blocks.back().size;
        // Free space that starts at the oldest block is a lap away from it: the ring is full.
        std::size_t const lap_next = next > origin ? next - origin : next + size - origin;
        expect( next <= size, "_next lies outside the buffer, at ", next );
        expect(
            lap_next >= lap_end( count - 1 ),
            "free space starts inside the live blocks, at ",
            next );
        expect(
            next != origin || newest_end == origin,
            "free space starts at the oldest block, where no block ends" );
        expect(
            next >= newest_end ? next - newest_end < max_align : next < max_align,
            "free space starts at ",
            next,
            ", too far behind the newest block, which ends at ",
            newest_end );
        expect(
            buffer.used_bytes() == lap_next,
            "used_bytes() is ",
            buffer.used_bytes(),
            ", the oldest block and free space are ",
            lap_next,
            " apart" );
}

// Largest alignment an event of execute_event_f() may ask for.
static constexpr std::size_t max_event_align = 32;

template < typename Buffer >
static void execute_event_f(
    event const&                    event,
    int                             event_num,
    Buffer&                         buffer,
    std::span< uint8_t >            buff_span,
    std::vector< allocated_block >& allocated_blocks,
    std::map< int, std::size_t >&   id_to_index,
    int&                            next_id )
{
        std::string context = "Event " + std::to_string( event_num );

        if ( event.type == event_type::alloc ) {
                REQUIRE( event.align <= max_event_align );
                void* ptr = buffer.allocate( event.size, event.align );

                INFO( context << ": Allocation should succeed but got nullptr" );
                REQUIRE( ptr != nullptr );

                int id = event.id >= 0 ? event.id : next_id++;
                allocated_blocks.emplace_back( ptr, event.size, event.align, id );
                id_to_index[id] = allocated_blocks.size() - 1;
                fill_block( allocated_blocks.back() );

                INFO( context << ": After allocation " << id );
                sanity_check_buffer(
                    buffer, buff_span, allocated_blocks, context, max_event_align );
        } else if ( event.type == event_type::dealloc ) {
                INFO( context << ": Deallocation ID " << event.id << " not found" );
                REQUIRE( id_to_index.find( event.id ) != id_to_index.end() );

                std::size_t idx   = id_to_index[event.id];
                auto const& block = allocated_blocks[idx];

                buffer.deallocate( block.ptr, block.size, block.align );

                // Remove from tracking
                allocated_blocks.erase(
                    allocated_blocks.begin() + static_cast< std::ptrdiff_t >( idx ) );
                id_to_index.erase( event.id );

                // Update indices in map
                for ( auto& [id, index] : id_to_index )
                        if ( index > idx )
                                --index;

                INFO( context << ": After deallocation " << event.id );
                sanity_check_buffer(
                    buffer, buff_span, allocated_blocks, context, max_event_align );
        } else if ( event.type == event_type::failed_alloc ) {
                void* ptr = buffer.allocate( event.size, event.align );

                INFO( context << ": Allocation should fail but succeeded" );
                auto used = buffer.used_bytes();
                INFO( context << "Buffer usage: " << used << "/" << buff_span.size() );
                CHECK( ptr == nullptr );

                // State shouldn't change on failed allocation
                INFO( context << ": After failed allocation attempt" );
                sanity_check_buffer(
                    buffer, buff_span, allocated_blocks, context, max_event_align );
        }
};

// A ring over a buffer of its own. It keeps the live blocks in allocation order, each filled
// by fill_block(), and names a block by the offset of its data in the buffer. Every call checks
// the whole ring, that a new block lies where expected_place() says and that free space starts
// at expected_next.
template < typename IndexType, std::size_t N >
struct checked_ring
{
        using mem_type = circular_buffer_memory< IndexType, noop_base >;

        static constexpr std::size_t header    = sizeof( typename mem_type::_node );
        static constexpr std::size_t npos      = mem_type::npos;
        static constexpr std::size_t max_align = 64;
        // What alloc() returns when the ring has no room.
        static constexpr std::size_t refused = std::numeric_limits< std::size_t >::max();

        alignas( max_align ) std::array< uint8_t, N > storage;
        mem_type mem{ std::span< uint8_t, N >{ storage } };
        // In allocation order.
        std::vector< allocated_block > live;
        // For each live block, the header of the latest block allocated while it was the newest
        // one: where free space starts once it is the newest one again.
        std::vector< std::size_t > behind;
        std::size_t                expected_next = npos;
        int                        next_id       = 0;
        int                        calls         = 0;
        // True during a call and for good once a check has failed in one: the ring is not
        // called again then, since it may write anywhere.
        bool failed = false;

        checked_ring()
        {
                storage.fill( 0xEE );
        }

        checked_ring( checked_ring const& )            = delete;
        checked_ring& operator=( checked_ring const& ) = delete;

        [[nodiscard]] std::size_t first() const
        {
                return mem._first;
        }

        [[nodiscard]] std::size_t last() const
        {
                return mem._last;
        }

        [[nodiscard]] std::size_t next() const
        {
                return mem._next;
        }

        [[nodiscard]] std::size_t used() const
        {
                return mem.used_bytes();
        }

        [[nodiscard]] std::size_t offset_of( allocated_block const& block ) const
        {
                return static_cast< std::size_t >(
                    static_cast< uint8_t const* >( block.ptr ) - storage.data() );
        }

        // Offset of the data of a new block: behind the newest block where it fits in front of
        // the buffer's end or, in a wrapped ring, of the oldest block; else at the buffer's
        // start, in front of the oldest block; `refused` where it fits neither.
        [[nodiscard]] std::size_t expected_place( std::size_t size, std::size_t align ) const
        {
                auto const place = [&]( std::size_t from, std::size_t limit ) {
                        std::size_t const data = ( from + header + align - 1 ) / align * align;
                        return data <= limit && limit - data >= size ? data : refused;
                };
                if ( live.empty() )
                        return place( 0, N );
                std::size_t const oldest = offset_of( live.front() ) - header;
                if ( oldest >= expected_next )
                        return place( expected_next, oldest );
                std::size_t const data = place( expected_next, N );
                return data != refused ? data : place( 0, oldest );
        }

        // Offset of the new block's data, `refused` when the ring has no room.
        std::size_t alloc( std::size_t size, std::size_t align = 1 )
        {
                std::string const context = enter();
                REQUIRE_MESSAGE(
                    align <= max_align,
                    context << ": the storage is aligned for no more than max_align" );
                std::size_t const expected = expected_place( size, align );
                std::array const  before{ first(), last(), next() };
                void*             p  = mem.allocate( size, align );
                std::size_t       at = refused;
                if ( p ) {
                        auto const addr  = reinterpret_cast< std::uintptr_t >( p );
                        auto const start = reinterpret_cast< std::uintptr_t >( storage.data() );
                        REQUIRE_MESSAGE(
                            ( addr >= start + header && addr + size <= start + N ),
                            context << ": the block lies outside the buffer" );
                        at = addr - start;
                        if ( !live.empty() )
                                behind.back() = at - header;
                        live.emplace_back( p, size, align, next_id++ );
                        behind.push_back( npos );
                        fill_block( live.back() );
                        expected_next = at + size;
                } else {
                        REQUIRE_MESSAGE(
                            ( before == std::array{ first(), last(), next() } ),
                            context << ": a refused request changed the ring" );
                }
                REQUIRE_MESSAGE(
                    at == expected,
                    context << ": the block is not where the ring is expected to put it" );
                leave( context );
                return at;
        }

        // Frees the block whose data starts at offset `at`.
        void release( std::size_t at )
        {
                std::string const context = enter();
                auto const        it      = std::ranges::find_if( live, [&]( auto const& block ) {
                        return offset_of( block ) == at;
                } );
                REQUIRE_MESSAGE( it != live.end(), context << ": no live block at " << at );
                REQUIRE_MESSAGE(
                    block_intact( *it ), context << ": Block " << it->id << " was overwritten" );
                // What its user leaves in a block must not matter to the ring.
                std::memset( it->ptr, it->id % 2 == 0 ? 0x00 : 0xFF, it->size );
                mem.deallocate( it->ptr, it->size, it->align );

                bool const newest = it + 1 == live.end();
                behind.erase( behind.begin() + ( it - live.begin() ) );
                live.erase( it );
                if ( live.empty() )
                        expected_next = npos;
                else if ( newest )
                        expected_next = behind.back();
                leave( context );
        }

private:
        // Names the call in the messages of its checks.
        std::string enter()
        {
                std::string context = "call " + std::to_string( ++calls );
                REQUIRE_MESSAGE( !failed, context << ": the ring has failed a check before" );
                failed = true;
                return context;
        }

        void leave( std::string const& context )
        {
                sanity_check_buffer( mem, storage, live, context, max_align );
                REQUIRE_MESSAGE(
                    next() == expected_next,
                    context << ": free space does not start where it is expected to" );
                failed = false;
        }
};

// One way for a block to go. `count` blocks of eight bytes with their header are allocated
// into a ring of 64 bytes, at 0, 8, 16 and so on, and the ones numbered in `freed` go in that
// order. The ring's _first, _last and _next and its used bytes are expected afterwards.
struct free_case
{
        std::string                what;
        std::size_t                count;
        std::vector< std::size_t > freed;
        std::size_t                first;
        std::size_t                last;
        std::size_t                next;
        std::size_t                used;
};

TEST_CASE( "circular_buffer_memory - each way a block goes leaves the ring as expected" )
{
        using ring_type                    = checked_ring< uint8_t, 64 >;
        static constexpr std::size_t   non = ring_type::npos;
        std::vector< free_case > const cases{
            { "the only block", 1, { 0 }, non, non, non, 0 },
            { "the newest block, the oldest one in front of it", 2, { 1 }, 0, 0, 8, 8 },
            { "the oldest block, the newest one behind it", 2, { 0 }, 8, 8, 16, 8 },
            { "the newest block of three", 3, { 2 }, 0, 8, 16, 16 },
            { "a block between two live ones", 3, { 1 }, 0, 16, 24, 24 },
            { "a block with a freed one in front of it", 4, { 1, 2 }, 0, 24, 32, 32 },
            { "a block with a freed one behind it", 4, { 2, 1 }, 0, 24, 32, 32 },
            { "a block with freed ones on both sides", 5, { 1, 3, 2 }, 0, 32, 40, 40 },
            { "the newest block with a freed one in front of it", 3, { 1, 2 }, 0, 0, 8, 8 },
            { "the newest block with three freed ones in front of it",
              5,
              { 2, 1, 3, 4 },
              0,
              0,
              8,
              8 },
            { "the newest block with a freed one further in front", 5, { 1, 4 }, 0, 24, 32, 32 },
            { "the oldest block with a freed one behind it", 4, { 1, 0 }, 16, 24, 32, 16 },
            { "the oldest block with a freed one further behind", 5, { 2, 0 }, 8, 32, 40, 32 },
            { "the oldest block with freed ones up to the newest", 4, { 1, 2, 0 }, 24, 24, 32, 8 },
            { "the newest block once the oldest one went with a freed one behind it",
              4,
              { 1, 0, 3 },
              16,
              16,
              24,
              8 },
            { "the last block left", 3, { 1, 0, 2 }, non, non, non, 0 },
            { "every block, the newest first", 4, { 3, 2, 1, 0 }, non, non, non, 0 },
            { "every block, the oldest first", 4, { 0, 1, 2, 3 }, non, non, non, 0 },
        };

        for ( auto const& c : cases ) {
                CAPTURE( c.what );
                ring_type ring;
                for ( std::size_t i = 0; i < c.count; ++i )
                        REQUIRE( ring.alloc( 6 ) == 8 * i + 2 );
                for ( std::size_t const i : c.freed )
                        ring.release( 8 * i + 2 );

                CHECK( ring.first() == c.first );
                CHECK( ring.last() == c.last );
                CHECK( ring.next() == c.next );
                CHECK( ring.used() == c.used );
                // The next block starts where free space does.
                CHECK( ring.alloc( 6 ) == ( c.next == non ? 0 : c.next ) + 2 );
        }
}

// Frees the blocks of `ring` that `order` names by their place among its live blocks, which
// lie one behind the other with no freed block in between. After each free, the ring's oldest
// and newest blocks are the ones left and free space starts at the first block freed behind
// the newest one. With `probing`, a block like that freed one is then allocated, has to get
// the same memory, and is freed again.
template < typename Ring >
static void free_in_order( Ring& ring, std::vector< std::size_t > const& order, bool probing )
{
        std::vector< allocated_block > const blocks    = ring.live;
        auto const                           header_of = [&]( std::size_t i ) {
                return ring.offset_of( blocks[i] ) - Ring::header;
        };

        // Where one more byte goes while the newest of the blocks is live.
        std::size_t behind_all = Ring::refused;
        if ( probing ) {
                behind_all = ring.alloc( 1 );
                REQUIRE( behind_all != Ring::refused );
                ring.release( behind_all );
        }
        // Where free space starts until the newest of the blocks goes.
        std::size_t const end = ring.next();

        std::vector< bool > live( blocks.size(), true );
        for ( std::size_t const i : order ) {
                CAPTURE( i );
                ring.release( ring.offset_of( blocks[i] ) );
                live[i] = false;

                auto const oldest =
                    static_cast< std::size_t >( std::ranges::find( live, true ) - live.begin() );
                if ( oldest == live.size() ) {
                        CHECK( ring.first() == Ring::npos );
                        CHECK( ring.last() == Ring::npos );
                        CHECK( ring.next() == Ring::npos );
                        CHECK( ring.used() == 0 );
                        if ( probing ) {
                                CHECK( ring.alloc( 1 ) == Ring::header );
                                ring.release( Ring::header );
                        }
                        continue;
                }
                auto const newest = static_cast< std::size_t >(
                    live.rend() - std::ranges::find( live.rbegin(), live.rend(), true ) - 1 );
                bool const        behind_newest = newest + 1 == blocks.size();
                std::size_t const first         = header_of( oldest );
                std::size_t const last          = header_of( newest );
                std::size_t const next          = behind_newest ? end : header_of( newest + 1 );
                CHECK( ring.first() == first );
                CHECK( ring.last() == last );
                CHECK( ring.next() == next );
                CHECK(
                    ring.used() ==
                    ( next > first ? next - first : ring.storage.size() - first + next ) );
                if ( !probing )
                        continue;

                std::size_t probe = Ring::refused;
                if ( behind_newest ) {
                        probe = ring.alloc( 1 );
                        CHECK( probe == behind_all );
                } else {
                        auto const& freed = blocks[newest + 1];
                        probe             = ring.alloc( freed.size, freed.align );
                        CHECK( probe == ring.offset_of( freed ) );
                }
                if ( probe != Ring::refused )
                        ring.release( probe );
                CHECK( ring.first() == first );
                CHECK( ring.last() == last );
                CHECK( ring.next() == next );
        }
}

// A ring of unaligned blocks that take `slot` bytes each with their header, so that the number
// of blocks allocated before a block says where it lies. A test keeps up to `blocks` of them
// live and needs one slot more.
template < typename IndexType, std::size_t Size, std::size_t Slot, std::size_t Blocks >
struct ring_slots
{
        using index_type = IndexType;

        static constexpr std::size_t size   = Size;
        static constexpr std::size_t slot   = Slot;
        static constexpr std::size_t blocks = Blocks;
};

// The last slot ends at the buffer's end.
using slots_u8 = ring_slots< uint8_t, 64, 8, 5 >;
// The four bytes behind the last slot are too few for a block.
using slots_u8_tail = ring_slots< uint8_t, 100, 16, 4 >;
// One byte of data in each block.
using slots_u8_small = ring_slots< uint8_t, 15, 3, 4 >;
// The last slot ends at npos.
using slots_u8_max  = ring_slots< uint8_t, 255, 17, 4 >;
using slots_u16     = ring_slots< uint16_t, 300, 30, 4 >;
using slots_u16_max = ring_slots< uint16_t, 65535, 13107, 3 >;
using slots_u32     = ring_slots< uint32_t, 128, 16, 4 >;
// The last slot starts above the largest 16-bit index.
using slots_u32_large = ring_slots< uint32_t, 80000, 13200, 3 >;

TEST_CASE_TEMPLATE(
    "circular_buffer_memory - blocks freed in any order leave free space behind the newest one",
    Slots,
    slots_u8,
    slots_u8_tail,
    slots_u8_small,
    slots_u8_max,
    slots_u16,
    slots_u16_max,
    slots_u32,
    slots_u32_large )
{
        using ring_type         = checked_ring< typename Slots::index_type, Slots::size >;
        std::size_t const slot  = Slots::slot;
        std::size_t const slots = Slots::size / slot;
        std::size_t const data  = slot - ring_type::header;
        static_assert( Slots::blocks + 1 <= Slots::size / Slots::slot );

        // Header of the block allocated behind the one whose header is at `at`.
        auto const behind = [&]( std::size_t at ) {
                return at + 2 * slot <= Slots::size ? at + slot : 0;
        };

        // The oldest block lies in the slot `rotation`. With the last slots, the blocks behind
        // it or the next one to allocate wrap; the slots skipped behave as the second one.
        for ( std::size_t rotation = 0; rotation < slots; ++rotation ) {
                if ( rotation > 1 && rotation + Slots::blocks + 1 < slots )
                        continue;
                for ( std::size_t count = 1; count <= Slots::blocks; ++count ) {
                        std::vector< std::size_t > order( count );
                        std::iota( order.begin(), order.end(), std::size_t{ 0 } );
                        do {
                                for ( bool const probing : { false, true } ) {
                                        CAPTURE( rotation );
                                        CAPTURE( to_text( order ) );
                                        CAPTURE( probing );
                                        ring_type ring;

                                        for ( std::size_t i = 0; i < rotation; ++i )
                                                REQUIRE(
                                                    ring.alloc( data ) == i * slot + ring.header );
                                        std::size_t at = rotation * slot;
                                        REQUIRE( ring.alloc( data ) == at + ring.header );
                                        for ( std::size_t i = 0; i < rotation; ++i )
                                                ring.release( i * slot + ring.header );
                                        for ( std::size_t i = 1; i < count; ++i ) {
                                                at = behind( at );
                                                REQUIRE( ring.alloc( data ) == at + ring.header );
                                        }

                                        free_in_order( ring, order, probing );
                                }
                        } while ( std::next_permutation( order.begin(), order.end() ) );
                }
        }
}

// Size and alignment of a block.
struct block_shape
{
        std::size_t size;
        std::size_t align;
};

TEST_CASE_TEMPLATE(
    "circular_buffer_memory - aligned blocks freed in any order leave free space behind the "
    "newest one",
    Index,
    uint8_t,
    uint16_t,
    uint32_t )
{
        using ring_type = checked_ring< Index, 250 >;
        std::vector< std::vector< block_shape > > const sets{
            { { 3, 1 }, { 4, 8 }, { 1, 1 }, { 8, 16 }, { 5, 64 } },
            { { 6, 2 }, { 1, 1 }, { 9, 32 }, { 2, 4 } },
        };

        // Size of a block that goes once the first block of a set lies behind it. With the
        // largest, the blocks of a set wrap, at another block for each index type.
        for ( std::size_t const filler : { 0U, 7U, 215U } ) {
                for ( auto const& shapes : sets ) {
                        std::vector< std::size_t > order( shapes.size() );
                        std::iota( order.begin(), order.end(), std::size_t{ 0 } );
                        do {
                                for ( bool const probing : { false, true } ) {
                                        CAPTURE( filler );
                                        CAPTURE( shapes.size() );
                                        CAPTURE( to_text( order ) );
                                        CAPTURE( probing );
                                        ring_type ring;

                                        if ( filler != 0 )
                                                REQUIRE( ring.alloc( filler ) == ring.header );
                                        for ( std::size_t i = 0; i < shapes.size(); ++i ) {
                                                REQUIRE(
                                                    ring.alloc( shapes[i].size, shapes[i].align ) !=
                                                    ring.refused );
                                                if ( filler != 0 && i == 0 )
                                                        ring.release( ring.header );
                                        }
                                        if ( filler == 215 )
                                                REQUIRE(
                                                    ring.offset_of( ring.live.back() ) <
                                                    ring.offset_of( ring.live.front() ) );

                                        free_in_order( ring, order, probing );
                                }
                        } while ( std::next_permutation( order.begin(), order.end() ) );
                }
        }
}

TEST_CASE( "circular_buffer_memory - what a freed block gives back in front of an aligned one" )
{
        checked_ring< uint8_t, 200 > ring;

        // In brackets, the bytes a block takes with its header.
        CHECK( ring.alloc( 3, 1 ) == 2 );    // [0, 5)
        CHECK( ring.alloc( 4, 8 ) == 8 );    // [6, 12)
        CHECK( ring.alloc( 1, 1 ) == 14 );   // [12, 15)
        CHECK( ring.alloc( 8, 16 ) == 32 );  // [30, 40)
        CHECK( ring.alloc( 2, 2 ) == 42 );   // [40, 44)
        CHECK( ring.alloc( 5, 64 ) == 64 );  // [62, 69)
        CHECK( ring.alloc( 1, 4 ) == 72 );   // [70, 73)
        CHECK( ring.alloc( 1, 32 ) == 96 );  // [94, 97)
        CHECK( ring.used() == 97 );

        // The newest block gives back its header and its data, not the padding in front of
        // them.
        ring.release( 96 );
        CHECK( ring.next() == 94 );
        CHECK( ring.used() == 94 );
        CHECK( ring.alloc( 1, 1 ) == 96 );
        ring.release( 96 );
        CHECK( ring.alloc( 1, 32 ) == 96 );

        // The padding comes back once the block in front of it went first.
        ring.release( 72 );
        ring.release( 96 );
        CHECK( ring.next() == 70 );
        CHECK( ring.used() == 70 );
        CHECK( ring.alloc( 1, 1 ) == 72 );
        ring.release( 72 );

        // Free space starts at the first header freed behind [12, 15), not at 15.
        ring.release( 42 );
        ring.release( 32 );
        ring.release( 64 );
        CHECK( ring.last() == 12 );
        CHECK( ring.next() == 30 );
        CHECK( ring.used() == 30 );
        CHECK( ring.alloc( 1, 1 ) == 32 );
        ring.release( 32 );
        CHECK( ring.alloc( 8, 16 ) == 32 );
        ring.release( 32 );
        CHECK( ring.next() == 30 );

        // A block aligned further than the one freed there takes its padding along.
        CHECK( ring.alloc( 5, 64 ) == 64 );
        ring.release( 64 );
        CHECK( ring.next() == 62 );
        CHECK( ring.alloc( 1, 1 ) == 64 );
        ring.release( 64 );
        CHECK( ring.used() == 62 );

        ring.release( 8 );
        ring.release( 14 );
        CHECK( ring.last() == 0 );
        CHECK( ring.next() == 6 );
        CHECK( ring.alloc( 1, 1 ) == 8 );
        ring.release( 8 );
        ring.release( 2 );
        CHECK( ring.used() == 0 );
}

TEST_CASE(
    "circular_buffer_memory - a gap marker at the buffer's start gives the wrapped blocks "
    "back" )
{
        checked_ring< uint8_t, 64 > ring;

        // In brackets, the bytes a block takes with its header.
        CHECK( ring.alloc( 30 ) == 2 );   // [0, 32)
        CHECK( ring.alloc( 20 ) == 34 );  // [32, 54)
        ring.release( 2 );
        CHECK( ring.alloc( 6 ) == 56 );  // [54, 62)
        CHECK( ring.alloc( 6 ) == 2 );   // [0, 8)
        CHECK( ring.alloc( 6 ) == 10 );  // [8, 16)
        CHECK( ring.used() == 48 );

        // [0, 8) goes while the newer [8, 16) and the older blocks at the buffer's end live.
        ring.release( 2 );
        CHECK( ring.used() == 48 );
        ring.release( 10 );
        CHECK( ring.first() == 32 );
        CHECK( ring.last() == 54 );
        CHECK( ring.next() == 0 );
        CHECK( ring.used() == 32 );

        // All of [0, 32) is free again.
        CHECK( ring.alloc( 31 ) == ring.refused );
        CHECK( ring.alloc( 30 ) == 2 );
        CHECK( ring.used() == 64 );
        ring.release( 2 );
        CHECK( ring.next() == 0 );

        // With [54, 62) gone, free space starts in front of the buffer's end again.
        ring.release( 56 );
        CHECK( ring.last() == 32 );
        CHECK( ring.next() == 54 );
        CHECK( ring.used() == 22 );
        CHECK( ring.alloc( 8 ) == 56 );  // [54, 64)
        CHECK( ring.next() == 64 );
        CHECK( ring.alloc( 0 ) == 2 );  // [0, 2)
        CHECK( ring.used() == 34 );

        ring.release( 34 );
        ring.release( 56 );
        CHECK( ring.first() == 0 );
        CHECK( ring.used() == 2 );
        ring.release( 2 );
        CHECK( ring.used() == 0 );
}

TEST_CASE( "circular_buffer_memory - a full ring takes a block for each one it gives back" )
{
        checked_ring< uint8_t, 64 > ring;

        for ( std::size_t i = 0; i < 8; ++i )
                CHECK( ring.alloc( 6 ) == 8 * i + 2 );
        CHECK( ring.next() == 64 );
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 0 ) == ring.refused );

        // A block between two live ones gives nothing back.
        ring.release( 26 );
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 0 ) == ring.refused );

        // The newest one gives back its slot.
        ring.release( 58 );
        CHECK( ring.next() == 56 );
        CHECK( ring.used() == 56 );
        CHECK( ring.alloc( 7 ) == ring.refused );
        CHECK( ring.alloc( 6 ) == 58 );
        CHECK( ring.next() == 64 );

        // The oldest one makes room at the buffer's start, where the ring is full again once
        // free space starts at the oldest block.
        ring.release( 2 );
        CHECK( ring.first() == 8 );
        CHECK( ring.used() == 56 );
        CHECK( ring.alloc( 7 ) == ring.refused );
        CHECK( ring.alloc( 6 ) == 2 );
        CHECK( ring.next() == 8 );
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 0 ) == ring.refused );

        // The same in the wrapped ring: the newest block, then the oldest.
        ring.release( 2 );
        CHECK( ring.next() == 0 );
        CHECK( ring.used() == 56 );
        CHECK( ring.alloc( 6 ) == 2 );
        ring.release( 10 );
        CHECK( ring.first() == 16 );
        CHECK( ring.used() == 56 );
        CHECK( ring.alloc( 6 ) == 10 );
        CHECK( ring.next() == 16 );
        CHECK( ring.used() == 64 );

        // The blocks between the oldest one and the wrapped ones give nothing back until the
        // oldest one goes.
        for ( std::size_t const at : { 34U, 50U, 42U, 58U } )
                ring.release( at );
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 0 ) == ring.refused );
        ring.release( 18 );
        CHECK( ring.first() == 0 );
        CHECK( ring.next() == 16 );
        CHECK( ring.used() == 16 );
        CHECK( ring.alloc( 47 ) == ring.refused );
        CHECK( ring.alloc( 46 ) == 18 );  // [16, 64)
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 0 ) == ring.refused );

        ring.release( 2 );
        ring.release( 18 );
        ring.release( 10 );
        CHECK( ring.used() == 0 );
}

TEST_CASE_TEMPLATE(
    "circular_buffer_memory - a buffer as large as its index type allows",
    Index,
    uint8_t,
    uint16_t )
{
        constexpr std::size_t size = std::numeric_limits< Index >::max();
        using ring_type            = checked_ring< Index, size >;
        ring_type         ring;
        std::size_t const header = ring.header;
        std::size_t const half   = size / 2;

        // One block takes the buffer, and free space starts at npos.
        CHECK( ring.alloc( size - header ) == header );
        CHECK( ring.next() == ring.npos );
        CHECK( ring.used() == size );
        CHECK( ring.alloc( 0 ) == ring.refused );
        ring.release( header );
        CHECK( ring.used() == 0 );

        // The ring is not empty while free space starts at npos behind a live block.
        CHECK( ring.alloc( half - header ) == header );
        CHECK( ring.alloc( size - half - header ) == half + header );
        CHECK( ring.next() == ring.npos );
        CHECK( ring.alloc( 0 ) == ring.refused );
        ring.release( header );
        CHECK( ring.first() == half );
        CHECK( ring.next() == ring.npos );
        CHECK( ring.used() == size - half );

        // Blocks wrap from there and come back.
        CHECK( ring.alloc( 10 ) == header );
        CHECK( ring.alloc( 10 ) == 2 * header + 10 );
        CHECK( ring.used() == size - half + 2 * ( header + 10 ) );
        ring.release( header );
        ring.release( 2 * header + 10 );
        CHECK( ring.next() == 0 );
        CHECK( ring.used() == size - half );
        ring.release( half + header );
        CHECK( ring.used() == 0 );

        // A block without data whose header ends at npos.
        CHECK( ring.alloc( size - 2 * header ) == header );
        CHECK( ring.alloc( 0 ) == size );
        CHECK( ring.last() == size - header );
        CHECK( ring.next() == ring.npos );
        ring.release( size );
        CHECK( ring.next() == size - header );
        CHECK( ring.alloc( 0 ) == size );
        ring.release( header );
        CHECK( ring.first() == size - header );
        CHECK( ring.used() == header );
        ring.release( size );
        CHECK( ring.used() == 0 );
}

TEST_CASE_TEMPLATE(
    "circular_buffer_memory - buffers of one header and of two",
    Index,
    uint8_t,
    uint16_t,
    uint32_t )
{
        static constexpr std::size_t header = 2 * sizeof( Index );

        checked_ring< Index, header - 1 > too_small;
        CHECK( too_small.alloc( 0 ) == too_small.refused );

        checked_ring< Index, header > one;
        CHECK( one.alloc( 1 ) == one.refused );
        CHECK( one.alloc( 0 ) == header );
        CHECK( one.used() == header );
        CHECK( one.alloc( 0 ) == one.refused );
        one.release( header );
        CHECK( one.alloc( 0 ) == header );
        one.release( header );
        CHECK( one.used() == 0 );

        // Two headers and one byte.
        checked_ring< Index, 2 * header + 1 > ring;
        CHECK( ring.alloc( header + 2 ) == ring.refused );
        CHECK( ring.alloc( header + 1 ) == header );
        CHECK( ring.used() == 2 * header + 1 );
        CHECK( ring.alloc( 0 ) == ring.refused );
        ring.release( header );

        CHECK( ring.alloc( 1 ) == header );
        CHECK( ring.alloc( 0 ) == 2 * header + 1 );
        CHECK( ring.next() == 2 * header + 1 );
        CHECK( ring.alloc( 0 ) == ring.refused );

        // The header of the wrapped block ends one byte in front of the oldest block.
        ring.release( header );
        CHECK( ring.alloc( 0 ) == header );
        CHECK( ring.next() == header );
        CHECK( ring.used() == 2 * header );
        CHECK( ring.alloc( 0 ) == ring.refused );

        ring.release( 2 * header + 1 );
        CHECK( ring.first() == 0 );
        CHECK( ring.used() == header );
        CHECK( ring.alloc( 2 ) == ring.refused );
        CHECK( ring.alloc( 1 ) == 2 * header );
        CHECK( ring.used() == 2 * header + 1 );
        ring.release( 2 * header );
        ring.release( header );
        CHECK( ring.used() == 0 );
}

TEST_CASE_TEMPLATE(
    "circular_buffer_memory - short-lived blocks behind a long-lived one get the same memory "
    "every round",
    Index,
    uint8_t,
    uint16_t,
    uint32_t )
{
        using ring_type = checked_ring< Index, 128 >;
        static constexpr std::array< block_shape, 4 > shapes{
            { { 5, 1 }, { 12, 4 }, { 1, 1 }, { 8, 8 } } };
        static constexpr std::size_t long_lived_size = 16;

        // Allocates the first `order.size()` shapes behind a long-lived block and frees them in
        // `order`, round after round. With `wrapping`, only the first of them fits in front of
        // the buffer's end. With `reordering`, each round frees in the next permutation.
        auto const run = [&]( std::vector< std::size_t > order, bool wrapping, bool reordering ) {
                CAPTURE( to_text( order ) );
                CAPTURE( wrapping );
                CAPTURE( reordering );
                ring_type   ring;
                std::size_t long_lived = ring_type::refused;
                if ( wrapping ) {
                        // The long-lived block and the first short-lived one end six bytes in
                        // front of the buffer's end.
                        std::size_t const filler = ring.alloc(
                            128 - 3 * ring.header - long_lived_size - shapes[0].size - 6 );
                        long_lived = ring.alloc( long_lived_size );
                        ring.release( filler );
                } else {
                        long_lived = ring.alloc( long_lived_size, 8 );
                }
                REQUIRE( long_lived != ring.refused );
                std::size_t const used = ring.used();

                std::vector< std::size_t > first_round;
                int const                  rounds = reordering ? 50 : 10;
                for ( int round = 0; round < rounds; ++round ) {
                        CAPTURE( round );
                        std::vector< std::size_t > at;
                        for ( std::size_t i = 0; i < order.size(); ++i )
                                at.push_back( ring.alloc( shapes[i].size, shapes[i].align ) );
                        if ( round == 0 ) {
                                first_round = at;
                                REQUIRE( std::ranges::count( at, ring.refused ) == 0 );
                                REQUIRE( at[0] > long_lived );
                                REQUIRE( ( at[1] < long_lived ) == wrapping );
                        }
                        REQUIRE( at == first_round );
                        for ( std::size_t const i : order )
                                ring.release( at[i] );
                        REQUIRE( ring.used() == used );
                        if ( reordering )
                                std::next_permutation( order.begin(), order.end() );
                }
        };

        for ( bool const wrapping : { false, true } ) {
                for ( std::size_t count = 2; count <= shapes.size(); ++count ) {
                        std::vector< std::size_t > order( count );
                        std::iota( order.begin(), order.end(), std::size_t{ 0 } );
                        run( order, wrapping, true );
                        do {
                                run( order, wrapping, false );
                        } while ( std::next_permutation( order.begin(), order.end() ) );
                }
        }
}

TEST_CASE(
    "circular_buffer_memory - queue nodes handled in any order behind a kept one leave "
    "no gap" )
{
        // One consumer keeps its node for good. Three more take the oldest queued node each
        // and give the nodes back in any order while the producer queues the rest of a burst.
        constexpr int burst_size = 8;
        using ring_type          = checked_ring< uint16_t, 512 >;
        ring_type         ring;
        std::minstd_rand  rng{ 7 };
        std::size_t const kept = ring.alloc( 24, 4 );
        REQUIRE( kept != ring.refused );
        std::size_t const used = ring.used();

        for ( int burst = 0; burst < 300; ++burst ) {
                CAPTURE( burst );
                std::deque< std::size_t >  queued;
                std::vector< std::size_t > handled;
                int                        to_queue = burst_size;
                while ( to_queue > 0 || !queued.empty() || !handled.empty() ) {
                        switch ( rng() % 3 ) {
                        case 0:
                                if ( to_queue == 0 )
                                        break;
                                queued.push_back( ring.alloc( 8 + rng() % 17, 4 ) );
                                REQUIRE( queued.back() != ring.refused );
                                --to_queue;
                                break;
                        case 1:
                                if ( handled.size() == 3 || queued.empty() )
                                        break;
                                handled.push_back( queued.front() );
                                queued.pop_front();
                                break;
                        default: {
                                if ( handled.empty() )
                                        break;
                                auto const it = handled.begin() + static_cast< std::ptrdiff_t >(
                                                                      rng() % handled.size() );
                                ring.release( *it );
                                handled.erase( it );
                                break;
                        }
                        }
                }
                REQUIRE( ring.last() == kept - ring.header );
                REQUIRE( ring.used() == used );
        }
        ring.release( kept );
        CHECK( ring.used() == 0 );
}

TEST_CASE(
    "circular_buffer_memory - nodes given back within a bounded number of allocations "
    "never exhaust the ring" )
{
        // No node outlives `window` allocations, its own included, so at most `window` nodes
        // and the tail left over at a wrap lie between the oldest live node and free space. A
        // buffer of two nodes more always has room for the next one, behind the newest node or
        // at its start.
        constexpr std::size_t window   = 12;
        constexpr std::size_t max_node = 24;
        constexpr std::size_t align    = 4;
        // Bytes that hold any node with its header and the padding in front of it.
        constexpr std::size_t node_room = 32;
        using ring_type                 = checked_ring< uint16_t, ( window + 2 ) * node_room >;
        static_assert( ring_type::header + max_node + align - 1 <= node_room );
        ring_type        ring;
        std::minstd_rand rng{ 11 };
        int              forced = 0;

        // Three consumers take the oldest queued node each and give them back in any order.
        std::deque< std::size_t >  queued;
        std::vector< std::size_t > handled;
        for ( int step = 0; step < 5000; ++step ) {
                CAPTURE( step );
                while ( !ring.live.empty() &&
                        static_cast< std::size_t >( ring.next_id - ring.live.front().id ) >=
                            window ) {
                        std::size_t const oldest = ring.offset_of( ring.live.front() );
                        std::erase( queued, oldest );
                        std::erase( handled, oldest );
                        ring.release( oldest );
                        ++forced;
                }

                queued.push_back( ring.alloc( 8 + rng() % ( max_node - 7 ), align ) );
                REQUIRE( queued.back() != ring.refused );
                CHECK( ring.used() <= ( window + 1 ) * node_room );

                while ( handled.size() < 3 && !queued.empty() ) {
                        handled.push_back( queued.front() );
                        queued.pop_front();
                }
                for ( auto done = rng() % 3; done > 0 && !handled.empty(); --done ) {
                        auto const it = handled.begin() +
                                        static_cast< std::ptrdiff_t >( rng() % handled.size() );
                        ring.release( *it );
                        handled.erase( it );
                }
        }
        CHECK( forced > 0 );
}

// Memory for coroutine frames that records the frames it hands out and takes back.
struct frame_log_memory
{
        circular_buffer_memory< uint16_t, noop_base >& mem;
        std::vector< void* >                           allocated{};
        std::vector< void* >                           freed{};
        int                                            refused = 0;

        void* allocate( std::size_t bytes, std::size_t align )
        {
                void* p = mem.allocate( bytes, align );
                if ( !p )
                        ++refused;
                allocated.push_back( p );
                return p;
        }

        void deallocate( void* p, std::size_t bytes, std::size_t align )
        {
                freed.push_back( p );
                mem.deallocate( p, bytes, align );
        }
};

// What one round of frame_ring_parent() saw: the frames of its children in the order they were
// allocated and in the order they were freed, and the bytes in use once they are gone.
struct frame_ring_round
{
        std::vector< void* > allocated;
        std::vector< void* > freed;
        std::size_t          used;
};

static task< void > frame_ring_child( task_ctx&, int ticks )
{
        for ( int i = 0; i < ticks; ++i )
                co_await suspend;
}

// Each round awaits three children, of which another one finishes first each time. Their
// frames are allocated in the order a, b, c; with `reversed`, when_any() gets them as c, b, a.
static task< void > frame_ring_parent(
    task_ctx&                        ctx,
    frame_log_memory&                mem,
    int                              rounds,
    bool                             reversed,
    std::vector< frame_ring_round >& seen )
{
        for ( int i = 0; i < rounds; ++i ) {
                mem.allocated.clear();
                mem.freed.clear();
                auto a = frame_ring_child( ctx, 1 + i % 3 );
                auto b = frame_ring_child( ctx, 1 + ( i + 1 ) % 3 );
                auto c = frame_ring_child( ctx, 1 + ( i + 2 ) % 3 );
                if ( reversed )
                        co_await when_any( std::move( c ), std::move( b ), std::move( a ) );
                else
                        co_await when_any( std::move( a ), std::move( b ), std::move( c ) );
                seen.push_back( { mem.allocated, mem.freed, mem.mem.used_bytes() } );
        }
}

TEST_CASE(
    "circular_buffer_memory - frames of child tasks behind their parent's frame get the "
    "same memory every round" )
{
        constexpr int rounds       = 300;
        bool          out_of_order = false;
        for ( bool const reversed : { false, true } ) {
                CAPTURE( reversed );
                std::array< uint8_t, 4096 >                   buffer;
                circular_buffer_memory< uint16_t, noop_base > ring{ std::span{ buffer } };
                frame_log_memory                              mem{ .mem = ring };
                task_ctx                                      ctx{ mem };
                std::vector< frame_ring_round >               seen;

                auto op = frame_ring_parent( ctx, mem, rounds, reversed, seen )
                              .connect( _dummy_receiver{} );
                op.start();
                for ( int i = 0; i < 100 * rounds && std::ssize( seen ) < rounds; ++i )
                        ctx.core.run_once();

                // A frame that the ring refuses ends the parent with an error.
                CHECK( mem.refused == 0 );
                REQUIRE( std::ssize( seen ) == rounds );
                REQUIRE( seen.front().allocated.size() == 3 );
                for ( auto const& round : seen ) {
                        CHECK( round.allocated == seen.front().allocated );
                        CHECK( round.freed.size() == 3 );
                        CHECK( round.used == seen.front().used );
                        out_of_order = out_of_order || !std::equal(
                                                           round.freed.begin(),
                                                           round.freed.end(),
                                                           round.allocated.rbegin(),
                                                           round.allocated.rend() );
                }
        }
        // Frames that always went newest first would get the same memory from any allocator.
        CHECK( out_of_order );
}

// A run of random calls: sizes up to `max_block`, alignments up to `max_align`.
template <
    typename IndexType,
    std::size_t Size,
    std::size_t MaxBlock,
    std::size_t MaxAlign,
    unsigned    Seed,
    int         Steps >
struct random_run
{
        using index_type = IndexType;

        static constexpr std::size_t size      = Size;
        static constexpr std::size_t max_block = MaxBlock;
        static constexpr std::size_t max_align = MaxAlign;
        static constexpr unsigned    seed      = Seed;
        static constexpr int         steps     = Steps;
};

using random_u8_tiny   = random_run< uint8_t, 12, 4, 2, 1, 4000 >;
using random_u8_small  = random_run< uint8_t, 48, 10, 8, 2, 6000 >;
using random_u8_max    = random_run< uint8_t, 255, 40, 64, 3, 8000 >;
using random_u16       = random_run< uint16_t, 512, 40, 16, 42, 10000 >;
using random_u16_max   = random_run< uint16_t, 65535, 4000, 64, 5, 1200 >;
using random_u32       = random_run< uint32_t, 512, 40, 16, 6, 6000 >;
using random_u32_large = random_run< uint32_t, 80000, 4000, 64, 7, 1200 >;

TEST_CASE_TEMPLATE(
    "circular_buffer_memory - random allocations and frees keep the ring consistent",
    Run,
    random_u8_tiny,
    random_u8_small,
    random_u8_max,
    random_u16,
    random_u16_max,
    random_u32,
    random_u32_large )
{
        using ring_type = checked_ring< typename Run::index_type, Run::size >;
        static_assert( Run::max_align <= ring_type::max_align );
        ring_type        ring;
        std::minstd_rand rng{ Run::seed };

        // The ring fills until it refuses requests, then drains to none or to a few blocks.
        bool        growing   = true;
        std::size_t low_water = 0;
        int         refusals = 0, wraps = 0, drains = 0;
        for ( int step = 0; step < Run::steps; ++step ) {
                CAPTURE( step );
                if ( ring.live.empty() || rng() % 4 < ( growing ? 3U : 1U ) ) {
                        // Half of the blocks are small ones.
                        std::size_t const limit =
                            rng() % 2 == 0 ? Run::max_block : Run::max_block / 8;
                        std::size_t const size  = rng() % ( limit + 1 );
                        std::size_t const align = std::size_t{ 1 }
                                                  << ( rng() % std::bit_width( Run::max_align ) );
                        std::size_t const newest =
                            ring.live.empty() ? 0 : ring.offset_of( ring.live.back() );
                        std::size_t const at = ring.alloc( size, align );
                        if ( at == ring.refused ) {
                                ++refusals;
                                if ( rng() % 4 == 0 ) {
                                        growing   = false;
                                        low_water = rng() % 2 == 0 ? 0 : 1 + rng() % 3;
                                }
                        } else if ( at < newest ) {
                                ++wraps;
                        }
                } else {
                        std::size_t i = rng() % ring.live.size();
                        switch ( rng() % 3 ) {
                        case 0:
                                i = 0;
                                break;
                        case 1:
                                i = ring.live.size() - 1;
                                break;
                        default:
                                break;
                        }
                        ring.release( ring.offset_of( ring.live[i] ) );
                        if ( ring.live.empty() )
                                ++drains;
                        if ( ring.live.size() <= low_water )
                                growing = true;
                }
        }
        CHECK( refusals > 0 );
        CHECK( wraps > 0 );
        CHECK( drains > 0 );
}

TEST_CASE( "circular_buffer_memory stress test" )
{

        constexpr std::size_t              BUFFER_SIZE = 2048;
        std::array< uint8_t, BUFFER_SIZE > buffer_storage;
        std::span< uint8_t, BUFFER_SIZE >  buff_span{ buffer_storage };

        circular_buffer_memory< uint16_t, noop_base > buffer{ buff_span };

        std::vector< allocated_block > allocated_blocks;
        std::map< int, std::size_t >   id_to_index;  // Map allocation ID to index in vector
        int                            next_id = 0;


        SUBCASE( "Sequential allocations and deallocations" )
        {
                std::vector< event > events;

                // Allocate several blocks
                events.emplace_back( event_type::alloc, 64, 8, 0 );
                events.emplace_back( event_type::alloc, 128, 8, 1 );
                events.emplace_back( event_type::alloc, 256, 16, 2 );
                events.emplace_back( event_type::alloc, 32, 4, 3 );

                // Deallocate in different order
                events.emplace_back( event_type::dealloc, 0, 0, 1 );  // Middle
                events.emplace_back( event_type::dealloc, 0, 0, 0 );  // First
                events.emplace_back( event_type::dealloc, 0, 0, 3 );  // Last
                events.emplace_back( event_type::dealloc, 0, 0, 2 );  // Remaining

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                CHECK( allocated_blocks.empty() );
        }

        SUBCASE( "Interleaved allocations and deallocations" )
        {
                std::vector< event > events;

                events.emplace_back( event_type::alloc, 100, 8, 0 );
                events.emplace_back( event_type::alloc, 100, 8, 1 );
                events.emplace_back( event_type::dealloc, 0, 0, 0 );
                events.emplace_back( event_type::alloc, 100, 8, 2 );
                events.emplace_back( event_type::alloc, 100, 8, 3 );
                events.emplace_back( event_type::dealloc, 0, 0, 1 );
                events.emplace_back( event_type::dealloc, 0, 0, 2 );
                events.emplace_back( event_type::alloc, 100, 8, 4 );
                events.emplace_back( event_type::dealloc, 0, 0, 3 );
                events.emplace_back( event_type::dealloc, 0, 0, 4 );

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                CHECK( allocated_blocks.empty() );
        }

        SUBCASE( "Fragmentation and reuse" )
        {
                std::vector< event > events;
                events.reserve( 32 );

                // Create fragmentation
                for ( int i = 0; i < 10; ++i )
                        events.emplace_back( event_type::alloc, 80, 8, i );

                // Deallocate every other block
                for ( int i = 0; i < 10; i += 2 )
                        events.emplace_back( event_type::dealloc, 0, 0, i );

                // Try to allocate into gaps
                for ( int i = 10; i < 15; ++i )
                        events.emplace_back( event_type::alloc, 70, 8, i );

                // Cleanup
                for ( int i = 1; i < 10; i += 2 )
                        events.emplace_back( event_type::dealloc, 0, 0, i );
                for ( int i = 10; i < 15; ++i )
                        events.emplace_back( event_type::dealloc, 0, 0, i );

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                CHECK( allocated_blocks.empty() );
        }

        SUBCASE( "Fill buffer to capacity" )
        {
                std::vector< event > events;

                events.reserve( 32 );

                // Allocate until buffer is nearly full
                int id = 0;
                for ( int i = 0; i < 18; ++i )
                        events.emplace_back( event_type::alloc, 100, 8, id++ );

                // Try to allocate more (should fail)
                events.emplace_back( event_type::failed_alloc, 200, 8 );

                // Deallocate one and try again
                events.emplace_back( event_type::dealloc, 0, 0, 0 );
                events.emplace_back( event_type::alloc, 80, 8, id++ );

                // Cleanup
                for ( int i = 1; i < id; ++i )
                        if ( i != 0 )
                                events.emplace_back( event_type::dealloc, 0, 0, i );

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );
        }

        SUBCASE( "Various alignment requirements" )
        {
                std::vector< event > events;

                events.emplace_back( event_type::alloc, 50, 1, 0 );   // 1-byte aligned
                events.emplace_back( event_type::alloc, 50, 2, 1 );   // 2-byte aligned
                events.emplace_back( event_type::alloc, 50, 4, 2 );   // 4-byte aligned
                events.emplace_back( event_type::alloc, 50, 8, 3 );   // 8-byte aligned
                events.emplace_back( event_type::alloc, 50, 16, 4 );  // 16-byte aligned
                events.emplace_back( event_type::alloc, 50, 32, 5 );  // 32-byte aligned

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                // Verify alignments
                for ( auto const& block : allocated_blocks )
                        CHECK( is_aligned( block.ptr, block.align ) );

                // Cleanup
                for ( int i = 0; i < 6; ++i )
                        execute_event_f(
                            event{ event_type::dealloc, 0, 0, i },
                            100 + i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                CHECK( allocated_blocks.empty() );
        }

        SUBCASE( "Edge cases - very small allocations" )
        {
                std::vector< event > events;

                events.reserve( 128 );

                // Many tiny allocations
                for ( int i = 0; i < 50; ++i )
                        events.emplace_back( event_type::alloc, 1, 1, i );

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                // Cleanup
                for ( int i = 0; i < 50; ++i )
                        events.emplace_back( event_type::dealloc, 0, 0, i );

                for ( int i = 50; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                CHECK( allocated_blocks.empty() );
        }

        SUBCASE( "Edge cases - large allocations" )
        {
                std::vector< event > events;

                // One large allocation
                events.emplace_back( event_type::alloc, 1600, 8, 0 );

                // Should fail - not enough space
                events.emplace_back( event_type::failed_alloc, 500, 8 );

                // Deallocate and try smaller
                events.emplace_back( event_type::dealloc, 0, 0, 0 );
                events.emplace_back( event_type::alloc, 800, 8, 1 );
                events.emplace_back( event_type::alloc, 600, 8, 2 );

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                // Cleanup
                execute_event_f(
                    event{ event_type::dealloc, 0, 0, 1 },
                    100,
                    buffer,
                    buff_span,
                    allocated_blocks,
                    id_to_index,
                    next_id );
                execute_event_f(
                    event{ event_type::dealloc, 0, 0, 2 },
                    101,
                    buffer,
                    buff_span,
                    allocated_blocks,
                    id_to_index,
                    next_id );

                CHECK( allocated_blocks.empty() );
        }

        SUBCASE( "Circular wrap-around behavior" )
        {
                std::vector< event > events;

                events.reserve( 32 );

                // Fill buffer - reduced sizes to account for metadata overhead
                for ( int i = 0; i < 8; ++i )
                        events.emplace_back( event_type::alloc, 150, 8, i );

                // Deallocate from beginning
                for ( int i = 0; i < 4; ++i )
                        events.emplace_back( event_type::dealloc, 0, 0, i );

                // Allocate again - should wrap around
                for ( int i = 10; i < 14; ++i )
                        events.emplace_back( event_type::alloc, 100, 8, i );

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                // Cleanup - deallocate remaining blocks (IDs 4-7 from initial, IDs 10-13 from
                // wraparound)
                for ( int i = 4; i < 8; ++i )
                        execute_event_f(
                            event{ event_type::dealloc, 0, 0, i },
                            100 + i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );
                for ( int i = 10; i < 14; ++i )
                        execute_event_f(
                            event{ event_type::dealloc, 0, 0, i },
                            200 + i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                CHECK( allocated_blocks.empty() );
        }

        SUBCASE( "Complex stress sequence" )
        {

                std::vector< event > events;
                std::vector< int >   active_ids;  // IDs of currently allocated blocks

                std::srand( 42 );  // Deterministic seed for reproducibility  // NOLINT

                constexpr int NUM_ROUNDS         = 6;
                constexpr int ALLOCS_PER_ROUND   = 5;
                constexpr int DEALLOCS_PER_ROUND = 4;

                for ( int round = 0; round < NUM_ROUNDS; ++round ) {
                        int deallocs_this_round =
                            ( round < 2 ) ? ALLOCS_PER_ROUND : DEALLOCS_PER_ROUND;
                        for ( int i = 0; i < ALLOCS_PER_ROUND; ++i ) {
                                int id = next_id++;

                                std::size_t size =
                                    32 +
                                    ( static_cast< std::size_t >( std::rand() ) % 96 );  // NOLINT

                                std::size_t align =
                                    1
                                    << ( static_cast< std::size_t >( std::rand() ) % 5 );  // NOLINT

                                events.emplace_back( event_type::alloc, size, align, id );

                                active_ids.push_back( id );
                        }

                        for ( int i = 0; i < deallocs_this_round && !active_ids.empty(); ++i ) {
                                std::size_t idx        = static_cast< std::size_t >( std::rand() ) %
                                                         active_ids.size();  // NOLINT
                                int         id_to_free = active_ids[idx];

                                events.emplace_back( event_type::dealloc, 0, 0, id_to_free );

                                active_ids.erase(
                                    active_ids.begin() + static_cast< std::ptrdiff_t >( idx ) );
                        }
                }

                for ( int i = 0; i < (int) events.size(); ++i )
                        execute_event_f(
                            events[i],
                            i,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                for ( int id : active_ids )
                        execute_event_f(
                            event{ event_type::dealloc, 0, 0, id },
                            1000 + id,
                            buffer,
                            buff_span,
                            allocated_blocks,
                            id_to_index,
                            next_id );

                CHECK( allocated_blocks.empty() );
        }
}

// ============================================================================
// fifo_buffer_memory
// ============================================================================

// A fifo_buffer_memory over a buffer of its own, which starts `Skew` bytes behind an address
// that max_align divides. It keeps the live blocks in allocation order, each filled by
// fill_block(), and names a block by the offset of its data in the buffer. What the resource
// has to do follows from the live blocks and from the offset the search for each one's place
// began at. Every call is checked against that: the place of a new block, the resource's three
// offsets, used_bytes(), the blocks _is_oldest() accepts, and that the resource wrote nothing.
template < typename IndexType, std::size_t N, std::size_t Skew = 0 >
struct checked_fifo
{
        using mem_type     = fifo_buffer_memory< IndexType, noop_base >;
        using storage_type = std::array< uint8_t, Skew + N + 64 >;

        static constexpr std::size_t size      = N;
        static constexpr std::size_t skew      = Skew;
        static constexpr std::size_t max_align = 64;
        // What alloc() returns when the resource has no room.
        static constexpr std::size_t refused = std::numeric_limits< std::size_t >::max();

        // The buffer, with `Skew` bytes in front of it and 64 behind it.
        alignas( max_align ) storage_type storage;
        // What the test has written into the storage.
        storage_type written;
        mem_type     mem{ std::span< uint8_t, N >{ storage.data() + Skew, N } };
        // In allocation order.
        std::vector< allocated_block > live;
        // For each live block, the offset the search for its place began at: the end of the
        // block allocated before it, or zero for a block at the buffer's start.
        std::vector< std::size_t > searched_from;
        int                        next_id = 0;
        int                        calls   = 0;
        // True during a call and for good once a check has failed in one: the resource is not
        // called again then.
        bool failed = false;

        checked_fifo()
        {
                storage.fill( 0xEE );
                written = storage;
        }

        checked_fifo( checked_fifo const& )            = delete;
        checked_fifo& operator=( checked_fifo const& ) = delete;

        [[nodiscard]] std::size_t head() const
        {
                return mem._head;
        }

        [[nodiscard]] std::size_t tail() const
        {
                return mem._tail;
        }

        [[nodiscard]] std::size_t wrapped() const
        {
                return mem._wrapped;
        }

        [[nodiscard]] std::size_t used() const
        {
                return mem.used_bytes();
        }

        [[nodiscard]] std::size_t offset_of( allocated_block const& block ) const
        {
                return static_cast< std::size_t >(
                    static_cast< uint8_t const* >( block.ptr ) - ( storage.data() + Skew ) );
        }

        [[nodiscard]] std::size_t end_of( allocated_block const& block ) const
        {
                return offset_of( block ) + block.size;
        }

        // Whether the newest block lies at the buffer's start, in front of the oldest one.
        [[nodiscard]] bool is_wrapped() const
        {
                return !live.empty() && offset_of( live.back() ) < offset_of( live.front() );
        }

        // First offset at or behind `from` whose address `align` divides.
        [[nodiscard]] std::size_t aligned_from( std::size_t from, std::size_t align ) const
        {
                auto const start = reinterpret_cast< std::uintptr_t >( storage.data() ) + Skew;
                while ( ( start + from ) % align != 0 )
                        ++from;
                return from;
        }

        // Offset of a block's data, `refused` for none, and the offset the search for that
        // place began at.
        struct place
        {
                std::size_t at;
                std::size_t from;
        };

        // Where a new block goes: behind the newest block where it fits in front of the
        // buffer's end or, once blocks lie at the buffer's start, in front of where the search
        // for the oldest block began; else at the buffer's start, in front of that offset.
        [[nodiscard]] place expected_place( std::size_t bytes, std::size_t align ) const
        {
                auto const fit = [&]( std::size_t from, std::size_t limit ) {
                        std::size_t const at   = aligned_from( from, align );
                        bool const        fits = bytes != 0 && at <= limit && bytes <= limit - at;
                        return place{ fits ? at : refused, from };
                };
                if ( live.empty() )
                        return fit( 0, N );
                if ( is_wrapped() )
                        return fit( end_of( live.back() ), searched_from.front() );
                place const behind = fit( end_of( live.back() ), N );
                return behind.at != refused ? behind : fit( 0, searched_from.front() );
        }

        // Index of the newest of the blocks that lie behind the oldest one in the buffer.
        [[nodiscard]] std::size_t last_behind_oldest() const
        {
                std::size_t i = 0;
                while ( i + 1 < live.size() && offset_of( live[i + 1] ) > offset_of( live[i] ) )
                        ++i;
                return i;
        }

        // The resource's _head, _tail and _wrapped.
        [[nodiscard]] std::array< std::size_t, 3 > expected_offsets() const
        {
                if ( live.empty() )
                        return { 0, 0, 0 };
                return {
                    searched_from.front(),
                    end_of( live[last_behind_oldest()] ),
                    is_wrapped() ? end_of( live.back() ) : 0 };
        }

        // Each block with the bytes between it and where the search for its place began, and
        // the bytes left over at the buffer's end once a block lies at its start.
        [[nodiscard]] std::size_t expected_used() const
        {
                std::size_t used = 0;
                for ( std::size_t i = 0; i < live.size(); ++i )
                        used += end_of( live[i] ) - searched_from[i];
                if ( is_wrapped() )
                        used += N - end_of( live[last_behind_oldest()] );
                return used;
        }

        // Offset of the new block's data, `refused` when the resource has no room.
        std::size_t alloc( std::size_t bytes, std::size_t align = 1 )
        {
                std::string const context = enter();
                REQUIRE_MESSAGE(
                    align <= max_align,
                    context << ": the storage is aligned for no more than max_align" );
                place const      expected = expected_place( bytes, align );
                std::array const before{ head(), tail(), wrapped() };
                void*            p  = mem.allocate( bytes, align );
                std::size_t      at = refused;
                if ( p ) {
                        auto const addr = reinterpret_cast< std::uintptr_t >( p );
                        auto const start =
                            reinterpret_cast< std::uintptr_t >( storage.data() ) + Skew;
                        REQUIRE_MESSAGE(
                            ( addr >= start && bytes <= N && addr - start <= N - bytes ),
                            context << ": the block lies outside the buffer" );
                        at = addr - start;
                } else {
                        REQUIRE_MESSAGE(
                            ( before == std::array{ head(), tail(), wrapped() } ),
                            context << ": a refused request changed the resource" );
                }
                REQUIRE_MESSAGE(
                    at == expected.at,
                    context << ": the block is at " << at << ", expected at " << expected.at );
                if ( p ) {
                        live.emplace_back( p, bytes, align, next_id++ );
                        searched_from.push_back( expected.from );
                        fill_block( live.back() );
                        std::memcpy( written.data() + Skew + at, p, bytes );
                }
                leave( context );
                return at;
        }

        // Frees the oldest live block, whose data starts at offset `at`.
        void release( std::size_t at )
        {
                std::string const context = enter();
                REQUIRE_MESSAGE( !live.empty(), context << ": no block is live" );
                allocated_block const block = live.front();
                REQUIRE_MESSAGE(
                    offset_of( block ) == at,
                    context << ": the oldest live block is at " << offset_of( block ) << ", not at "
                            << at );
                // What its user leaves in a block must not matter to the resource.
                std::memset( block.ptr, block.id % 2 == 0 ? 0x00 : 0xFF, block.size );
                std::memcpy( written.data() + Skew + at, block.ptr, block.size );
                mem.deallocate( block.ptr, block.size, block.align );
                live.erase( live.begin() );
                searched_from.erase( searched_from.begin() );
                REQUIRE_MESSAGE(
                    !mem._is_oldest( block.ptr, block.size, block.align ),
                    context << ": a freed block passes for the oldest live one" );
                leave( context );
        }

        // Frees the oldest live block and returns the offset of its data.
        std::size_t release_oldest()
        {
                REQUIRE( !live.empty() );
                std::size_t const at = offset_of( live.front() );
                release( at );
                return at;
        }

        // Makes `other`, a ring that has not been used, a copy of this one.
        void copy_to( checked_fifo& other ) const
        {
                other.storage      = storage;
                other.written      = written;
                other.mem._head    = mem._head;
                other.mem._tail    = mem._tail;
                other.mem._wrapped = mem._wrapped;
                other.live         = live;
                for ( auto& block : other.live )
                        block.ptr = other.storage.data() +
                                    ( static_cast< uint8_t const* >( block.ptr ) - storage.data() );
                other.searched_from = searched_from;
                other.next_id       = next_id;
                other.calls         = calls;
        }

private:
        // Names the call in the messages of its checks.
        std::string enter()
        {
                std::string context = "call " + std::to_string( ++calls );
                REQUIRE_MESSAGE( !failed, context << ": the ring has failed a check before" );
                failed = true;
                return context;
        }

        // Checks the resource against its live blocks. The first thing found wrong ends the
        // test case.
        void leave( std::string const& context )
        {
                auto const expect = [&]( bool ok, auto const&... what ) {
                        if ( ok )
                                return;
                        std::ostringstream os;
                        ( os << ... << what );
                        FAIL( context << ": " << os.str() );
                };

                // 1. The resource wrote nothing, into its buffer or around it, so every block
                // holds what the test left in it.
                expect( storage == written, "the resource wrote into its buffer or around it" );
                for ( auto const& block : live )
                        expect( block_intact( block ), "Block ", block.id, " was overwritten" );

                // 2. Each block lies in the buffer, at the first address its alignment allows
                // behind the offset the search for its place began at.
                for ( std::size_t i = 0; i < live.size(); ++i ) {
                        auto const& block = live[i];
                        expect( block.size != 0, "Block ", block.id, " is empty" );
                        expect( end_of( block ) <= N, "Block ", block.id, " out of bounds" );
                        expect(
                            is_aligned( block.ptr, block.align ),
                            "Block ",
                            block.id,
                            " misaligned" );
                        expect(
                            offset_of( block ) == aligned_from( searched_from[i], block.align ),
                            "Block ",
                            block.id,
                            " is not the first aligned address behind ",
                            searched_from[i] );
                }

                // 3. Counted around the ring from where the search for the oldest block began,
                // the blocks follow each other in allocation order and end within one lap. No
                // two of them overlap then.
                if ( !live.empty() ) {
                        std::size_t const origin = searched_from.front();
                        std::size_t       lap    = 0;
                        for ( std::size_t i = 0; i < live.size(); ++i ) {
                                std::size_t const from = searched_from[i];
                                if ( i != 0 ) {
                                        expect(
                                            from == end_of( live[i - 1] ) || from == 0,
                                            "Block ",
                                            live[i].id,
                                            " follows neither the block before it nor the "
                                            "buffer's start" );
                                        std::size_t const from_lap =
                                            from > origin ? from - origin : from + N - origin;
                                        expect(
                                            from_lap >= lap,
                                            "Block ",
                                            live[i].id,
                                            " starts in front of the end of block ",
                                            live[i - 1].id );
                                        lap = from_lap;
                                }
                                lap += end_of( live[i] ) - from;
                        }
                        expect( lap <= N, "the blocks take more than one lap" );
                }

                // 4. The resource's offsets and what it reports as used.
                std::array const offsets{ head(), tail(), wrapped() };
                expect(
                    offsets == expected_offsets(),
                    "_head, _tail and _wrapped are ",
                    to_text( offsets ),
                    ", expected ",
                    to_text( expected_offsets() ) );
                expect(
                    used() == expected_used(),
                    "used_bytes() is ",
                    used(),
                    ", expected ",
                    expected_used() );
                expect( mem.capacity() == N, "capacity() is ", mem.capacity() );

                // 5. The oldest block passes for the oldest one. A younger block does only if
                // it starts less than its alignment behind where the search for the oldest one
                // began, which leaves every older block in the padding in front of it.
                for ( std::size_t i = 0; i < live.size(); ++i ) {
                        auto const&       block  = live[i];
                        std::size_t const origin = searched_from.front();
                        std::size_t const at     = offset_of( block );
                        bool const passes = i == 0 || ( at >= origin && at - origin < block.align );
                        expect(
                            mem._is_oldest( block.ptr, block.size, block.align ) == passes,
                            "Block ",
                            block.id,
                            passes ? " does not pass" : " passes",
                            " for the oldest live block" );
                }
                if ( live.empty() )
                        expect(
                            !mem._is_oldest( storage.data() + Skew, 1, 1 ),
                            "a block passes for the oldest one of an empty ring" );
                failed = false;
        }
};

struct fifo_tagged_base
{
        int tag = 7;
};

TEST_CASE( "fifo_buffer_memory - a memory resource with the index type and the base it is given" )
{
        static_assert( memory_resource< fifo_buffer_memory< uint8_t > > );
        static_assert( memory_resource< fifo_buffer_memory< std::size_t, fifo_tagged_base > > );
        static_assert( std::same_as< fifo_buffer_memory< uint16_t >::index_type, uint16_t > );
        static_assert( std::derived_from< fifo_buffer_memory< uint16_t >, noop_base > );
        static_assert( std::derived_from<
                       fifo_buffer_memory< uint16_t, fifo_tagged_base >,
                       fifo_tagged_base > );

        // The index type holds every offset into the buffer, its size included.
        using u8_mem  = fifo_buffer_memory< uint8_t >;
        using u16_mem = fifo_buffer_memory< uint16_t >;
        static_assert( std::constructible_from< u8_mem, std::span< uint8_t, 255 > > );
        static_assert( !std::constructible_from< u8_mem, std::span< uint8_t, 256 > > );
        static_assert( std::constructible_from< u8_mem, uint8_t ( & )[255] > );
        static_assert( !std::constructible_from< u8_mem, uint8_t ( & )[256] > );
        static_assert( std::constructible_from< u16_mem, std::span< uint8_t, 65535 > > );
        static_assert( !std::constructible_from< u16_mem, std::span< uint8_t, 65536 > > );
        static_assert( !std::constructible_from< u16_mem, std::span< uint8_t > > );
        static_assert(
            std::constructible_from< fifo_buffer_memory< std::size_t >, std::span< uint8_t > > );

        static_assert( sizeof( u8_mem ) <= sizeof( circular_buffer_memory< uint8_t > ) );
        static_assert( sizeof( u16_mem ) <= sizeof( circular_buffer_memory< uint16_t > ) );

        uint8_t                                         buffer[32];
        fifo_buffer_memory< uint8_t, fifo_tagged_base > mem{ buffer };
        CHECK( mem.tag == 7 );
        CHECK( mem.capacity() == 32 );
        CHECK( mem.used_bytes() == 0 );
        void* p = mem.allocate( 4, 1 );
        CHECK( p == buffer );
        CHECK( mem.used_bytes() == 4 );
        mem.deallocate( p, 4, 1 );
        CHECK( mem.used_bytes() == 0 );
}

TEST_CASE( "fifo_buffer_memory - blocks lie one behind the other and go oldest first" )
{
        checked_fifo< uint8_t, 64 > ring;

        CHECK( ring.alloc( 8 ) == 0 );
        CHECK( ring.alloc( 3 ) == 8 );
        CHECK( ring.alloc( 16 ) == 11 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == 27 );
        CHECK( ring.wrapped() == 0 );
        CHECK( ring.used() == 27 );

        ring.release( 0 );
        CHECK( ring.head() == 8 );
        CHECK( ring.tail() == 27 );
        CHECK( ring.used() == 19 );

        // A block that fits behind the newest one goes there, whatever is free in front of the
        // oldest one.
        CHECK( ring.alloc( 5 ) == 27 );
        ring.release( 8 );
        ring.release( 11 );
        CHECK( ring.head() == 27 );
        CHECK( ring.tail() == 32 );
        CHECK( ring.used() == 5 );

        ring.release( 27 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == 0 );
        CHECK( ring.used() == 0 );
}

TEST_CASE(
    "fifo_buffer_memory - a block that ends at the buffer's end fits, a larger one does not" )
{
        checked_fifo< uint8_t, 64 > ring;

        CHECK( ring.alloc( 40 ) == 0 );
        CHECK( ring.alloc( 25 ) == ring.refused );
        CHECK( ring.alloc( 24 ) == 40 );
        CHECK( ring.tail() == 64 );
        CHECK( ring.used() == 64 );

        // Nothing has been freed, so there is no room at the buffer's start either.
        CHECK( ring.alloc( 1 ) == ring.refused );

        ring.release( 0 );
        CHECK( ring.head() == 40 );
        CHECK( ring.used() == 24 );
        ring.release( 40 );
        CHECK( ring.used() == 0 );

        // One block takes the whole buffer.
        CHECK( ring.alloc( 65 ) == ring.refused );
        CHECK( ring.alloc( 64 ) == 0 );
        CHECK( ring.alloc( 1 ) == ring.refused );
        ring.release( 0 );
        CHECK( ring.used() == 0 );
}

TEST_CASE( "fifo_buffer_memory - a block wraps to the buffer's start once the end has no room" )
{
        checked_fifo< uint8_t, 64 > ring;

        CHECK( ring.alloc( 20 ) == 0 );
        CHECK( ring.alloc( 20 ) == 20 );
        CHECK( ring.alloc( 20 ) == 40 );
        ring.release( 0 );
        CHECK( ring.head() == 20 );

        // Four bytes are left at the buffer's end, twenty at its start.
        CHECK( ring.alloc( 21 ) == ring.refused );
        CHECK( ring.alloc( 5 ) == 0 );
        CHECK( ring.head() == 20 );
        CHECK( ring.tail() == 60 );
        CHECK( ring.wrapped() == 5 );
        // The four bytes left over at the buffer's end are in use with the blocks.
        CHECK( ring.used() == 49 );

        // The next blocks follow the wrapped one, though four bytes would fit at the end: a
        // block there would be freed before the older one at the start.
        CHECK( ring.alloc( 4 ) == 5 );
        CHECK( ring.alloc( 12 ) == ring.refused );
        // A block that ends where the oldest one begins fills the ring.
        CHECK( ring.alloc( 11 ) == 9 );
        CHECK( ring.wrapped() == 20 );
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 1 ) == ring.refused );

        // The oldest block makes room behind the wrapped ones.
        ring.release( 20 );
        CHECK( ring.head() == 40 );
        CHECK( ring.used() == 44 );
        CHECK( ring.alloc( 21 ) == ring.refused );
        CHECK( ring.alloc( 20 ) == 20 );
        CHECK( ring.alloc( 1 ) == ring.refused );

        // With the last block in front of the buffer's end gone, the blocks at the start are
        // the oldest ones and the bytes at the end are free again.
        ring.release( 40 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == 40 );
        CHECK( ring.wrapped() == 0 );
        CHECK( ring.used() == 40 );
        CHECK( ring.alloc( 25 ) == ring.refused );
        CHECK( ring.alloc( 24 ) == 40 );
        CHECK( ring.used() == 64 );

        for ( std::size_t const at : { 0U, 5U, 9U, 20U, 40U } )
                ring.release( at );
        CHECK( ring.used() == 0 );
}

TEST_CASE( "fifo_buffer_memory - a block larger than each free part is refused" )
{
        checked_fifo< uint8_t, 64 > ring;

        CHECK( ring.alloc( 20 ) == 0 );
        CHECK( ring.alloc( 24 ) == 20 );
        ring.release( 0 );

        // Twenty bytes are free at the buffer's end and twenty at its start.
        CHECK( ring.used() == 24 );
        CHECK( ring.alloc( 21 ) == ring.refused );
        CHECK( ring.alloc( 20 ) == 44 );
        CHECK( ring.alloc( 21 ) == ring.refused );
        CHECK( ring.alloc( 20 ) == 0 );
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 1 ) == ring.refused );

        ring.release( 20 );
        ring.release( 44 );
        ring.release( 0 );
        CHECK( ring.used() == 0 );
}

TEST_CASE( "fifo_buffer_memory - an emptied ring starts over at the buffer's start" )
{
        checked_fifo< uint8_t, 64 > ring;

        // Emptied while the blocks lie one behind the other.
        CHECK( ring.alloc( 10 ) == 0 );
        CHECK( ring.alloc( 30 ) == 10 );
        ring.release( 0 );
        ring.release( 10 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == 0 );
        // The whole buffer is one free part again.
        CHECK( ring.alloc( 64 ) == 0 );
        ring.release( 0 );

        // Emptied after a block wrapped.
        CHECK( ring.alloc( 30 ) == 0 );
        CHECK( ring.alloc( 30 ) == 30 );
        ring.release( 0 );
        CHECK( ring.alloc( 10 ) == 0 );
        CHECK( ring.wrapped() == 10 );
        ring.release( 30 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == 10 );
        CHECK( ring.wrapped() == 0 );
        ring.release( 0 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == 0 );
        CHECK( ring.alloc( 64 ) == 0 );
        ring.release( 0 );
        CHECK( ring.used() == 0 );
}

TEST_CASE_TEMPLATE(
    "fifo_buffer_memory - a full ring takes a block for each one it gives back",
    Index,
    uint8_t,
    uint16_t,
    uint32_t,
    std::size_t )
{
        // Eight blocks fill the buffer.
        {
                checked_fifo< Index, 64 > ring;
                for ( std::size_t i = 0; i < 8; ++i )
                        CHECK( ring.alloc( 8 ) == 8 * i );
                CHECK( ring.used() == 64 );
                for ( std::size_t i = 0; i < 40; ++i ) {
                        CAPTURE( i );
                        CHECK( ring.alloc( 1 ) == ring.refused );
                        ring.release( 8 * ( i % 8 ) );
                        CHECK( ring.used() == 56 );
                        CHECK( ring.alloc( 9 ) == ring.refused );
                        CHECK( ring.alloc( 8 ) == 8 * ( i % 8 ) );
                        CHECK( ring.used() == 64 );
                }
        }

        // Six blocks leave four bytes at the buffer's end, which are in use while a block lies
        // at the buffer's start.
        {
                checked_fifo< Index, 100 > ring;
                for ( std::size_t i = 0; i < 6; ++i )
                        CHECK( ring.alloc( 16 ) == 16 * i );
                CHECK( ring.used() == 96 );
                for ( std::size_t i = 0; i < 30; ++i ) {
                        CAPTURE( i );
                        CHECK( ring.alloc( 5 ) == ring.refused );
                        ring.release( 16 * ( i % 6 ) );
                        // Sixteen bytes are free in front of the oldest block, or twenty at the
                        // buffer's end once the oldest block is the one at its start.
                        CHECK( ring.alloc( 21 ) == ring.refused );
                        CHECK( ring.alloc( 16 ) == 16 * ( i % 6 ) );
                        CHECK( ring.used() == ( i % 6 == 5 ? 96U : 100U ) );
                }
        }
}

TEST_CASE(
    "fifo_buffer_memory - blocks given back within a bounded number of allocations never "
    "exhaust the ring" )
{
        // No block outlives `window` allocations, its own included, so at most `window` blocks
        // and the bytes left over at a wrap lie between the oldest live block and free space. A
        // buffer of two blocks more always has room for the next one, behind the newest block or
        // at the buffer's start.
        constexpr std::size_t window    = 12;
        constexpr std::size_t max_block = 24;
        constexpr std::size_t max_align = 8;
        // Bytes that hold any block with the padding in front of it.
        constexpr std::size_t block_room = max_block + max_align - 1;
        checked_fifo< uint16_t, ( window + 2 ) * block_room > ring;
        std::minstd_rand                                      rng{ 11 };
        int                                                   forced = 0;

        for ( int step = 0; step < 5000; ++step ) {
                CAPTURE( step );
                for ( auto done = rng() % 3; done > 0 && !ring.live.empty(); --done )
                        ring.release_oldest();
                while ( ring.live.size() >= window ) {
                        ring.release_oldest();
                        ++forced;
                }
                std::size_t const align = std::size_t{ 1 } << ( rng() % 4 );
                REQUIRE( ring.alloc( 1 + rng() % max_block, align ) != ring.refused );
                CHECK( ring.used() <= ( window + 1 ) * block_room );
        }
        CHECK( forced > 0 );
}

TEST_CASE( "fifo_buffer_memory - the padding in front of an aligned block is in use with it" )
{
        checked_fifo< uint8_t, 200 > ring;

        CHECK( ring.alloc( 3, 1 ) == 0 );
        CHECK( ring.alloc( 4, 8 ) == 8 );
        CHECK( ring.alloc( 1, 1 ) == 12 );
        CHECK( ring.alloc( 8, 16 ) == 16 );
        CHECK( ring.alloc( 2, 2 ) == 24 );
        CHECK( ring.alloc( 5, 64 ) == 64 );
        CHECK( ring.alloc( 1, 4 ) == 72 );
        CHECK( ring.used() == 73 );

        // Free space starts behind a freed block: the padding in front of the next one comes
        // back with that one.
        ring.release( 0 );
        CHECK( ring.head() == 3 );
        CHECK( ring.used() == 70 );
        ring.release( 8 );
        CHECK( ring.head() == 12 );
        CHECK( ring.used() == 61 );
        ring.release( 12 );
        ring.release( 16 );
        ring.release( 24 );
        // The 38 bytes in front of the block at 64 and the 3 in front of the one at 72.
        CHECK( ring.head() == 26 );
        CHECK( ring.used() == 47 );
        ring.release( 64 );
        CHECK( ring.head() == 69 );
        CHECK( ring.used() == 4 );
        ring.release( 72 );
        CHECK( ring.used() == 0 );
}

TEST_CASE( "fifo_buffer_memory - a wrapped block ends in front of the oldest block's padding" )
{
        checked_fifo< uint8_t, 64 > ring;

        CHECK( ring.alloc( 10, 1 ) == 0 );
        CHECK( ring.alloc( 6, 16 ) == 16 );
        CHECK( ring.alloc( 40, 1 ) == 22 );
        ring.release( 0 );
        CHECK( ring.head() == 10 );

        // The six bytes of padding in front of the oldest block stay out of reach until it
        // goes.
        CHECK( ring.alloc( 11 ) == ring.refused );
        CHECK( ring.alloc( 10 ) == 0 );
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 1 ) == ring.refused );

        ring.release( 16 );
        CHECK( ring.head() == 22 );
        CHECK( ring.alloc( 13 ) == ring.refused );
        // An aligned block behind the wrapped one, with two bytes of padding in front of it.
        CHECK( ring.alloc( 10, 4 ) == 12 );
        CHECK( ring.wrapped() == 22 );
        CHECK( ring.used() == 64 );

        ring.release( 22 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == 22 );
        CHECK( ring.used() == 22 );
        ring.release( 0 );
        // The padding in front of the block at 12 is still in use.
        CHECK( ring.head() == 10 );
        CHECK( ring.used() == 12 );
        ring.release( 12 );
        CHECK( ring.used() == 0 );
}

using fifo_skewed_1  = checked_fifo< uint8_t, 64, 1 >;
using fifo_skewed_3  = checked_fifo< uint8_t, 64, 3 >;
using fifo_skewed_7  = checked_fifo< uint16_t, 64, 7 >;
using fifo_skewed_13 = checked_fifo< uint32_t, 64, 13 >;

TEST_CASE_TEMPLATE(
    "fifo_buffer_memory - a buffer that starts at an unaligned address",
    Ring,
    fifo_skewed_1,
    fifo_skewed_3,
    fifo_skewed_7,
    fifo_skewed_13 )
{
        Ring ring;
        // Offset of the first address in the buffer that eight divides.
        std::size_t const pad = 8 - Ring::skew % 8;

        // The padding in front of the first block is in use with it.
        CHECK( ring.alloc( 8, 8 ) == pad );
        CHECK( ring.head() == 0 );
        CHECK( ring.used() == pad + 8 );
        CHECK( ring.alloc( 40, 1 ) == pad + 8 );
        ring.release( pad );
        CHECK( ring.head() == pad + 8 );
        CHECK( ring.alloc( 8, 8 ) == pad + 48 );

        // An aligned block at the buffer's start lies behind the same padding, and may end
        // where the search for the oldest block began.
        CHECK( ring.alloc( 16, 8 ) == ring.refused );
        CHECK( ring.alloc( 8, 8 ) == pad );
        CHECK( ring.wrapped() == pad + 8 );
        CHECK( ring.used() == 64 );
        CHECK( ring.alloc( 1 ) == ring.refused );

        ring.release( pad + 8 );
        CHECK( ring.alloc( 1, 1 ) == pad + 8 );
        CHECK( ring.alloc( 8, 8 ) == pad + 16 );

        // The block at the start becomes the oldest one, with its padding.
        ring.release( pad + 48 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == pad + 24 );
        CHECK( ring.used() == pad + 24 );
        ring.release( pad );
        CHECK( ring.head() == pad + 8 );
        ring.release( pad + 8 );
        ring.release( pad + 16 );
        CHECK( ring.used() == 0 );

        // No address in a buffer of this size satisfies the alignment.
        checked_fifo< uint8_t, 1, 1 > one;
        CHECK( one.alloc( 1, 2 ) == one.refused );
        CHECK( one.alloc( 1, 1 ) == 0 );
        one.release( 0 );
}

TEST_CASE_TEMPLATE(
    "fifo_buffer_memory - buffers of no byte, of one and of three",
    Index,
    uint8_t,
    uint16_t,
    uint32_t )
{
        checked_fifo< Index, 0 > none;
        CHECK( none.alloc( 1 ) == none.refused );
        CHECK( none.alloc( 0 ) == none.refused );

        checked_fifo< Index, 1 > one;
        CHECK( one.alloc( 2 ) == one.refused );
        CHECK( one.alloc( 1 ) == 0 );
        CHECK( one.used() == 1 );
        CHECK( one.alloc( 1 ) == one.refused );
        one.release( 0 );
        CHECK( one.alloc( 1 ) == 0 );
        one.release( 0 );
        CHECK( one.used() == 0 );

        checked_fifo< Index, 3 > three;
        CHECK( three.alloc( 2 ) == 0 );
        CHECK( three.alloc( 2 ) == three.refused );
        CHECK( three.alloc( 1 ) == 2 );
        CHECK( three.alloc( 1 ) == three.refused );
        three.release( 0 );
        CHECK( three.alloc( 3 ) == three.refused );
        // The wrapped block ends where the oldest one begins.
        CHECK( three.alloc( 2 ) == 0 );
        CHECK( three.used() == 3 );
        CHECK( three.alloc( 1 ) == three.refused );
        three.release( 2 );
        CHECK( three.head() == 0 );
        CHECK( three.tail() == 2 );
        CHECK( three.alloc( 1 ) == 2 );
        three.release( 0 );
        three.release( 2 );
        CHECK( three.used() == 0 );
}

TEST_CASE_TEMPLATE(
    "fifo_buffer_memory - a buffer as large as its index type allows",
    Index,
    uint8_t,
    uint16_t )
{
        constexpr std::size_t       size = std::numeric_limits< Index >::max();
        checked_fifo< Index, size > ring;
        std::size_t const           half = size / 2;

        // One block takes the buffer and ends at the largest offset the index type holds.
        CHECK( ring.alloc( size ) == 0 );
        CHECK( ring.tail() == size );
        CHECK( ring.used() == size );
        CHECK( ring.alloc( 1 ) == ring.refused );
        ring.release( 0 );
        CHECK( ring.used() == 0 );

        CHECK( ring.alloc( half ) == 0 );
        CHECK( ring.alloc( size - half ) == half );
        CHECK( ring.tail() == size );
        ring.release( 0 );

        // Blocks wrap and fill the ring up to the oldest block.
        CHECK( ring.alloc( half - 10 ) == 0 );
        CHECK( ring.alloc( 11 ) == ring.refused );
        CHECK( ring.alloc( 10 ) == half - 10 );
        CHECK( ring.wrapped() == half );
        CHECK( ring.used() == size );
        ring.release( half );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == half );

        // A block of one byte at the buffer's last byte.
        CHECK( ring.alloc( size - half - 1 ) == half );
        CHECK( ring.alloc( 1 ) == size - 1 );
        CHECK( ring.tail() == size );
        ring.release( 0 );
        ring.release( half - 10 );
        ring.release( half );
        CHECK( ring.head() == size - 1 );
        CHECK( ring.used() == 1 );

        // The first aligned address behind the buffer's end is one past the largest offset.
        CHECK( ring.alloc( 8, 8 ) == 0 );
        CHECK( ring.wrapped() == 8 );
        CHECK( ring.used() == 9 );
        ring.release( size - 1 );
        CHECK( ring.head() == 0 );
        CHECK( ring.tail() == 8 );
        ring.release( 0 );
        CHECK( ring.used() == 0 );
}

// Requests that no ring takes, whatever it holds: of no byte, of more than the buffer, and of
// sizes that come out small when an offset is added to them or when they are cut to the index
// type.
template < typename Ring >
static void fifo_refuses_what_cannot_fit( Ring& ring )
{
        constexpr std::size_t max = std::numeric_limits< std::size_t >::max();
        using index_type          = typename Ring::mem_type::index_type;
        for ( std::size_t const align : { 1U, 8U, 64U } ) {
                CAPTURE( align );
                CHECK( ring.alloc( 0, align ) == ring.refused );
                CHECK( ring.alloc( Ring::size + 1, align ) == ring.refused );
                CHECK( ring.alloc( max, align ) == ring.refused );
                CHECK( ring.alloc( max - 7, align ) == ring.refused );
                CHECK( ring.alloc( max - Ring::size + 1, align ) == ring.refused );
                CHECK( ring.alloc( ( std::size_t{ 1 } << 31 ) + 16, align ) == ring.refused );
                // Zero and eight bytes once the offset of the newest block's end is added.
                for ( std::size_t const end : { ring.tail(), ring.wrapped() } ) {
                        if ( end <= 8 )
                                continue;
                        CHECK( ring.alloc( max - end + 1, align ) == ring.refused );
                        CHECK( ring.alloc( max - end + 9, align ) == ring.refused );
                }
                // One byte once cut to the index type.
                if constexpr ( sizeof( index_type ) < sizeof( std::size_t ) )
                        CHECK(
                            ring.alloc(
                                ( std::size_t{ 1 } << ( 8 * sizeof( index_type ) ) ) + 1, align ) ==
                            ring.refused );
        }
}

TEST_CASE_TEMPLATE(
    "fifo_buffer_memory - a request of no byte or of more than the buffer is refused",
    Index,
    uint8_t,
    uint16_t,
    uint32_t,
    std::size_t )
{
        checked_fifo< Index, 64 > ring;

        fifo_refuses_what_cannot_fit( ring );
        CHECK( ring.alloc( 20 ) == 0 );
        CHECK( ring.alloc( 20 ) == 20 );
        fifo_refuses_what_cannot_fit( ring );
        CHECK( ring.alloc( 20 ) == 40 );
        ring.release( 0 );
        fifo_refuses_what_cannot_fit( ring );
        // Blocks at the buffer's start.
        CHECK( ring.alloc( 8 ) == 0 );
        fifo_refuses_what_cannot_fit( ring );
        // A full ring.
        CHECK( ring.alloc( 12 ) == 8 );
        CHECK( ring.used() == 64 );
        fifo_refuses_what_cannot_fit( ring );

        for ( std::size_t const at : { 20U, 40U, 0U, 8U } )
                ring.release( at );
        fifo_refuses_what_cannot_fit( ring );
        CHECK( ring.alloc( 64 ) == 0 );
        fifo_refuses_what_cannot_fit( ring );
        ring.release( 0 );
        CHECK( ring.used() == 0 );
}

TEST_CASE( "fifo_buffer_memory - _is_oldest() accepts the oldest block of one alignment only" )
{
        checked_fifo< uint8_t, 64 >    ring;
        std::array< std::size_t, 4 >   at{};
        fifo_buffer_memory< uint8_t >& mem = ring.mem;

        // Nothing passes in an empty ring.
        CHECK( !mem._is_oldest( ring.storage.data(), 8, 4 ) );

        for ( std::size_t& a : at )
                a = ring.alloc( 12, 4 );
        ring.release( at[0] );

        // Each live block with its own size and alignment: checked_fifo expects the oldest one
        // to pass and no other, after every call.
        uint8_t* const oldest = ring.storage.data() + at[1];
        CHECK( mem._is_oldest( oldest, 12, 4 ) );
        // A size that ends behind the newest block, or no size.
        CHECK( mem._is_oldest( oldest, 36, 4 ) );
        CHECK( !mem._is_oldest( oldest, 37, 4 ) );
        CHECK( !mem._is_oldest( oldest, 0, 4 ) );
        // An address in the block or in front of it.
        CHECK( !mem._is_oldest( oldest + 4, 8, 4 ) );
        CHECK( !mem._is_oldest( oldest - 4, 12, 4 ) );
        // An alignment that would have put the block elsewhere.
        CHECK( !mem._is_oldest( oldest, 12, 8 ) );
        // The freed block, a second time.
        CHECK( !mem._is_oldest( ring.storage.data() + at[0], 12, 4 ) );

        // Once a block lies at the buffer's start, a size counts up to the last block in front
        // of the buffer's end.
        CHECK( ring.alloc( 8, 4 ) == 48 );
        CHECK( ring.alloc( 12, 4 ) == 0 );
        CHECK( mem._is_oldest( oldest, 44, 4 ) );
        CHECK( !mem._is_oldest( oldest, 45, 4 ) );
        CHECK( !mem._is_oldest( ring.storage.data(), 12, 4 ) );

        for ( std::size_t const a : { at[1], at[2], at[3], std::size_t{ 48 } } )
                ring.release( a );
        CHECK( mem._is_oldest( ring.storage.data(), 12, 4 ) );
        ring.release( 0 );
        CHECK( !mem._is_oldest( ring.storage.data(), 12, 4 ) );
}

TEST_CASE( "fifo_buffer_memory - _is_oldest() accepts a block whose padding holds every older one" )
{
        checked_fifo< uint8_t, 64 >    ring;
        fifo_buffer_memory< uint8_t >& mem = ring.mem;

        CHECK( ring.alloc( 1, 1 ) == 0 );
        CHECK( ring.alloc( 2, 1 ) == 1 );
        CHECK( ring.alloc( 3, 1 ) == 3 );
        CHECK( ring.alloc( 8, 8 ) == 8 );
        CHECK( ring.alloc( 8, 8 ) == 16 );
        // The first address behind offset zero that eight divides is offset zero.
        CHECK( !mem._is_oldest( ring.storage.data() + 8, 8, 8 ) );

        // The blocks at 1 and 3 lie in the seven bytes between the freed block and the block
        // at 8, which is where a block aligned to eight would lie if it were the oldest.
        ring.release( 0 );
        CHECK( mem._is_oldest( ring.storage.data() + 1, 2, 1 ) );
        CHECK( mem._is_oldest( ring.storage.data() + 8, 8, 8 ) );
        CHECK( !mem._is_oldest( ring.storage.data() + 3, 3, 1 ) );
        CHECK( !mem._is_oldest( ring.storage.data() + 16, 8, 8 ) );

        ring.release( 1 );
        CHECK( mem._is_oldest( ring.storage.data() + 8, 8, 8 ) );
        ring.release( 3 );
        ring.release( 8 );
        ring.release( 16 );
        CHECK( ring.used() == 0 );
}

// A run of random calls on a ring that starts `Skew` bytes behind an aligned address: sizes up
// to `MaxBlock`, alignments up to `MaxAlign`.
template <
    typename IndexType,
    std::size_t Size,
    std::size_t Skew,
    std::size_t MaxBlock,
    std::size_t MaxAlign,
    unsigned    Seed,
    int         Steps >
struct fifo_random_run
{
        using ring_type = checked_fifo< IndexType, Size, Skew >;

        static constexpr std::size_t max_block = MaxBlock;
        static constexpr std::size_t max_align = MaxAlign;
        static constexpr unsigned    seed      = Seed;
        static constexpr int         steps     = Steps;
};

using fifo_random_u8_tiny   = fifo_random_run< uint8_t, 12, 0, 4, 2, 1, 4000 >;
using fifo_random_u8_small  = fifo_random_run< uint8_t, 48, 3, 10, 8, 2, 6000 >;
using fifo_random_u8_max    = fifo_random_run< uint8_t, 255, 0, 40, 64, 3, 8000 >;
using fifo_random_u8_skewed = fifo_random_run< uint8_t, 255, 61, 40, 64, 4, 8000 >;
using fifo_random_u16       = fifo_random_run< uint16_t, 512, 5, 40, 16, 42, 10000 >;
using fifo_random_u16_max   = fifo_random_run< uint16_t, 65535, 0, 4000, 64, 5, 1500 >;
using fifo_random_u32       = fifo_random_run< uint32_t, 512, 1, 40, 16, 6, 6000 >;
using fifo_random_u32_large = fifo_random_run< uint32_t, 80000, 9, 4000, 64, 7, 1500 >;
using fifo_random_size      = fifo_random_run< std::size_t, 300, 2, 30, 8, 8, 6000 >;

TEST_CASE_TEMPLATE(
    "fifo_buffer_memory - random allocations and frees of the oldest block keep the ring "
    "consistent",
    Run,
    fifo_random_u8_tiny,
    fifo_random_u8_small,
    fifo_random_u8_max,
    fifo_random_u8_skewed,
    fifo_random_u16,
    fifo_random_u16_max,
    fifo_random_u32,
    fifo_random_u32_large,
    fifo_random_size )
{
        using ring_type = typename Run::ring_type;
        static_assert( Run::max_align <= ring_type::max_align );
        // The larger rings do not fit the stack of every platform.
        auto const       ring_owner = std::make_unique< ring_type >();
        ring_type&       ring       = *ring_owner;
        std::minstd_rand rng{ Run::seed };

        // The ring fills until it refuses requests, then drains to none or to a few blocks.
        bool        growing   = true;
        std::size_t low_water = 0;
        int         refusals = 0, wraps = 0, drains = 0, full = 0;
        for ( int step = 0; step < Run::steps; ++step ) {
                CAPTURE( step );
                if ( ring.live.empty() || rng() % 4 < ( growing ? 3U : 1U ) ) {
                        // Half of the blocks are small ones.
                        std::size_t const limit =
                            rng() % 2 == 0 ? Run::max_block : Run::max_block / 8;
                        std::size_t const size  = 1 + rng() % std::max< std::size_t >( limit, 1 );
                        std::size_t const align = std::size_t{ 1 }
                                                  << ( rng() % std::bit_width( Run::max_align ) );
                        std::size_t const newest =
                            ring.live.empty() ? 0 : ring.offset_of( ring.live.back() );
                        std::size_t const at = ring.alloc( size, align );
                        if ( at == ring.refused ) {
                                ++refusals;
                                if ( rng() % 4 == 0 ) {
                                        growing   = false;
                                        low_water = rng() % 2 == 0 ? 0 : 1 + rng() % 3;
                                }
                        } else if ( at < newest ) {
                                ++wraps;
                        }
                        if ( ring.used() == ring_type::size )
                                ++full;
                } else {
                        ring.release_oldest();
                        if ( ring.live.empty() )
                                ++drains;
                        if ( ring.live.size() <= low_water )
                                growing = true;
                }
        }
        CHECK( refusals > 0 );
        CHECK( wraps > 0 );
        CHECK( drains > 0 );
        // Only the smallest ring is certain to fill to the last byte.
        if ( ring_type::size <= 12 )
                CHECK( full > 0 );
}

// The offset the search for the oldest live block of a ring began at, and the offset and size
// of each live block: what decides where every later block goes.
using fifo_ring_state = std::pair< std::size_t, std::vector< std::array< std::size_t, 2 > > >;

template < typename Ring >
static fifo_ring_state fifo_state_of( Ring const& ring )
{
        fifo_ring_state state{ ring.searched_from.empty() ? 0 : ring.searched_from.front(), {} };
        for ( auto const& block : ring.live )
                state.second.push_back( { ring.offset_of( block ), block.size } );
        return state;
}

// What explore_fifo() found.
struct fifo_exploration
{
        std::size_t states      = 0;
        std::size_t allocations = 0;
        std::size_t refusals    = 0;
        std::size_t wraps       = 0;
        std::size_t full        = 0;
};

// Reaches every state of `Ring` that allocations of `shapes` and frees of the oldest block
// lead to from the empty ring, and makes every such call in each of them.
template < typename Ring >
static fifo_exploration explore_fifo( std::vector< block_shape > const& shapes )
{
        fifo_exploration                      found;
        std::map< fifo_ring_state, bool >     seen;
        std::deque< std::unique_ptr< Ring > > todo;
        todo.push_back( std::make_unique< Ring >() );
        seen[fifo_state_of( *todo.front() )] = true;

        while ( !todo.empty() ) {
                std::unique_ptr< Ring > const ring = std::move( todo.front() );
                todo.pop_front();
                ++found.states;
                if ( ring->used() == Ring::size )
                        ++found.full;

                // A free of the oldest block, then each allocation.
                for ( std::size_t op = 0; op <= shapes.size(); ++op ) {
                        auto next = std::make_unique< Ring >();
                        ring->copy_to( *next );
                        if ( op == 0 ) {
                                if ( next->live.empty() )
                                        continue;
                                next->release_oldest();
                        } else {
                                auto const [size, align] = shapes[op - 1];
                                std::size_t const newest =
                                    next->live.empty() ? 0 : next->offset_of( next->live.back() );
                                std::size_t const at = next->alloc( size, align );
                                if ( at == Ring::refused ) {
                                        ++found.refusals;
                                        continue;
                                }
                                ++found.allocations;
                                if ( at < newest )
                                        ++found.wraps;
                        }
                        if ( seen.emplace( fifo_state_of( *next ), true ).second )
                                todo.push_back( std::move( next ) );
                }
        }
        return found;
}

using fifo_small_ring          = checked_fifo< uint8_t, 8 >;
using fifo_small_ring_skewed_1 = checked_fifo< uint8_t, 7, 1 >;
using fifo_small_ring_skewed_3 = checked_fifo< uint16_t, 9, 3 >;

TEST_CASE_TEMPLATE(
    "fifo_buffer_memory - every state of a small ring",
    Ring,
    fifo_small_ring,
    fifo_small_ring_skewed_1,
    fifo_small_ring_skewed_3 )
{
        std::vector< block_shape > const shapes{
            { 1, 1 },
            { 2, 1 },
            { 3, 1 },
            { 5, 1 },
            { 1, 2 },
            { 2, 2 },
            { 1, 4 },
            { 4, 4 },
            { 0, 1 },
            { Ring::size + 1, 1 } };
        fifo_exploration const found = explore_fifo< Ring >( shapes );
        CAPTURE( found.states );
        CAPTURE( found.allocations );
        CHECK( found.states > 1000 );
        CHECK( found.refusals > found.states );
        CHECK( found.wraps > 100 );
        CHECK( found.full > 10 );
}

// Queue elements of several sizes and alignments.
struct fifo_small
{
        uint8_t id;
};

struct fifo_wide
{
        uint64_t id;
};

struct fifo_large
{
        uint32_t                  id;
        std::array< uint8_t, 44 > payload;
};

struct alignas( 32 ) fifo_aligned
{
        uint32_t id;
};

// What a test saw of a queue element: its id, the size of its type and, of a fifo_large, the
// sum of its payload.
struct fifo_seen
{
        uint64_t    id;
        std::size_t type_size;
        unsigned    payload_sum;

        bool operator==( fifo_seen const& ) const = default;
};

static fifo_seen fifo_seen_of( auto const& ev )
{
        return { ev.id, sizeof( ev ), 0 };
}

static fifo_seen fifo_seen_of( fifo_large const& ev )
{
        return { ev.id, sizeof( ev ), std::accumulate( ev.payload.begin(), ev.payload.end(), 0U ) };
}

static fifo_large fifo_large_of( uint32_t id )
{
        fifo_large ev{ id, {} };
        for ( std::size_t i = 0; i < ev.payload.size(); ++i )
                ev.payload[i] = static_cast< uint8_t >( id * 13 + i );
        return ev;
}

// Pushes an element of the type `kind` picks. Returns what a consumer is to see of it, or
// nothing when the queue has no room.
template < typename Queue >
static std::optional< fifo_seen > fifo_try_push( Queue& q, unsigned kind, uint32_t id )
{
        auto const push = [&]( auto const& ev ) -> std::optional< fifo_seen > {
                if ( !q.try_push( ev ) )
                        return std::nullopt;
                return fifo_seen_of( ev );
        };
        switch ( kind % 4 ) {
        case 0:
                return push( fifo_small{ static_cast< uint8_t >( id ) } );
        case 1:
                return push( fifo_wide{ id } );
        case 2:
                return push( fifo_large_of( id ) );
        default:
                return push( fifo_aligned{ id } );
        }
}

// Pushes elements of type T until the queue refuses one; the number pushed.
template < typename T, typename Queue >
static std::size_t fifo_fill( Queue& q )
{
        std::size_t count = 0;
        for ( ;; ) {
                T ev{};
                ev.id = static_cast< decltype( T::id ) >( count );
                if ( !q.try_push( ev ) )
                        return count;
                ++count;
        }
}

// Takes `count` elements with try_pop() and expects them to be `first`, `first + 1` and so on.
template < typename Queue >
static void fifo_expect_ids( Queue& q, uint64_t first, std::size_t count )
{
        for ( std::size_t i = 0; i < count; ++i ) {
                auto v = q.try_pop();
                REQUIRE( v );
                uint64_t id = ~uint64_t{ 0 };
                v.visit( [&]( auto& ev ) {
                        id = ev.id;
                } );
                REQUIRE( id == first + i );
        }
}

using fifo_mem_t = fifo_buffer_memory< uint16_t >;

template < typename Mem >
using fifo_queue_over =
    async_queue< queue_default_cfg< Mem >, fifo_small, fifo_wide, fifo_large, fifo_aligned >;
using fifo_queue = fifo_queue_over< fifo_mem_t >;

struct fifo_parking_cfg : queue_default_cfg< fifo_mem_t >
{
        static constexpr async_queue_api pop_api  = async_queue_api::parking;
        static constexpr async_queue_api push_api = async_queue_api::parking;
};
using fifo_parking_queue =
    async_queue< fifo_parking_cfg, fifo_small, fifo_wide, fifo_large, fifo_aligned >;
using fifo_wide_queue = async_queue< fifo_parking_cfg, fifo_wide >;

TEST_CASE( "fifo_buffer_memory - a queue fills the buffer, drains and fills it again" )
{
        alignas( 64 ) std::array< uint8_t, 512 > buffer;
        fifo_mem_t                               mem{ std::span{ buffer } };
        fifo_queue                               q{ mem };

        REQUIRE( q.try_push( fifo_wide{ 0 } ) );
        std::size_t const node = mem.used_bytes();
        fifo_expect_ids( q, 0, 1 );
        CHECK( mem.used_bytes() == 0 );

        // As many nodes as the buffer has room for, with nothing between them.
        std::size_t const count = fifo_fill< fifo_wide >( q );
        CHECK( count == buffer.size() / node );
        CHECK( mem.used_bytes() == count * node );
        fifo_expect_ids( q, 0, count );
        CHECK( !q.try_pop() );
        CHECK( mem.used_bytes() == 0 );

        // One node in for each one out, round and round.
        CHECK( fifo_fill< fifo_wide >( q ) == count );
        for ( uint64_t i = 0; i < 20 * count; ++i ) {
                CAPTURE( i );
                CHECK( !q.try_push( fifo_wide{ 0 } ) );
                fifo_expect_ids( q, i < count ? i : 1000 + i - count, 1 );
                REQUIRE( q.try_push( fifo_wide{ 1000 + i } ) );
        }
        fifo_expect_ids( q, 1000 + 19 * count, count );
        CHECK( !q.try_pop() );
        CHECK( mem.used_bytes() == 0 );
}

TEST_CASE_TEMPLATE(
    "fifo_buffer_memory - a queue holds more nodes than over a circular_buffer_memory",
    Element,
    fifo_small,
    fifo_wide,
    fifo_large,
    fifo_aligned )
{
        alignas( 64 ) std::array< uint8_t, 512 > fifo_buffer;
        alignas( 64 ) std::array< uint8_t, 512 > circular_buffer;
        fifo_mem_t                               fifo_mem{ std::span{ fifo_buffer } };
        circular_buffer_memory< uint16_t >       circular_mem{ std::span{ circular_buffer } };
        fifo_queue                               fifo_q{ fifo_mem };
        fifo_queue_over< circular_buffer_memory< uint16_t > > circular_q{ circular_mem };

        std::size_t const in_fifo     = fifo_fill< Element >( fifo_q );
        std::size_t const in_circular = fifo_fill< Element >( circular_q );
        CAPTURE( in_fifo );
        CAPTURE( in_circular );
        CHECK( in_fifo > in_circular );
        // Nothing but the nodes, each at an address its alignment allows.
        std::size_t const node = fifo_mem.used_bytes() / in_fifo;
        CHECK( in_fifo == fifo_buffer.size() / node );
}

TEST_CASE( "fifo_buffer_memory - a queue of elements of several sizes and alignments keeps them" )
{
        alignas( 64 ) std::array< uint8_t, 1024 > buffer;
        fifo_mem_t                                mem{ std::span{ buffer } };
        fifo_queue                                q{ mem };
        std::deque< fifo_seen >                   queued;
        std::minstd_rand                          rng{ 3 };

        // The queue fills until it refuses elements, then drains to none or to a few.
        bool filling = true;
        int  refused = 0, wrapped = 0, drained = 0;
        for ( uint32_t step = 0; step < 20000; ++step ) {
                CAPTURE( step );
                if ( rng() % 4 < ( filling ? 3U : 1U ) ) {
                        std::size_t const used = mem.used_bytes();
                        if ( auto const seen = fifo_try_push( q, rng(), step ) ) {
                                queued.push_back( *seen );
                        } else {
                                ++refused;
                                CHECK( mem.used_bytes() == used );
                                if ( rng() % 3 == 0 )
                                        filling = false;
                        }
                        if ( mem._wrapped != 0 )
                                ++wrapped;
                        continue;
                }
                auto v = q.try_pop();
                REQUIRE( static_cast< bool >( v ) == !queued.empty() );
                if ( !v ) {
                        ++drained;
                        filling = true;
                        continue;
                }
                fifo_seen got{};
                v.visit( [&]( auto& ev ) {
                        got = fifo_seen_of( ev );
                } );
                REQUIRE( got == queued.front() );
                queued.pop_front();
                if ( queued.size() < rng() % 4 )
                        filling = true;
        }
        while ( auto v = q.try_pop() ) {
                fifo_seen got{};
                v.visit( [&]( auto& ev ) {
                        got = fifo_seen_of( ev );
                } );
                REQUIRE( !queued.empty() );
                REQUIRE( got == queued.front() );
                queued.pop_front();
        }
        CHECK( queued.empty() );
        CHECK( mem.used_bytes() == 0 );
        CHECK( refused > 0 );
        CHECK( wrapped > 0 );
        CHECK( drained > 0 );
}

struct fifo_pop_recv
{
        using receiver_concept = receiver_t;

        std::vector< fifo_seen >* log;

        template < typename Event >
        void set_value( Event& ev ) noexcept
        {
                log->push_back( fifo_seen_of( ev ) );
        }
};

TEST_CASE( "fifo_buffer_memory - pop() gives each node back once its receiver returns" )
{
        alignas( 64 ) std::array< uint8_t, 512 > buffer;
        fifo_mem_t                               mem{ std::span{ buffer } };
        fifo_parking_queue                       q{ mem };
        std::vector< fifo_seen >                 log, pushed;

        // A parked consumer takes the element inside the push.
        {
                auto op = q.pop().connect( fifo_pop_recv{ &log } );
                op.start();
                CHECK( log.empty() );
                auto const seen = fifo_try_push( q, 2, 7 );
                REQUIRE( seen );
                pushed.push_back( *seen );
                CHECK( log == pushed );
                CHECK( mem.used_bytes() == 0 );
        }

        // Queued elements go one for each pop(), oldest first, while more are queued.
        std::minstd_rand rng{ 9 };
        uint32_t         id      = 100;
        int              refused = 0, wrapped = 0;
        for ( int round = 0; round < 600; ++round ) {
                CAPTURE( round );
                for ( auto burst = 1 + rng() % 12; burst > 0; --burst ) {
                        if ( auto const seen = fifo_try_push( q, rng(), id ) ) {
                                pushed.push_back( *seen );
                                ++id;
                        } else {
                                ++refused;
                        }
                        if ( mem._wrapped != 0 )
                                ++wrapped;
                }
                for ( auto pops = rng() % 12; pops > 0 && log.size() < pushed.size(); --pops ) {
                        auto op = q.pop().connect( fifo_pop_recv{ &log } );
                        op.start();
                }
                REQUIRE( log.size() <= pushed.size() );
                REQUIRE( std::equal( log.begin(), log.end(), pushed.begin() ) );
        }
        while ( log.size() < pushed.size() ) {
                auto op = q.pop().connect( fifo_pop_recv{ &log } );
                op.start();
        }
        CHECK( log == pushed );
        CHECK( mem.used_bytes() == 0 );
        CHECK( refused > 0 );
        CHECK( wrapped > 0 );
}

static task< void >
fifo_consume( task_ctx&, fifo_wide_queue& q, std::vector< uint64_t >& got, std::size_t count )
{
        while ( got.size() < count ) {
                fifo_wide const ev = co_await q.pop_value();
                got.push_back( ev.id );
        }
}

TEST_CASE( "fifo_buffer_memory - a task that awaits pop_value() drains a queue over it" )
{
        constexpr std::size_t                    count = 2000;
        alignas( 64 ) std::array< uint8_t, 256 > buffer;
        fifo_mem_t                               mem{ std::span{ buffer } };
        nd_mem                                   frames;
        task_ctx                                 ctx{ frames };
        fifo_wide_queue                          q{ mem };
        std::vector< uint64_t >                  got;

        auto op = fifo_consume( ctx, q, got, count ).connect( _dummy_receiver{} );
        op.start();

        std::minstd_rand rng{ 13 };
        uint64_t         next    = 0;
        int              refused = 0, wrapped = 0;
        for ( int round = 0; round < 100000 && got.size() < count; ++round ) {
                for ( auto burst = rng() % 8; burst > 0 && next < count; --burst ) {
                        if ( q.try_push( fifo_wide{ next } ) )
                                ++next;
                        else
                                ++refused;
                        if ( mem._wrapped != 0 )
                                ++wrapped;
                }
                ctx.core.run_n( rng() % 6 );
        }

        std::vector< uint64_t > expected( count );
        std::iota( expected.begin(), expected.end(), uint64_t{ 0 } );
        CHECK( got == expected );
        CHECK( mem.used_bytes() == 0 );
        CHECK( refused > 0 );
        CHECK( wrapped > 0 );
}

struct fifo_done_recv
{
        using receiver_concept = receiver_t;

        bool* done;

        void set_value() noexcept
        {
                *done = true;
        }
};

TEST_CASE( "fifo_buffer_memory - a push() parked for memory completes once the oldest node goes" )
{
        alignas( 64 ) std::array< uint8_t, 256 > buffer;
        fifo_mem_t                               mem{ std::span{ buffer } };
        fifo_parking_queue                       q{ mem };

        uint32_t count = 0;
        while ( q.try_push( fifo_large_of( count ) ) )
                ++count;
        REQUIRE( count >= 2 );
        std::size_t const full = mem.used_bytes();

        bool done = false;
        auto op   = q.push( fifo_large_of( count ) ).connect( fifo_done_recv{ &done } );
        op.start();
        CHECK( !done );
        CHECK( mem.used_bytes() == full );

        auto const pop = [&] {
                fifo_seen got{};
                auto      v = q.try_pop();
                REQUIRE( v );
                v.visit( [&]( auto& ev ) {
                        got = fifo_seen_of( ev );
                } );
                return got;
        };

        // The oldest node goes, and the parked element takes its place at the buffer's start.
        CHECK( pop() == fifo_seen_of( fifo_large_of( 0 ) ) );
        CHECK( done );
        CHECK( mem._wrapped != 0 );
        CHECK( !q.try_push( fifo_large_of( 99 ) ) );

        // Everything comes out in the order it went in, the parked element last.
        for ( uint32_t i = 1; i <= count; ++i )
                CHECK( pop() == fifo_seen_of( fifo_large_of( i ) ) );
        CHECK( !q.try_pop() );
        CHECK( mem.used_bytes() == 0 );
}

struct fifo_pump_cfg : pump_default_cfg< task_ctx, task< void > >
{
        static constexpr bool is_stoppable = true;
};

// The handlers of the pumps and their handle() overloads, in a namespace of their own because
// ecor::handle names the customization point object.
namespace
{

        // Keeps each event for up to two turns of the task core, as its id says, then logs it.
        struct fifo_handler
        {
                std::vector< fifo_seen >* log;
                // Events that were not the same after the handler had kept them.
                int changed = 0;
        };

        template < typename Event >
        task< void > handle( task_ctx&, fifo_handler& h, Event& ev )
        {
                fifo_seen const seen = fifo_seen_of( ev );
                for ( uint64_t i = seen.id % 3; i > 0; --i )
                        co_await suspend;
                if ( seen != fifo_seen_of( ev ) )
                        ++h.changed;
                h.log->push_back( seen );
        }

        // Keeps an event for as many turns of the task core as its id says, then logs the id.
        struct fifo_log_handler
        {
                std::vector< uint64_t >* log;
        };

        task< void > handle( task_ctx&, fifo_log_handler& h, fifo_wide& ev )
        {
                for ( uint64_t i = ev.id; i > 0; --i )
                        co_await suspend;
                h.log->push_back( ev.id );
        }

}  // namespace

TEST_CASE( "fifo_buffer_memory - one event_pump drains a queue while its handler keeps each node" )
{
        constexpr uint32_t                       count = 3000;
        alignas( 64 ) std::array< uint8_t, 512 > buffer;
        fifo_mem_t                               mem{ std::span{ buffer } };
        nd_mem                                   frames;
        task_ctx                                 ctx{ frames };
        fifo_queue                               q{ mem };
        std::vector< fifo_seen >                 log, pushed;
        fifo_handler                             h{ &log };

        event_pump< fifo_pump_cfg, fifo_queue, fifo_handler& > p{ ctx, q, h };
        p.start();

        std::minstd_rand rng{ 5 };
        uint32_t         id      = 0;
        int              refused = 0, wrapped = 0;
        for ( int round = 0; round < 100000 && id < count; ++round ) {
                // A burst of pushes, some while a handler holds its node, then a few turns.
                for ( auto burst = rng() % 6; burst > 0; --burst ) {
                        if ( auto const seen = fifo_try_push( q, rng(), id ) ) {
                                pushed.push_back( *seen );
                                ++id;
                        } else {
                                ++refused;
                        }
                        if ( mem._wrapped != 0 )
                                ++wrapped;
                }
                ctx.core.run_n( rng() % 4 );
        }
        REQUIRE( id == count );
        for ( int i = 0; i < 100000 && log.size() < pushed.size(); ++i )
                ctx.core.run_once();
        // The pump gives the last node back once the handler's completion has reached it.
        ctx.core.run_n( 8 );

        CHECK( log == pushed );
        CHECK( h.changed == 0 );
        CHECK( mem.used_bytes() == 0 );
        CHECK( refused > 0 );
        CHECK( wrapped > 0 );

        auto stop_op = p.stop().connect( _dummy_receiver{} );
        stop_op.start();
        ctx.core.run_n( 16 );
        CHECK( frames.live == 0 );
}

// Memory resource that counts the blocks freed while an older block is still allocated.
struct fifo_order_log
{
        // In allocation order.
        std::deque< void* > allocated;
        int                 freed        = 0;
        int                 out_of_order = 0;

        void* allocate( std::size_t bytes, std::size_t align )
        {
                void* p = ::operator new( bytes, std::align_val_t( align ) );
                allocated.push_back( p );
                return p;
        }

        void deallocate( void* p, std::size_t /*bytes*/, std::size_t align )
        {
                ++freed;
                if ( allocated.front() != p )
                        ++out_of_order;
                std::erase( allocated, p );
                ::operator delete( p, std::align_val_t( align ) );
        }
};

struct fifo_log_cfg : queue_default_cfg< fifo_order_log >
{
        static constexpr async_queue_api pop_api = async_queue_api::parking;
};
using fifo_log_queue = async_queue< fifo_log_cfg, fifo_wide >;

using fifo_log_pump = event_pump< fifo_pump_cfg, fifo_log_queue, fifo_log_handler& >;

// A receiver of pop() that takes the next element as well while it holds the one it was given.
struct fifo_greedy_recv
{
        using receiver_concept = receiver_t;

        fifo_log_queue* q;

        void set_value( fifo_wide& ) noexcept
        {
                std::ignore = q->try_pop();
        }
};

TEST_CASE( "fifo_buffer_memory - which queue setups free their nodes oldest first" )
{
        fifo_order_log          mem;
        nd_mem                  frames;
        task_ctx                ctx{ frames };
        fifo_log_queue          q{ mem };
        std::vector< uint64_t > log;
        fifo_log_handler        h{ &log };

        auto const stop_pump = [&]( fifo_log_pump& p ) {
                auto stop_op = p.stop().connect( _dummy_receiver{} );
                stop_op.start();
                ctx.core.run_n( 16 );
        };

        SUBCASE( "try_pop() does" )
        {
                for ( uint64_t id = 0; id < 4; ++id )
                        REQUIRE( q.try_push( fifo_wide{ id } ) );
                fifo_expect_ids( q, 0, 2 );
                REQUIRE( q.try_push( fifo_wide{ 4 } ) );
                fifo_expect_ids( q, 2, 3 );
                CHECK( mem.freed == 5 );
                CHECK( mem.out_of_order == 0 );
        }

        SUBCASE( "pop() does, parked or not" )
        {
                std::vector< fifo_seen > seen;
                auto                     parked = q.pop().connect( fifo_pop_recv{ &seen } );
                parked.start();
                for ( uint64_t id = 0; id < 4; ++id )
                        REQUIRE( q.try_push( fifo_wide{ id } ) );
                for ( int i = 0; i < 3; ++i ) {
                        auto op = q.pop().connect( fifo_pop_recv{ &seen } );
                        op.start();
                }
                CHECK( seen.size() == 4 );
                CHECK( mem.freed == 4 );
                CHECK( mem.out_of_order == 0 );
        }

        SUBCASE( "one event_pump does, however long its handler keeps a node" )
        {
                fifo_log_pump p{ ctx, q, h };
                p.start();
                for ( uint64_t const id : { 2U, 0U, 1U, 3U, 0U } )
                        REQUIRE( q.try_push( fifo_wide{ id } ) );
                ctx.core.run_n( 64 );
                CHECK( log == std::vector< uint64_t >{ 2, 0, 1, 3, 0 } );
                CHECK( mem.freed == 5 );
                CHECK( mem.out_of_order == 0 );
                stop_pump( p );
        }

        SUBCASE( "two event_pumps do not: the node of the faster handler goes first" )
        {
                fifo_log_pump a{ ctx, q, h };
                fifo_log_pump b{ ctx, q, h };
                a.start();
                b.start();
                REQUIRE( q.try_push( fifo_wide{ 3 } ) );
                REQUIRE( q.try_push( fifo_wide{ 0 } ) );
                ctx.core.run_n( 64 );
                CHECK( log == std::vector< uint64_t >{ 0, 3 } );
                CHECK( mem.freed == 2 );
                CHECK( mem.out_of_order == 1 );
                stop_pump( a );
                stop_pump( b );
        }

        SUBCASE( "an event_pump beside try_pop() does not" )
        {
                fifo_log_pump p{ ctx, q, h };
                p.start();
                ctx.core.run_n( 4 );
                // The pump, parked on the queue, takes the first node and holds it while the
                // second one is taken.
                REQUIRE( q.try_push( fifo_wide{ 3 } ) );
                REQUIRE( q.try_push( fifo_wide{ 0 } ) );
                fifo_expect_ids( q, 0, 1 );
                CHECK( mem.freed == 1 );
                CHECK( mem.out_of_order == 1 );
                ctx.core.run_n( 64 );
                CHECK( mem.freed == 2 );
                stop_pump( p );
        }

        SUBCASE( "a pop() receiver that takes another element inside set_value() does not" )
        {
                REQUIRE( q.try_push( fifo_wide{ 0 } ) );
                REQUIRE( q.try_push( fifo_wide{ 1 } ) );
                auto op = q.pop().connect( fifo_greedy_recv{ &q } );
                op.start();
                CHECK( mem.freed == 2 );
                CHECK( mem.out_of_order == 1 );
        }

        SUBCASE( "two queues over one resource do not" )
        {
                fifo_log_queue other{ mem };
                REQUIRE( q.try_push( fifo_wide{ 0 } ) );
                REQUIRE( other.try_push( fifo_wide{ 1 } ) );
                fifo_expect_ids( other, 1, 1 );
                CHECK( mem.out_of_order == 1 );
                fifo_expect_ids( q, 0, 1 );
                CHECK( mem.freed == 2 );
        }
        CHECK( mem.allocated.empty() );
        CHECK( frames.live == 0 );
}

static ecor::task< std::vector< int > > pass_data_f( task_ctx& )
{
        std::vector< int > data = { 1, 2, 3, 4, 5 };
        co_return data;
};

static ecor::task< void > pass_data_g( task_ctx& ctx )
{
        std::vector< int > received_data = co_await pass_data_f( ctx );
        CHECK( received_data.size() == 5 );
        CHECK( received_data[0] == 1 );
        CHECK( received_data[4] == 5 );
};

TEST_CASE( "task - pass data" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };


        auto h = pass_data_g( ctx ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_once();
}

static ecor::task< void > multiple_set_value_f( task_ctx&, auto& source )
{
        for ( int i = 0; i < 3; ++i )
                co_await as_variant( source.schedule() );
};

TEST_CASE( "broadcast - multiple set_value" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t( int ), set_value_t( float ) > source;


        auto h = multiple_set_value_f( ctx, source ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_n( 10 );
        broadcast( source, []( auto& e ) {
                e.set_value( 42 );
        } );

        ctx.core.run_n( 10 );
        broadcast( source, []( auto& e ) {
                e.set_value( 3.14f );
        } );

        ctx.core.run_n( 10 );
}

namespace
{
        struct _broadcast_counting_receiver
        {
                using receiver_concept = ecor::receiver_t;

                int* count;

                void set_value( std::string ) noexcept
                {
                        ++( *count );
                }

                void set_error( task_error ) noexcept
                {
                }

                void set_stopped() noexcept
                {
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };
}  // namespace

TEST_CASE( "ll_source::broadcast calls each subscriber exactly once" )
{
        // Regression test: broadcast() previously called for_each_node
        // (which visits all nodes) AND then ran a second manual loop over the same
        // nodes. Every subscriber was therefore invoked twice per set_value / set_error
        // / set_stopped call. The second invocation caused a placement-new on an already
        // constructed value inside _awaitable_expected, leaking the first allocation.

        ll_source< unit, set_value_t( std::string ) > src;

        SUBCASE( "single subscriber" )
        {
                int  count = 0;
                auto op    = src.schedule().connect( _broadcast_counting_receiver{ &count } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_value( std::string( "hello" ) );
                } );

                CHECK( count == 1 );
        }

        SUBCASE( "two subscribers" )
        {
                int  count_a = 0, count_b = 0;
                auto op_a = src.schedule().connect( _broadcast_counting_receiver{ &count_a } );
                op_a.start();
                auto op_b = src.schedule().connect( _broadcast_counting_receiver{ &count_b } );
                op_b.start();

                broadcast( src, []( auto& e ) {
                        e.set_value( std::string( "hello" ) );
                } );

                CHECK( count_a == 1 );
                CHECK( count_b == 1 );
        }
}

struct bc_stop_recv
{
        using receiver_concept = receiver_t;

        int*               values;
        int*               stops;
        inplace_stop_token token{};

        void set_value( int /*v*/ )
        {
                ++*values;
        }

        void set_stopped()
        {
                ++*stops;
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { token };
        }
};

TEST_CASE( "broadcast - a source that polls stop completes stopped entries stopped" )
{
        ll_source< unit, set_value_t( int ), set_stopped_t(), get_stopped_t() > src;
        inplace_stop_source                                                     stop;
        int  values = 0, stops = 0, seen = 0;
        auto live    = src.schedule().connect( bc_stop_recv{ &values, &stops } );
        auto stopped = src.schedule().connect( bc_stop_recv{ &values, &stops, stop.get_token() } );
        live.start();
        stopped.start();
        stop.request_stop();

        CHECK( broadcast( src, [&]( auto& e ) {
                       ++seen;
                       e.set_value( 1 );
               } ) == 1 );
        CHECK( seen == 1 );
        CHECK( values == 1 );
        CHECK( stops == 1 );
        CHECK( src.empty() );
}

struct _check_error_receiver
{
        using receiver_concept = ecor::receiver_t;

        task_error& err;

        void set_value()
        {
        }

        void set_error( task_error e )
        {
                err = e;
        }

        void set_stopped()
        {
        }
};

static ecor::task< void > task_alloc_error_f( task_ctx&, bool& lambda_triggered )
{
        lambda_triggered = true;
        co_return;
};

TEST_CASE( "task - allocation error" )
{
        std::array< uint8_t, 1 >                           buffer_storage;
        std::span< uint8_t, 1 >                            buffer_span{ buffer_storage };
        circular_buffer_memory< smallest_index_type< 1 > > mem{ buffer_span };
        task_ctx                                           ctx{ mem };
        bool                                               lambda_triggered = false;


        task_error err = task_error::none;

        auto h =
            task_alloc_error_f( ctx, lambda_triggered ).connect( _check_error_receiver{ err } );
        h.start();
        CHECK_EQ( err, task_error::task_allocation_failure );
        CHECK_EQ( lambda_triggered, false );
        ctx.core.run_once();
}

struct task_cfg
{
        using error_signatures =
            completion_signatures< set_error_t( std::string ), set_error_t( task_error ) >;
        using trace_type = task_default_trace;

        static task_error convert_error( task_error err ) noexcept
        {
                return err;
        }
};
using my_task = ecor::task< void, task_cfg >;

static my_task task_error_ext_f( task_ctx& )
{
        co_await just_error( std::string{ "custom error occurred" } );
};

TEST_CASE( "task - error extension" )
{
        nd_mem      mem;
        task_ctx    ctx{ mem };
        std::string err_msg;
        struct my_receiver
        {
                using receiver_concept = ecor::receiver_t;

                std::string& err_msg;

                void set_value()
                {
                }

                void set_error( task_error e )
                {
                        err_msg = "task_error: " + std::to_string( static_cast< int >( e ) );
                }

                void set_error( std::string msg )
                {
                        err_msg = std::move( msg );
                }

                void set_stopped()
                {
                }
        };

        auto h = task_error_ext_f( ctx ).connect( my_receiver{ err_msg } );
        h.start();
        ctx.core.run_once();
        CHECK_EQ( err_msg, "custom error occurred" );
}

/// Error type that is constructible from task_error but is not task_error itself.
struct task_error_wrap
{
        task_error inner;
        /*implicit*/ task_error_wrap( task_error e ) noexcept
          : inner( e )
        {
        }
};

struct task_cfg_convertible
{
        // No exact set_error_t(task_error) — only set_error_t(task_error_wrap) and
        // set_error_t(std::string). The concept must accept this because task_error_wrap
        // is constructible from task_error.
        using error_signatures =
            completion_signatures< set_error_t( task_error_wrap ), set_error_t( std::string ) >;
        using trace_type = task_default_trace;

        static task_error_wrap convert_error( task_error err ) noexcept
        {
                return err;
        }
};

static_assert( ecor::task_config< task_cfg_convertible > );

// Tasks of one configuration awaiting one sender share the awaitable whatever their value
// types, and with it the receiver, the operation state and its rows.
using _shared_await_src = ll_source< unit, set_value_t() >;
static_assert( std::same_as<
               decltype( std::declval< task< void >::promise_type& >().await_transform(
                   std::declval< _shared_await_src& >().schedule() ) ),
               decltype( std::declval< task< int >::promise_type& >().await_transform(
                   std::declval< _shared_await_src& >().schedule() ) ) > );

struct _convertible_cfg_receiver
{
        using receiver_concept = ecor::receiver_t;

        task_error_wrap* result;

        void set_value()
        {
        }
        void set_error( task_error_wrap e )
        {
                *result = e;
        }
        void set_error( std::string )
        {
        }
        void set_stopped()
        {
        }
};

static ecor::task< void, task_cfg_convertible > task_error_convertible_f( task_ctx& )
{
        throw 42;  // completes with set_error(task_error::task_unhandled_exception)
        co_return;
}

TEST_CASE( "task_config - error_signatures with type constructible from task_error" )
{
        nd_mem          mem;
        task_ctx        ctx{ mem };
        task_error_wrap received{ task_error::none };

        auto h = task_error_convertible_f( ctx ).connect( _convertible_cfg_receiver{ &received } );
        h.start();
        ctx.core.run_once();
        CHECK_EQ( received.inner, task_error::task_unhandled_exception );
}

// ---------------------------------------------------------------------------
// co_yield with_error(E) where E is convertible to a configured error type
// but E itself is NOT listed in error_signatures.
// ---------------------------------------------------------------------------

namespace
{
        struct _yield_base_error
        {
                int code = 0;
        };

        /// Convertible to _yield_base_error but not the same type.
        struct _yield_derived_error
        {
                int          code = 0;
                /*implicit*/ operator _yield_base_error() const noexcept
                {
                        return { code };
                }
        };

        struct _task_cfg_yield_convertible
        {
                using error_signatures = completion_signatures<
                    set_error_t( _yield_base_error ),
                    set_error_t( task_error ) >;
                using trace_type = task_default_trace;

                static task_error convert_error( task_error err ) noexcept
                {
                        return err;
                }
        };

        struct _yield_convertible_recv
        {
                using receiver_concept = ecor::receiver_t;
                _yield_base_error* received;

                void set_value() noexcept
                {
                }
                void set_error( _yield_base_error e ) noexcept
                {
                        *received = e;
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };
}  // namespace

static ecor::task< void, _task_cfg_yield_convertible > yield_convertible_f( task_ctx& )
{
        // _yield_derived_error is NOT in error_signatures, but it is implicitly
        // convertible to _yield_base_error which IS — this must compile and route
        // the error through the _yield_base_error vtable slot.
        co_yield with_error( _yield_derived_error{ 42 } );
}

TEST_CASE( "task - co_yield with_error type convertible to configured error type" )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        _yield_base_error received{};

        auto h = yield_convertible_f( ctx ).connect( _yield_convertible_recv{ &received } );
        h.start();
        ctx.core.run_once();
        CHECK_EQ( received.code, 42 );
}

// ---------------------------------------------------------------------------
// task_context concept tests

namespace
{
        /// Custom context with extra state — the pattern recommended in the README.
        /// query() methods return task_core& and task_memory_resource& respectively,
        /// which are convertible to (but not merely equal to) the erased types.
        struct _custom_ctx
        {
                ecor::task_core            core;
                ecor::task_memory_resource alloc;
                int                        device_id = 7;

                _custom_ctx( auto& mem )
                  : alloc( mem )
                {
                }

                ecor::task_core& query( ecor::get_task_core_t ) noexcept
                {
                        return core;
                }
                ecor::task_memory_resource& query( ecor::get_memory_resource_t ) noexcept
                {
                        return alloc;
                }
        };

        static_assert( ecor::task_context< task_ctx > );
        static_assert( ecor::task_context< _custom_ctx > );
        // Negative: query exists but returns the wrong type — concept must be unsatisfied.
        struct _wrong_ctx
        {
                int query( ecor::get_task_core_t )
                {
                        return 0;
                }
                int query( ecor::get_memory_resource_t )
                {
                        return 0;
                }
        };
        static_assert( !ecor::task_context< _wrong_ctx > );
        // Negative: no query at all — unsatisfied, not a hard error.
        static_assert( !ecor::task_context< int > );
        static_assert( !ecor::task_context< ecor::task_core > );
        static_assert( !ecor::task_context< ecor::_tag< ecor::task_core > > );
}  // namespace

static ecor::task< int > _custom_ctx_task( _custom_ctx& ctx )
{
        co_return ctx.device_id;
}

TEST_CASE( "task_context - custom context with extra state" )
{
        nd_mem      mem;
        _custom_ctx ctx{ mem };
        int         result = 0;
        struct recv
        {
                using receiver_concept = ecor::receiver_t;
                int* r;
                void set_value( int v ) noexcept
                {
                        *r = v;
                }
                void set_error( ecor::task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };

        auto h = _custom_ctx_task( ctx ).connect( recv{ &result } );
        h.start();
        ctx.core.run_once();
        CHECK_EQ( result, 7 );
}

namespace
{
        /// Context whose queries return types derived from the core and the memory resource.
        struct _derived_core_ctx
        {
                struct core_t : ecor::task_core
                {
                };
                struct alloc_t : ecor::task_memory_resource
                {
                        using ecor::task_memory_resource::task_memory_resource;
                };

                core_t  core;
                alloc_t alloc;

                _derived_core_ctx( auto& mem )
                  : alloc( mem )
                {
                }

                core_t& query( ecor::get_task_core_t ) noexcept
                {
                        return core;
                }
                alloc_t& query( ecor::get_memory_resource_t ) noexcept
                {
                        return alloc;
                }
        };
}  // namespace

static ecor::task< void > derived_core_f( _derived_core_ctx&, bool& ran )
{
        ran = true;
        co_return;
}

TEST_CASE( "task_context - a context may return a type derived from task_core" )
{
        nd_mem            mem;
        _derived_core_ctx ctx{ mem };
        bool              ran = false;

        auto h = derived_core_f( ctx, ran ).connect( _dummy_receiver{} );
        h.start();
        CHECK( ctx.core.run_once() );
        CHECK( ran );
}

TEST_CASE( "inplace_stop_source - basic functionality" )
{
        // Test initial state
        inplace_stop_source source;
        CHECK( source.stop_possible() );
        CHECK( !source.stop_requested() );

        // Test getting a token
        inplace_stop_token token = source.get_token();
        CHECK( token.stop_possible() );
        CHECK( !token.stop_requested() );

        // Test request_stop
        bool stopped = source.request_stop();
        CHECK( stopped );  // First request should return true
        CHECK( source.stop_requested() );
        CHECK( token.stop_requested() );

        // Test subsequent request_stop returns false
        stopped = source.request_stop();
        CHECK( !stopped );  // Already stopped, should return false
        CHECK( source.stop_requested() );
}

namespace
{
        struct _stop_fn
        {
                std::function< void() >* f;

                void operator()() const noexcept
                {
                        ( *f )();
                }
        };
        using _stop_cb = inplace_stop_callback< _stop_fn >;
}  // namespace

TEST_CASE( "inplace_stop_source - a callback may destroy the source" )
{
        op_slot                   slot;
        std::optional< _stop_cb > cb1, cb2;
        std::vector< int >        calls;
        bool                      destroy_second = true;

        auto& source = slot.emplace_from( [] {
                return inplace_stop_source{};
        } );

        std::function< void() > on_first = [&] {
                calls.push_back( 1 );
                if ( destroy_second )
                        cb2.reset();
                cb1.reset();
                slot.destroy();
        };
        std::function< void() > on_second = [&] {
                calls.push_back( 2 );
        };
        std::vector< int > expected = { 1 };

        cb1.emplace( source.get_token(), _stop_fn{ &on_first } );
        SUBCASE( "the only callback" )
        {
        }
        SUBCASE( "along with another callback" )
        {
                cb2.emplace( source.get_token(), _stop_fn{ &on_second } );
        }
        SUBCASE( "and the remaining callback still runs" )
        {
                cb2.emplace( source.get_token(), _stop_fn{ &on_second } );
                destroy_second = false;
                expected       = { 1, 2 };
        }

        CHECK( source.request_stop() );
        CHECK_EQ( calls, expected );
        CHECK( slot.untouched() );
}

TEST_CASE( "inplace_stop_source - callbacks change the callbacks during the request" )
{
        inplace_stop_source       source;
        std::optional< _stop_cb > cb1, cb2, cb3, late;
        std::vector< int >        calls;

        std::function< void() > on_late = [&] {
                calls.push_back( 4 );
        };
        std::function< void() > on_first = [&] {
                calls.push_back( 1 );
                CHECK( source.stop_requested() );
                CHECK( !source.request_stop() );
                cb2.reset();
                late.emplace( source.get_token(), _stop_fn{ &on_late } );
                cb1.reset();
        };
        std::function< void() > on_second = [&] {
                calls.push_back( 2 );
        };
        std::function< void() > on_third = [&] {
                calls.push_back( 3 );
        };

        cb1.emplace( source.get_token(), _stop_fn{ &on_first } );
        cb2.emplace( source.get_token(), _stop_fn{ &on_second } );
        cb3.emplace( source.get_token(), _stop_fn{ &on_third } );

        CHECK( source.request_stop() );
        CHECK_EQ( calls, std::vector< int >{ 1, 4, 3 } );
        CHECK( !source.request_stop() );
        CHECK_EQ( calls.size(), 3 );
}

TEST_CASE( "inplace_stop_token - multiple tokens from same source" )
{
        inplace_stop_source source;
        inplace_stop_token  token1 = source.get_token();
        inplace_stop_token  token2 = source.get_token();

        CHECK( !token1.stop_requested() );
        CHECK( !token2.stop_requested() );

        source.request_stop();

        CHECK( token1.stop_requested() );
        CHECK( token2.stop_requested() );
}

TEST_CASE( "inplace_stop_token - scope behavior" )
{
        // Test that token reflects source state
        {
                inplace_stop_source source;
                inplace_stop_token  token = source.get_token();
                CHECK( token.stop_possible() );
                CHECK( !token.stop_requested() );
                source.request_stop();
                CHECK( token.stop_requested() );
        }
        // Note: In this implementation, token holds a raw pointer to source
        // So it's important that the token doesn't outlive the source
}

TEST_CASE( "stop_token_concepts - stoppable_token" )
{
        // Verify inplace_stop_token satisfies stoppable_token concept
        static_assert(
            stoppable_token< inplace_stop_token >,
            "inplace_stop_token should satisfy stoppable_token" );

        // Verify basic requirements
        inplace_stop_source source;
        inplace_stop_token  token = source.get_token();

        // Test that token is copyable
        inplace_stop_token token_copy = token;
        CHECK( token_copy.stop_possible() );
        CHECK( !token_copy.stop_requested() );

        // Test that both tokens reflect the same state
        source.request_stop();
        CHECK( token.stop_requested() );
        CHECK( token_copy.stop_requested() );

        // Test equality operators
        inplace_stop_source source2;
        inplace_stop_token  token2      = source.get_token();
        inplace_stop_token  token_other = source2.get_token();

        // Tokens from the same source should be equal
        CHECK( token == token2 );
        CHECK( !( token != token2 ) );

        // Tokens from different sources should not be equal
        CHECK( token != token_other );
        CHECK( !( token == token_other ) );
}

TEST_CASE( "stop_token_concepts - stoppable_source" )
{
        // Verify inplace_stop_source satisfies stoppable_source concept
        static_assert(
            stoppable_source< inplace_stop_source >,
            "inplace_stop_source should satisfy stoppable_source" );

        inplace_stop_source source;

        // Test get_token returns a stoppable_token
        auto token = source.get_token();
        static_assert(
            stoppable_token< decltype( token ) >, "get_token() should return a stoppable_token" );

        // Test stop_possible
        CHECK( source.stop_possible() );

        // Test stop_requested
        CHECK( !source.stop_requested() );

        // Test request_stop
        bool result = source.request_stop();
        CHECK( result );
        CHECK( source.stop_requested() );

        // Test that token reflects source state
        CHECK( token.stop_requested() );
}

/// A stoppable token whose type says whether it can stop.
template < bool Possible >
struct _static_token
{
        [[nodiscard]] static constexpr bool stop_requested() noexcept
        {
                return false;
        }

        [[nodiscard]] static constexpr bool stop_possible() noexcept
        {
                return Possible;
        }

        bool operator==( _static_token const& ) const = default;
};

TEST_CASE( "stop_token_concepts - unstoppable_token" )
{
        static_assert( unstoppable_token< never_stop_token > );
        static_assert( unstoppable_token< _static_token< false > > );
        static_assert( !unstoppable_token< _static_token< true > > );
        // Whether an inplace_stop_token can stop depends on its source, known only at run time.
        static_assert( !unstoppable_token< inplace_stop_token > );

        inplace_stop_token default_token;
        CHECK( !default_token.stop_possible() );
        CHECK( !default_token.stop_requested() );

        inplace_stop_source source;
        auto                token_with_source = source.get_token();
        CHECK( token_with_source.stop_possible() );
}

static ecor::task< void > stop_token_env_f( task_ctx&, int& received_value, auto& es )
{
        int x          = co_await es.schedule();
        received_value = x;
};

TEST_CASE( "stop_token - receiver with stop token environment" )
{
        // Test a receiver that provides a stop token in its environment
        nd_mem                                mem;
        task_ctx                              ctx{ mem };
        inplace_stop_source                   stop_src;
        ll_source< unit, set_value_t( int ) > es;
        int                                   received_value = -1;
        bool                                  stopped        = false;

        // Create a receiver with a stop token in its environment
        struct receiver_with_stop_token
        {
                using receiver_concept = ecor::receiver_t;

                int&                       value;
                bool&                      stopped_flag;
                inplace_stop_source const& stop_source;

                void set_value() noexcept
                {
                        // Task<void> completes
                }

                void set_error( task_error ) noexcept
                {
                        // Handle task errors
                }

                void set_stopped() noexcept
                {
                        stopped_flag = true;
                }

                struct env
                {
                        inplace_stop_source const& src;

                        [[nodiscard]] inplace_stop_token get_stop_token() const noexcept
                        {
                                return src.get_token();
                        }
                };

                [[nodiscard]] env get_env() const noexcept
                {
                        return env{ stop_source };
                }
        };


        // Connect with our receiver that has a stop token
        auto op = stop_token_env_f( ctx, received_value, es )
                      .connect( receiver_with_stop_token{ received_value, stopped, stop_src } );
        op.start();
        ctx.core.run_once();

        // Test that operation receives values normally
        broadcast( es, []( auto& e ) {
                e.set_value( 42 );
        } );
        ctx.core.run_once();
        CHECK( received_value == 42 );

        // Note: The current implementation doesn't automatically check stop tokens
        // This test documents the expected interface for receivers with stop tokens
        // Full integration would require senders to check stop_requested() at appropriate times
}

static task< void >
cancellable_operation_f( task_ctx&, int& value_count, inplace_stop_source& stop_src, auto& values )
{
        for ( int i = 0; i < 10; ++i ) {
                // In a real implementation, senders would check the stop token
                // from the receiver's environment. For now, we check manually:
                if ( stop_src.stop_requested() ) {
                        // Should call set_stopped on the receiver
                        // For now, we just break
                        break;
                }
                int x = co_await values.schedule();
                value_count += x;
        }
};

TEST_CASE( "stop_token - manual cancellation check" )
{
        // Demonstrate how a sender could manually check for stop requests
        nd_mem              mem;
        task_ctx            ctx{ mem };
        inplace_stop_source stop_src;
        bool                was_stopped = false;
        int                 value_count = 0;

        struct cancellable_receiver
        {
                using receiver_concept = ecor::receiver_t;

                int&                       count;
                bool&                      stopped;
                inplace_stop_source const& source;

                void set_value() noexcept
                {
                        // Task<void> completes
                }

                void set_error( task_error ) noexcept
                {
                }

                void set_stopped() noexcept
                {
                        stopped = true;
                }

                struct env
                {
                        inplace_stop_token token;

                        [[nodiscard]] inplace_stop_token get_stop_token() const noexcept
                        {
                                return token;
                        }
                };

                [[nodiscard]] env get_env() const noexcept
                {
                        return env{ source.get_token() };
                }
        };

        ll_source< unit, set_value_t( int ) > values;


        auto op = cancellable_operation_f( ctx, value_count, stop_src, values )
                      .connect( cancellable_receiver{ value_count, was_stopped, stop_src } );
        op.start();
        ctx.core.run_once();

        // Send a few values
        broadcast( values, []( auto& e ) {
                e.set_value( 1 );
        } );
        ctx.core.run_once();
        CHECK( value_count == 1 );

        broadcast( values, []( auto& e ) {
                e.set_value( 2 );
        } );
        ctx.core.run_once();
        CHECK( value_count == 3 );

        // Request stop
        stop_src.request_stop();

        // Send more values - but the loop should have exited
        broadcast( values, []( auto& e ) {
                e.set_value( 10 );
        } );
        ctx.core.run_once();

        // The operation should have stopped checking before processing the 10
        // Note: This would require proper integration to work correctly
        // For now, this documents the expected behavior
}

TEST_CASE( "inplace_stop_callback - basic functionality" )
{
        inplace_stop_source source;
        int                 callback_count = 0;

        {
                inplace_stop_callback cb{ source.get_token(), [&]() {
                                                 ++callback_count;
                                         } };

                CHECK( callback_count == 0 );
                CHECK( !source.stop_requested() );

                source.request_stop();

                CHECK( callback_count == 1 );
                CHECK( source.stop_requested() );
        }

        // Callback should not be called again after destruction
        CHECK( callback_count == 1 );
}

TEST_CASE( "inplace_stop_callback - multiple callbacks" )
{
        inplace_stop_source source;
        int                 callback1_count = 0;
        int                 callback2_count = 0;
        int                 callback3_count = 0;

        inplace_stop_callback cb1{ source.get_token(), [&]() {
                                          ++callback1_count;
                                  } };
        inplace_stop_callback cb2{ source.get_token(), [&]() {
                                          ++callback2_count;
                                  } };
        inplace_stop_callback cb3{ source.get_token(), [&]() {
                                          ++callback3_count;
                                  } };

        CHECK( callback1_count == 0 );
        CHECK( callback2_count == 0 );
        CHECK( callback3_count == 0 );

        source.request_stop();

        // All callbacks should be called
        CHECK( callback1_count == 1 );
        CHECK( callback2_count == 1 );
        CHECK( callback3_count == 1 );
}

TEST_CASE( "inplace_stop_callback - callback during stop" )
{
        inplace_stop_source source;
        source.request_stop();

        int callback_count = 0;

        // Callback should be executed immediately in constructor
        inplace_stop_callback cb{ source.get_token(), [&]() {
                                         ++callback_count;
                                 } };

        CHECK( callback_count == 1 );
        CHECK( source.stop_requested() );
}

TEST_CASE( "inplace_stop_callback - callback destroyed before stop" )
{
        inplace_stop_source source;
        int                 callback_count = 0;

        {
                inplace_stop_callback cb{ source.get_token(), [&]() {
                                                 ++callback_count;
                                         } };
                CHECK( callback_count == 0 );
        }

        // Callback destroyed, should not be called
        source.request_stop();
        CHECK( callback_count == 0 );
}

TEST_CASE( "inplace_stop_callback - empty token" )
{
        inplace_stop_token empty_token;
        int                callback_count = 0;

        inplace_stop_callback cb{ empty_token, [&]() {
                                         ++callback_count;
                                 } };

        CHECK( callback_count == 0 );
        CHECK( !empty_token.stop_requested() );
        CHECK( !empty_token.stop_possible() );
}

TEST_CASE( "inplace_stop_callback - callback order" )
{
        inplace_stop_source source;
        std::vector< int >  execution_order;

        inplace_stop_callback cb1{ source.get_token(), [&]() {
                                          execution_order.push_back( 1 );
                                  } };
        inplace_stop_callback cb2{ source.get_token(), [&]() {
                                          execution_order.push_back( 2 );
                                  } };
        inplace_stop_callback cb3{ source.get_token(), [&]() {
                                          execution_order.push_back( 3 );
                                  } };

        source.request_stop();

        // All callbacks should be executed
        CHECK( execution_order.size() == 3 );
        // Note: Order is not guaranteed by spec, but we document actual behavior
}

TEST_CASE( "inplace_stop_callback - callback with state" )
{
        inplace_stop_source source;
        std::string         result;

        struct callback
        {
                std::string& str;
                callback( std::string& s )
                  : str( s )
                {
                }
                void operator()()
                {
                        str = "called";
                }
        };

        inplace_stop_callback cb{ source.get_token(), callback{ result } };

        CHECK( result.empty() );
        source.request_stop();
        CHECK( result == "called" );
}

TEST_CASE( "inplace_stop_callback - multiple stops" )
{
        inplace_stop_source source;
        int                 callback_count = 0;

        inplace_stop_callback cb{ source.get_token(), [&]() {
                                         ++callback_count;
                                 } };

        source.request_stop();
        CHECK( callback_count == 1 );

        // Second stop should not call callback again
        source.request_stop();
        CHECK( callback_count == 1 );
}

TEST_CASE( "inplace_stop_callback - token from different source" )
{
        inplace_stop_source source1;
        inplace_stop_source source2;
        int                 callback1_count = 0;
        int                 callback2_count = 0;

        inplace_stop_callback cb1{ source1.get_token(), [&]() {
                                          ++callback1_count;
                                  } };
        inplace_stop_callback cb2{ source2.get_token(), [&]() {
                                          ++callback2_count;
                                  } };

        source1.request_stop();
        CHECK( callback1_count == 1 );
        CHECK( callback2_count == 0 );

        source2.request_stop();
        CHECK( callback1_count == 1 );
        CHECK( callback2_count == 1 );
}

TEST_CASE( "inplace_stop_callback - callback destroys itself during execution" )
{
        inplace_stop_source source;
        int                 callback_count = 0;

        // This is a more complex test - callback may try to destroy itself
        // The implementation should handle this gracefully
        std::unique_ptr< inplace_stop_callback< std::function< void() > > > cb_ptr;

        auto callback_fn = [&]() {
                ++callback_count;
                // Note: Actually destroying during callback would be undefined behavior
                // This test just verifies the basic mechanism works
        };

        cb_ptr = std::make_unique< inplace_stop_callback< std::function< void() > > >(
            source.get_token(), callback_fn );

        source.request_stop();
        CHECK( callback_count == 1 );
}

TEST_CASE( "inplace_stop_callback - nothrow construction" )
{
        inplace_stop_source source;

        // Test that callback can be constructed with noexcept lambda
        // Note: The overall construction is noexcept only if both construction AND invocation
        // are noexcept, since the callback may be invoked immediately if already stopped
        int count = 0;
        {
                inplace_stop_callback cb{ source.get_token(), [&]() noexcept {
                                                 ++count;
                                         } };
                CHECK( count == 0 );
        }
        CHECK( count == 0 );
}

TEST_CASE( "inplace_stop_callback - callback_type alias" )
{
        using token_type = inplace_stop_token;
        using callback_t = token_type::callback_type< std::function< void() > >;

        static_assert(
            std::is_same_v< callback_t, inplace_stop_callback< std::function< void() > > >,
            "callback_type should match inplace_stop_callback" );
}


static task< void > fifo_waiter_f(
    task_ctx&,
    ll_source< unit, set_value_t( int ) >& source,
    std::vector< int >&                    results )
{
        int v = co_await source.schedule();
        results.push_back( v );
}

TEST_CASE( "ll_source - empty and front" )
{
        ll_source< unit, set_value_t( int ) > source;

        CHECK( source.empty() );

        auto op1 = source.schedule().connect( _dummy_receiver{} );
        op1.start();

        CHECK( !source.empty() );

        // front() returns a reference to the front entry without removing it
        auto& front_ref = source.front();
        CHECK( !source.empty() );

        // query_next_unchecked() pops the front — must be the same object
        auto* popped = source.query_next_unchecked();
        CHECK( popped == &front_ref );

        CHECK( source.empty() );

        // FIFO ordering: first connected is first dequeued
        auto op2 = source.schedule().connect( _dummy_receiver{} );
        op2.start();
        auto op3 = source.schedule().connect( _dummy_receiver{} );
        op3.start();

        auto* first  = source.query_next_unchecked();
        auto* second = source.query_next_unchecked();
        CHECK( first != nullptr );
        CHECK( second != nullptr );
        CHECK( first != second );

        CHECK( source.empty() );
}

TEST_CASE( "ll_source - take_all moves the pending entries out in FIFO order" )
{
        static_assert( std::derived_from< ll_entry< int, set_value_t() >, _ll_link > );
        static_assert( std::derived_from< ll_entry< unit, set_value_t( int ) >, _ll_link > );

        ll_source< int, set_value_t() > source;
        auto                            op1 = source.schedule( 1 ).connect( _dummy_receiver{} );
        op1.start();
        auto op2 = source.schedule( 2 ).connect( _dummy_receiver{} );
        op2.start();
        auto op3 = source.schedule( 3 ).connect( _dummy_receiver{} );
        op3.start();

        auto snapshot = source.take_all();
        CHECK( source.empty() );

        // An entry scheduled after the call stays in the source.
        auto op4 = source.schedule( 4 ).connect( _dummy_receiver{} );
        op4.start();

        CHECK( snapshot.take_front().data == 1 );
        CHECK( snapshot.take_front().data == 2 );
        CHECK( snapshot.take_front().data == 3 );
        CHECK( snapshot.empty() );
        CHECK( source.front().data == 4 );
}

namespace
{
        struct _ref_payload
        {
                int v = 0;
        };

        struct _move_only_payload
        {
                std::unique_ptr< int > p;
        };

        template < typename Source, typename... Args >
        concept _schedulable_with =
            requires( Source& s, Args&&... args ) { s.schedule( (Args&&) args... ); };
}  // namespace

TEST_CASE(
    "ll_source - schedule takes a reference, scalar or empty payload by value, any other by reference" )
{
        static_assert( ll_source< int, set_value_t() >::_payload_by_value );
        static_assert( ll_source< unit, set_value_t() >::_payload_by_value );
        static_assert( ll_source< _ref_payload&, set_value_t() >::_payload_by_value );
        static_assert( !ll_source< _ref_payload, set_value_t() >::_payload_by_value );

        ll_source< _ref_payload, set_value_t() > source;
        _ref_payload                             lvalue{ 7 };
        auto op1 = source.schedule( lvalue ).connect( _dummy_receiver{} );
        op1.start();
        auto op2 = source.schedule( _ref_payload{ 8 } ).connect( _dummy_receiver{} );
        op2.start();
        auto op3 = source.schedule().connect( _dummy_receiver{} );
        op3.start();

        CHECK( lvalue.v == 7 );
        auto* first = source.query_next_unchecked();
        REQUIRE( first != nullptr );
        CHECK( &first->data != &lvalue );
        CHECK( first->data.v == 7 );
        CHECK( source.query_next_unchecked()->data.v == 8 );
        CHECK( source.query_next_unchecked()->data.v == 0 );
        CHECK( source.empty() );
}

TEST_CASE( "ll_source - a move-only payload passed as an rvalue is moved, never copied" )
{
        using source_t = ll_source< _move_only_payload, set_value_t() >;
        static_assert( !_schedulable_with< source_t, _move_only_payload const& > );

        source_t source;
        auto     op = source.schedule( _move_only_payload{ std::make_unique< int >( 5 ) } )
                          .connect( _dummy_receiver{} );
        op.start();

        auto* e = source.query_next_unchecked();
        REQUIRE( e != nullptr );
        REQUIRE( e->data.p != nullptr );
        CHECK( *e->data.p == 5 );
}

TEST_CASE( "ll_source - a reference payload refers to the caller's object" )
{
        using source_t = ll_source< _ref_payload&, set_value_t() >;
        static_assert( _schedulable_with< source_t, _ref_payload& > );
        static_assert( !_schedulable_with< source_t, _ref_payload > );

        source_t     source;
        _ref_payload a{ 1 }, b{ 2 };
        auto         op1 = source.schedule( a ).connect( _dummy_receiver{} );
        op1.start();
        auto op2 = source.schedule( b ).connect( _dummy_receiver{} );
        op2.start();

        auto* first = source.query_next_unchecked();
        REQUIRE( first != nullptr );
        CHECK( &first->data == &a );
        first->data.v = 7;
        CHECK( a.v == 7 );
        auto* second = source.query_next_unchecked();
        REQUIRE( second != nullptr );
        CHECK( &second->data == &b );
        CHECK( source.empty() );
}

TEST_CASE( "ll_source - fifo basic ordering" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t( int ) > source;
        std::vector< int >                    results;

        auto h1 = fifo_waiter_f( ctx, source, results ).connect( _dummy_receiver{} );
        h1.start();

        auto h2 = fifo_waiter_f( ctx, source, results ).connect( _dummy_receiver{} );
        h2.start();

        for ( int i = 0; i < 10; ++i )
                ctx.core.run_once();

        CHECK( results.empty() );

        if ( auto* e = source.query_next() )
                e->set_value( 10 );
        ctx.core.run_once();
        CHECK( results.size() == 1 );
        CHECK( results[0] == 10 );

        if ( auto* e = source.query_next() )
                e->set_value( 20 );
        ctx.core.run_once();
        CHECK( results.size() == 2 );
        CHECK( results[1] == 20 );

        // No more waiters, third value lost
        if ( auto* e = source.query_next() )
                e->set_value( 30 );
        ctx.core.run_once();
        CHECK( results.size() == 2 );
}

TEST_CASE( "ll_source - fifo set_error" )
{
        struct helper
        {
                static task< void > waiter(
                    task_ctx&,
                    ll_source< unit, set_value_t(), set_error_t( int ) >& source,
                    bool&                                                 error_caught )
                {
                        std::optional< std::variant< int > > e =
                            co_await ( source.schedule() | sink_err );
                        if ( e.has_value() && std::get< int >( *e ) == 42 )
                                error_caught = true;
                }
        };

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t(), set_error_t( int ) > source;
        bool                                                 error_caught = false;

        auto h = helper::waiter( ctx, source, error_caught ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_once();

        if ( auto* e = source.query_next() )
                e->set_error( 42 );
        ctx.core.run_once();

        CHECK( error_caught );
}

TEST_CASE( "ll_source - fifo set_stopped" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t( int ), set_stopped_t() > source;
        bool                                                   stopped = false;

        // Receiver that detects stopped signal
        struct stopped_receiver : _dummy_receiver
        {
                bool* _stopped;
                void  set_stopped() noexcept
                {
                        *_stopped = true;
                }
        };

        auto op = source.schedule().connect( stopped_receiver{ ._stopped = &stopped } );
        op.start();

        if ( auto* e = source.query_next() )
                e->set_stopped();
        ctx.core.run_once();

        CHECK( stopped );
}

TEST_CASE( "ll_source - fifo cancellation" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t( int ) > source;
        std::vector< int >                    results;

        auto h1 = fifo_waiter_f( ctx, source, results ).connect( _dummy_receiver{} );
        h1.start();

        {
                auto h2 = fifo_waiter_f( ctx, source, results ).connect( _dummy_receiver{} );
                h2.start();
                // h2 is destroyed here, should unlink
        }

        auto h3 = fifo_waiter_f( ctx, source, results ).connect( _dummy_receiver{} );
        h3.start();

        ctx.core.run_n( 5 );

        if ( auto* e = source.query_next() )
                e->set_value( 10 );  // Should go to h1
        ctx.core.run_once();
        CHECK( results.size() == 1 );
        CHECK( results[0] == 10 );

        if ( auto* e = source.query_next() )
                e->set_value( 20 );  // Should go to h3 (h2 was cancelled/destroyed)
        ctx.core.run_once();
        CHECK( results.size() == 2 );
        CHECK( results[1] == 20 );
}
namespace
{
        struct query_counting_receiver
        {
                using receiver_concept = receiver_t;
                int*                 value_count;
                int*                 stopped_count;
                inplace_stop_source* stop_src;

                void set_value( int ) noexcept
                {
                        ++*value_count;
                }

                void set_error( auto&& ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                        ++*stopped_count;
                }

                auto get_env() const noexcept
                {
                        if ( stop_src )
                                return stop_token_env{ stop_src->get_token() };
                        return stop_token_env{ inplace_stop_token{} };
                }
        };
}  // namespace

TEST_CASE( "ll_source - query_next drains consecutive stopped front entries" )
{
        // Three entries A, B, C in FIFO order. A and B are stopped before query_next is called.
        // query_next should drain A (set_stopped) and B (set_stopped), then return C live.
        using source_t = ll_source< unit, set_value_t( int ), set_stopped_t(), get_stopped_t() >;

        source_t            source;
        inplace_stop_source stop_a, stop_b;
        int                 stopped_a = 0, stopped_b = 0, value_c = 0;


        auto oa = source.schedule().connect(
            query_counting_receiver{
                .value_count = nullptr, .stopped_count = &stopped_a, .stop_src = &stop_a } );
        auto ob = source.schedule().connect(
            query_counting_receiver{
                .value_count = nullptr, .stopped_count = &stopped_b, .stop_src = &stop_b } );
        auto oc = source.schedule().connect(
            query_counting_receiver{
                .value_count = &value_c, .stopped_count = nullptr, .stop_src = nullptr } );

        oa.start();
        ob.start();
        oc.start();

        stop_a.request_stop();
        stop_b.request_stop();

        // Single query_next call: drains A, drains B, then returns C live.
        auto* entry = source.query_next();
        CHECK( stopped_a == 1 );
        CHECK( stopped_b == 1 );
        CHECK( entry != nullptr );

        entry->set_value( 99 );
        CHECK( value_c == 1 );

        // Source is now empty.
        CHECK( source.empty() );
}

TEST_CASE( "seq_source - query_next drains consecutive stopped top entries" )
{
        // Three entries with keys 1, 2, 3 in the heap. Keys 1 and 2 are stopped.
        // query_next must drain entry(1) and entry(2), then return entry(3) live.
        using source_t =
            seq_source< uint32_t, unit, set_value_t( uint32_t ), set_stopped_t(), get_stopped_t() >;

        source_t            source;
        inplace_stop_source stop_1, stop_2;
        int                 stopped_1 = 0, stopped_2 = 0, value_3 = 0;

        auto o1 = source.schedule( 1 ).connect(
            query_counting_receiver{
                .value_count = nullptr, .stopped_count = &stopped_1, .stop_src = &stop_1 } );
        auto o2 = source.schedule( 2 ).connect(
            query_counting_receiver{
                .value_count = nullptr, .stopped_count = &stopped_2, .stop_src = &stop_2 } );
        auto o3 = source.schedule( 3 ).connect(
            query_counting_receiver{
                .value_count = &value_3, .stopped_count = nullptr, .stop_src = nullptr } );

        o1.start();
        o2.start();
        o3.start();

        stop_1.request_stop();
        stop_2.request_stop();

        // Single query_next: drains key-1 and key-2, returns key-3 live.
        auto* entry = source.query_next();
        CHECK( stopped_1 == 1 );
        CHECK( stopped_2 == 1 );
        CHECK( entry != nullptr );
        CHECK( entry->key == 3 );

        entry->set_value( entry->key );
        CHECK( value_3 == 1 );

        CHECK( source.empty() );
}

TEST_CASE( "seq_source - query_next returns nullptr when all entries are stopped" )
{
        using source_t =
            seq_source< uint32_t, unit, set_value_t( uint32_t ), set_stopped_t(), get_stopped_t() >;

        source_t            source;
        inplace_stop_source stop_1, stop_2;
        int                 stopped_1 = 0, stopped_2 = 0;


        auto o1 = source.schedule( 1 ).connect(
            query_counting_receiver{ .stopped_count = &stopped_1, .stop_src = &stop_1 } );
        auto o2 = source.schedule( 2 ).connect(
            query_counting_receiver{ .stopped_count = &stopped_2, .stop_src = &stop_2 } );

        o1.start();
        o2.start();

        stop_1.request_stop();
        stop_2.request_stop();

        auto* entry = source.query_next();
        CHECK( entry == nullptr );
        CHECK( stopped_1 == 1 );
        CHECK( stopped_2 == 1 );
        CHECK( source.empty() );
}

namespace
{
        /// Logs its completions; `on_stopped`, when set, runs after `set_stopped()` is logged.
        struct drain_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;
                int                         id;
                inplace_stop_source*        stop;
                std::function< void() >*    on_stopped = nullptr;

                void set_value( auto v ) noexcept
                {
                        log->push_back( "value:" + std::to_string( v ) );
                }

                void set_error( auto&& ) noexcept
                {
                }

                void set_stopped() noexcept
                {
                        log->push_back( "stopped:" + std::to_string( id ) );
                        if ( on_stopped && *on_stopped )
                                ( *on_stopped )();
                }

                [[nodiscard]] auto get_env() const noexcept
                {
                        return stop_token_env{ stop->get_token() };
                }
        };

        using drain_seq_t =
            seq_source< uint32_t, unit, set_value_t( uint32_t ), set_stopped_t(), get_stopped_t() >;
        using drain_ll_t = ll_source< unit, set_value_t( int ), set_stopped_t(), get_stopped_t() >;

        template < typename Src >
        concept _has_drain_stopped = requires( Src& s ) { s.drain_stopped(); };

        void dequeue_all( drain_seq_t& src )
        {
                while ( auto* e = src.query_next() )
                        e->set_value( e->key );
        }

        void dequeue_all( drain_ll_t& src, int value )
        {
                while ( auto* e = src.query_next() )
                        e->set_value( value++ );
        }
}  // namespace

TEST_CASE( "ll_source and seq_source - drain_stopped exists only with get_stopped_t()" )
{
        static_assert( _has_drain_stopped< drain_seq_t > );
        static_assert(
            !_has_drain_stopped< seq_source< uint32_t, unit, set_value_t( uint32_t ) > > );
        static_assert( _has_drain_stopped< drain_ll_t > );
        static_assert( !_has_drain_stopped< ll_source< unit, set_value_t( int ) > > );
}

TEST_CASE( "seq_source - drain_stopped completes a stopped entry under a live top" )
{
        drain_seq_t                src;
        std::vector< std::string > log;
        inplace_stop_source        stop[3];
        auto o1 = src.schedule( 1 ).connect( drain_recv{ &log, 1, &stop[0] } );
        auto o5 = src.schedule( 5 ).connect( drain_recv{ &log, 5, &stop[1] } );
        auto o3 = src.schedule( 3 ).connect( drain_recv{ &log, 3, &stop[2] } );
        o1.start();
        o5.start();
        o3.start();
        stop[1].request_stop();

        CHECK( src.drain_stopped() == 1 );
        CHECK( log == std::vector< std::string >{ "stopped:5" } );
        CHECK( src.front().key == 1 );

        dequeue_all( src );
        CHECK( log == std::vector< std::string >{ "stopped:5", "value:1", "value:3" } );
}

TEST_CASE( "seq_source - drain_stopped completes stopped entries at any depth" )
{
        drain_seq_t                                                                            src;
        std::vector< std::string >                                                             log;
        std::array< inplace_stop_source, 20 >                                                  stop;
        std::vector< std::unique_ptr< connect_type< drain_seq_t::sender_type, drain_recv > > > ops;
        for ( uint32_t i = 0; i < 20; ++i ) {
                uint32_t const key = ( i * 7 ) % 20 + 1;
                ops.emplace_back( new auto( src.schedule( key ).connect(
                    drain_recv{ &log, static_cast< int >( key ), &stop[key - 1] } ) ) );
                ops.back()->start();
        }
        std::vector< std::string > want_stopped, want_values;
        for ( uint32_t key = 1; key <= 20; ++key ) {
                if ( key % 3 == 0 || key == 1 ) {
                        stop[key - 1].request_stop();
                        want_stopped.push_back( "stopped:" + std::to_string( key ) );
                } else {
                        want_values.push_back( "value:" + std::to_string( key ) );
                }
        }

        CHECK( src.drain_stopped() == want_stopped.size() );
        std::ranges::sort( log );
        std::ranges::sort( want_stopped );
        CHECK( log == want_stopped );

        log.clear();
        dequeue_all( src );
        CHECK( log == want_values );
}

TEST_CASE( "seq_source - an entry a drained completion starts stays pending" )
{
        drain_seq_t                                                             src;
        std::vector< std::string >                                              log;
        inplace_stop_source                                                     stop[3];
        std::function< void() >                                                 restart;
        std::unique_ptr< connect_type< drain_seq_t::sender_type, drain_recv > > extra;
        restart = [&] {
                extra.reset(
                    new auto( src.schedule( 2 ).connect( drain_recv{ &log, 2, &stop[2] } ) ) );
                extra->start();
        };
        auto o1 = src.schedule( 1 ).connect( drain_recv{ &log, 1, &stop[0] } );
        auto o4 = src.schedule( 4 ).connect( drain_recv{ &log, 4, &stop[1], &restart } );
        o1.start();
        o4.start();
        stop[1].request_stop();

        CHECK( src.drain_stopped() == 1 );
        CHECK( log == std::vector< std::string >{ "stopped:4" } );
        CHECK( src.drain_stopped() == 0 );

        dequeue_all( src );
        CHECK( log == std::vector< std::string >{ "stopped:4", "value:1", "value:2" } );
}

TEST_CASE( "seq_source - a stop a drained completion requests waits for the next call" )
{
        drain_seq_t                src;
        std::vector< std::string > log;
        inplace_stop_source        stop[3];
        std::function< void() >    stop_next = [&] {
                stop[2].request_stop();
        };
        auto o1 = src.schedule( 1 ).connect( drain_recv{ &log, 1, &stop[0] } );
        auto o6 = src.schedule( 6 ).connect( drain_recv{ &log, 6, &stop[1], &stop_next } );
        auto o9 = src.schedule( 9 ).connect( drain_recv{ &log, 9, &stop[2] } );
        o1.start();
        o6.start();
        o9.start();
        stop[1].request_stop();

        CHECK( src.drain_stopped() == 1 );
        CHECK( log == std::vector< std::string >{ "stopped:6" } );
        CHECK( src.drain_stopped() == 1 );
        CHECK( log == std::vector< std::string >{ "stopped:6", "stopped:9" } );
        CHECK( src.drain_stopped() == 0 );

        dequeue_all( src );
        CHECK( log.back() == "value:1" );
        CHECK( src.empty() );
}

TEST_CASE( "seq_source - drain_stopped on an empty heap, and on one without stopped entries" )
{
        drain_seq_t                src;
        std::vector< std::string > log;
        inplace_stop_source        stop[3];
        CHECK( src.drain_stopped() == 0 );

        auto o3 = src.schedule( 3 ).connect( drain_recv{ &log, 3, &stop[0] } );
        auto o1 = src.schedule( 1 ).connect( drain_recv{ &log, 1, &stop[1] } );
        auto o2 = src.schedule( 2 ).connect( drain_recv{ &log, 2, &stop[2] } );
        o3.start();
        o1.start();
        o2.start();
        CHECK( src.drain_stopped() == 0 );
        CHECK( log.empty() );

        dequeue_all( src );
        CHECK( log == std::vector< std::string >{ "value:1", "value:2", "value:3" } );
}

TEST_CASE( "seq_source - a drained completion may destroy its own entry or one not yet completed" )
{
        drain_seq_t                src;
        std::vector< std::string > log;
        inplace_stop_source        stop[3];
        op_slot                    self, a, b;
        // `a` and `b` each destroy the other if it is still alive, so whichever completes first
        // destroys one the call has unlinked but not completed yet.
        std::function< void() > destroy_b = [&] {
                if ( b.destroy_op )
                        b.destroy();
        };
        std::function< void() > destroy_a = [&] {
                if ( a.destroy_op )
                        a.destroy();
        };
        self.emplace_from( [&] {
                    return src.schedule( 4 ).connect(
                        self_destroying_recv{ &log, &self, stop[0].get_token() } );
            } )
            .start();
        a.emplace_from( [&] {
                 return src.schedule( 1 ).connect( drain_recv{ &log, 1, &stop[1], &destroy_b } );
         } ).start();
        b.emplace_from( [&] {
                 return src.schedule( 2 ).connect( drain_recv{ &log, 2, &stop[2], &destroy_a } );
         } ).start();
        for ( auto& s : stop )
                s.request_stop();

        CHECK( src.drain_stopped() == 2 );
        CHECK( log.size() == 2 );
        CHECK( std::ranges::count( log, "stopped" ) == 1 );
        CHECK( self.untouched() );
        CHECK( a.untouched() != b.untouched() );
        CHECK( src.empty() );
        if ( a.destroy_op )
                a.destroy();
        if ( b.destroy_op )
                b.destroy();
}

TEST_CASE( "ll_source - a drained completion may destroy its own entry or one not yet completed" )
{
        drain_ll_t                 src;
        std::vector< std::string > log;
        inplace_stop_source        stop[3];
        op_slot                    self, other;
        std::function< void() >    destroy_other = [&] {
                other.destroy();
        };
        auto oa = src.schedule().connect( drain_recv{ &log, 0, &stop[0], &destroy_other } );
        oa.start();
        other
            .emplace_from( [&] {
                    return src.schedule().connect(
                        self_destroying_recv{ &log, &other, stop[1].get_token() } );
            } )
            .start();
        self.emplace_from( [&] {
                    return src.schedule().connect(
                        self_destroying_recv{ &log, &self, stop[2].get_token() } );
            } )
            .start();
        for ( auto& s : stop )
                s.request_stop();

        // FIFO order: 0 completes and destroys the next, which is skipped; the last destroys
        // itself.
        CHECK( src.drain_stopped() == 2 );
        CHECK( log == std::vector< std::string >{ "stopped:0", "stopped" } );
        CHECK( self.untouched() );
        CHECK( other.untouched() );
        CHECK( src.empty() );
}

TEST_CASE( "ll_source - drain_stopped completes stopped entries anywhere, live ones keep order" )
{
        drain_ll_t                 src;
        std::vector< std::string > log;
        inplace_stop_source        stop[5];
        auto                       oa = src.schedule().connect( drain_recv{ &log, 0, &stop[0] } );
        auto                       ob = src.schedule().connect( drain_recv{ &log, 1, &stop[1] } );
        auto                       oc = src.schedule().connect( drain_recv{ &log, 2, &stop[2] } );
        auto                       od = src.schedule().connect( drain_recv{ &log, 3, &stop[3] } );
        auto                       oe = src.schedule().connect( drain_recv{ &log, 4, &stop[4] } );
        oa.start();
        ob.start();
        oc.start();
        od.start();
        oe.start();
        stop[0].request_stop();
        stop[2].request_stop();
        stop[4].request_stop();

        CHECK( src.drain_stopped() == 3 );
        CHECK( log == std::vector< std::string >{ "stopped:0", "stopped:2", "stopped:4" } );
        CHECK(
            &src.front() ==
            &static_cast< ll_entry< unit, set_value_t( int ), set_stopped_t(), get_stopped_t() >& >(
                ob ) );

        log.clear();
        dequeue_all( src, 10 );
        CHECK( log == std::vector< std::string >{ "value:10", "value:11" } );
        CHECK( src.empty() );
}

TEST_CASE( "ll_source - drain_stopped leaves entries its completions start or stop for later" )
{
        drain_ll_t                                                             src;
        std::vector< std::string >                                             log;
        inplace_stop_source                                                    stop[4];
        std::unique_ptr< connect_type< drain_ll_t::sender_type, drain_recv > > extra;
        std::function< void() >                                                on_b = [&] {
                stop[2].request_stop();
                extra.reset(
                    new auto( src.schedule().connect( drain_recv{ &log, 3, &stop[3] } ) ) );
                extra->start();
        };
        auto oa = src.schedule().connect( drain_recv{ &log, 0, &stop[0] } );
        auto ob = src.schedule().connect( drain_recv{ &log, 1, &stop[1], &on_b } );
        auto oc = src.schedule().connect( drain_recv{ &log, 2, &stop[2] } );
        oa.start();
        ob.start();
        oc.start();
        stop[1].request_stop();

        CHECK( src.drain_stopped() == 1 );
        CHECK( log == std::vector< std::string >{ "stopped:1" } );
        CHECK( src.drain_stopped() == 1 );
        CHECK( log == std::vector< std::string >{ "stopped:1", "stopped:2" } );
        CHECK( src.drain_stopped() == 0 );

        log.clear();
        dequeue_all( src, 10 );
        CHECK( log == std::vector< std::string >{ "value:10", "value:11" } );
}

TEST_CASE( "ll_source - drain_stopped on an empty list, and on one without stopped entries" )
{
        drain_ll_t                 src;
        std::vector< std::string > log;
        inplace_stop_source        stop[2];
        CHECK( src.drain_stopped() == 0 );

        auto oa = src.schedule().connect( drain_recv{ &log, 0, &stop[0] } );
        auto ob = src.schedule().connect( drain_recv{ &log, 1, &stop[1] } );
        oa.start();
        ob.start();
        CHECK( src.drain_stopped() == 0 );
        CHECK( log.empty() );

        dequeue_all( src, 10 );
        CHECK( log == std::vector< std::string >{ "value:10", "value:11" } );
}

namespace
{
        struct int_log_receiver
        {
                using receiver_concept = receiver_t;
                std::vector< int >* log;

                void set_value( int v ) noexcept
                {
                        log->push_back( v );
                }
                void set_stopped() noexcept
                {
                }
                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };
}  // namespace

TEST_CASE( "seq_source - sources with one key type keep their entries apart" )
{
        // Both order by `uint32_t`, so their entries share one heap node type.
        seq_source< uint32_t, unit, set_value_t( int ) > a;
        seq_source< uint32_t, int, set_value_t( int ) >  b;
        std::vector< int >                               log_a, log_b;

        auto a3 = a.schedule( 3 ).connect( int_log_receiver{ &log_a } );
        auto b2 = b.schedule( 2, 20 ).connect( int_log_receiver{ &log_b } );
        auto a1 = a.schedule( 1 ).connect( int_log_receiver{ &log_a } );
        auto b4 = b.schedule( 4, 40 ).connect( int_log_receiver{ &log_b } );
        a3.start();
        b2.start();
        a1.start();
        b4.start();

        while ( auto* e = a.query_next() )
                e->set_value( int( e->key ) );
        while ( auto* e = b.query_next() )
                e->set_value( e->data );

        CHECK( log_a == std::vector< int >{ 1, 3 } );
        CHECK( log_b == std::vector< int >{ 20, 40 } );
}

TEST_CASE( "seq_source - schedule copies a payload passed as an lvalue" )
{
        seq_source< uint32_t, int, set_value_t( int ) > src;
        std::vector< int >                              log;
        int                                             payload = 20;

        auto op = src.schedule( 2, payload ).connect( int_log_receiver{ &log } );
        payload = 30;
        op.start();
        auto* e = src.query_next();
        REQUIRE( e != nullptr );
        e->set_value( e->data );
        CHECK( log == std::vector< int >{ 20 } );
}

TEST_CASE( "seq_source - a reference key refers to the caller's object" )
{
        using source_t = seq_source< int&, unit, set_value_t() >;
        static_assert( _schedulable_with< source_t, int& > );
        static_assert( !_schedulable_with< source_t, int > );

        source_t source;
        int      later = 2, sooner = 1;
        auto     op_later = source.schedule( later ).connect( _dummy_receiver{} );
        op_later.start();
        auto op_sooner = source.schedule( sooner ).connect( _dummy_receiver{} );
        op_sooner.start();

        auto* first = source.query_next_unchecked();
        REQUIRE( first != nullptr );
        CHECK( &first->key == &sooner );
        auto* second = source.query_next_unchecked();
        REQUIRE( second != nullptr );
        CHECK( &second->key == &later );
        CHECK( source.empty() );
}

TEST_CASE( "seq_source - a reference payload refers to the caller's object" )
{
        using source_t = seq_source< uint32_t, _ref_payload&, set_value_t() >;
        static_assert( _schedulable_with< source_t, uint32_t, _ref_payload& > );
        static_assert( !_schedulable_with< source_t, uint32_t, _ref_payload > );

        source_t     source;
        _ref_payload a{ 1 }, b{ 2 };
        auto         op_b = source.schedule( 2, b ).connect( _dummy_receiver{} );
        op_b.start();
        auto op_a = source.schedule( 1, a ).connect( _dummy_receiver{} );
        op_a.start();

        auto* first = source.query_next_unchecked();
        REQUIRE( first != nullptr );
        CHECK( &first->data == &a );
        first->data.v = 7;
        CHECK( a.v == 7 );
        auto* second = source.query_next_unchecked();
        REQUIRE( second != nullptr );
        CHECK( &second->data == &b );
        CHECK( source.empty() );
}

struct _completion_counter
{
        using receiver_concept = ecor::receiver_t;

        int* values;
        int* stopped;
        int* errors = nullptr;

        void set_value() noexcept
        {
                ++*values;
        }
        void set_error( task_error ) noexcept
        {
                if ( errors )
                        ++*errors;
        }
        void set_stopped() noexcept
        {
                ++*stopped;
        }
};

using _plain_seq_source = seq_source< uint32_t, unit, set_value_t() >;
using _plain_ll_source  = ll_source< unit, set_value_t() >;

template < typename CFG >
static task< void, CFG > wait_on_seq_entry( task_ctx&, _plain_seq_source& src, uint32_t key )
{
        co_await src.schedule( key );
}

template < typename CFG >
static task< void, CFG > wait_on_ll_entry( task_ctx&, _plain_ll_source& src )
{
        co_await src.schedule();
}

template < typename CFG >
static task< void, CFG > wait_on_ll_entry_in_child( task_ctx& ctx, _plain_ll_source& src )
{
        co_await wait_on_ll_entry< CFG >( ctx, src );
}

template < typename P >
struct _awaiting_promise
{
        P* _p = nullptr;

        [[nodiscard]] bool await_ready() const noexcept
        {
                return false;
        }
        bool await_suspend( std::coroutine_handle< P > h ) noexcept
        {
                _p = &h.promise();
                return false;
        }
        P& await_resume() const noexcept
        {
                return *_p;
        }
};

struct _start_recording_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t() >;

        bool* started;

        template < typename R >
        struct _op
        {
                using operation_state_concept = operation_state_t;

                bool* started;
                R     receiver;

                void start() noexcept
                {
                        *started = true;
                        receiver.set_value();
                }
        };

        template < typename R >
        _op< R > connect( R receiver ) &&
        {
                return { started, std::move( receiver ) };
        }
};

template < typename CFG >
static task< void, CFG > build_then_await_sender( task_ctx&, bool& started, bool& started_early )
{
        auto&  p      = co_await _awaiting_promise< typename task< void, CFG >::promise_type >{};
        auto&& aw     = p.await_transform( _start_recording_sender{ &started } );
        started_early = started;
        co_await aw;
}

template < typename CFG >
static task< void, CFG >
build_then_await_ll_entry( task_ctx&, _plain_ll_source& src, bool& linked_early )
{
        auto&  p     = co_await _awaiting_promise< typename task< void, CFG >::promise_type >{};
        auto&& aw    = p.await_transform( src.schedule() );
        linked_early = !src.empty();
        co_await aw;
}

template < typename CFG >
static task< void, CFG >
build_then_await_seq_entry( task_ctx&, _plain_seq_source& src, bool& linked_early )
{
        auto&  p     = co_await _awaiting_promise< typename task< void, CFG >::promise_type >{};
        auto&& aw    = p.await_transform( src.schedule( 1 ) );
        linked_early = !src.empty();
        co_await aw;
}

TEST_CASE_TEMPLATE(
    "task - co_await starts the operation once the coroutine is suspended",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        bool     started = false, started_early = true;
        int      values = 0, stopped = 0;

        auto op = build_then_await_sender< CFG >( ctx, started, started_early )
                      .connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        CHECK( !started_early );
        CHECK( started );
        ctx.core.run_once();
        CHECK( values == 1 );
}

TEST_CASE_TEMPLATE(
    "ll_source - co_await links the entry once the coroutine is suspended",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        _plain_ll_source src;
        bool             linked_early = true;
        int              values = 0, stopped = 0;

        auto op = build_then_await_ll_entry< CFG >( ctx, src, linked_early )
                      .connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        CHECK( !linked_early );
        CHECK( broadcast( src, []( auto& e ) {
                       e.set_value();
               } ) == 1 );
        ctx.core.run_once();
        CHECK( values == 1 );
}

TEST_CASE_TEMPLATE(
    "seq_source - co_await links the entry once the coroutine is suspended",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        _plain_seq_source src;
        bool              linked_early = true;
        int               values = 0, stopped = 0;

        auto op = build_then_await_seq_entry< CFG >( ctx, src, linked_early )
                      .connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        CHECK( !linked_early );
        auto* e = src.query_next();
        REQUIRE( e != nullptr );
        e->set_value();
        ctx.core.run_once();
        CHECK( values == 1 );
}

TEST_CASE_TEMPLATE(
    "seq_source - destroying a task suspended on an entry takes the entry out",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        _plain_seq_source src;
        int               values = 0, stopped = 0;

        auto kept = wait_on_seq_entry< CFG >( ctx, src, 2 )
                        .connect( _completion_counter{ &values, &stopped } );
        kept.start();
        {
                auto gone = wait_on_seq_entry< CFG >( ctx, src, 1 )
                                .connect( _completion_counter{ &values, &stopped } );
                gone.start();
                ctx.core.run_once();
                ctx.core.run_once();
                REQUIRE( !src.empty() );
                CHECK( src.front().key == 1 );
        }
        CHECK( stopped == 0 );
        REQUIRE( !src.empty() );
        CHECK( src.front().key == 2 );

        auto* e = src.query_next();
        REQUIRE( e != nullptr );
        e->set_value();
        ctx.core.run_once();
        CHECK( values == 1 );
        CHECK( src.empty() );
}

TEST_CASE_TEMPLATE(
    "ll_source - destroying a task suspended on an entry takes the entry out",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        _plain_ll_source src;
        int              values = 0, stopped = 0;

        auto kept =
            wait_on_ll_entry< CFG >( ctx, src ).connect( _completion_counter{ &values, &stopped } );
        kept.start();
        {
                auto gone = wait_on_ll_entry< CFG >( ctx, src )
                                .connect( _completion_counter{ &values, &stopped } );
                gone.start();
                ctx.core.run_once();
                ctx.core.run_once();
        }
        CHECK( stopped == 0 );
        CHECK( broadcast( src, []( auto& e ) {
                       e.set_value();
               } ) == 1 );
        ctx.core.run_once();
        CHECK( values == 1 );
        CHECK( src.empty() );
}

TEST_CASE_TEMPLATE(
    "task - destroying a parent suspended on a child destroys the child",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        _plain_ll_source src;
        int              values = 0, stopped = 0;
        {
                auto op = wait_on_ll_entry_in_child< CFG >( ctx, src )
                              .connect( _completion_counter{ &values, &stopped } );
                op.start();
                ctx.core.run_once();
                ctx.core.run_once();
                CHECK( !src.empty() );
        }
        CHECK( src.empty() );
        CHECK( stopped == 0 );
        CHECK( values == 0 );
}

TEST_CASE_TEMPLATE(
    "ll_source - an entry completed through front() leaves the list once its task resumes",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        _plain_ll_source src;
        int              values = 0, stopped = 0;

        auto op =
            wait_on_ll_entry< CFG >( ctx, src ).connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        REQUIRE( !src.empty() );
        src.front().set_value();
        CHECK( !src.empty() );
        ctx.core.run_once();
        CHECK( values == 1 );
        CHECK( src.empty() );
}

TEST_CASE_TEMPLATE(
    "ll_source - an entry completed through front() leaves the list when its task is destroyed",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        _plain_ll_source src;
        int              values = 0, stopped = 0;
        {
                auto op = wait_on_ll_entry< CFG >( ctx, src )
                              .connect( _completion_counter{ &values, &stopped } );
                op.start();
                ctx.core.run_once();
                REQUIRE( !src.empty() );
                src.front().set_value();
        }
        CHECK( src.empty() );
        CHECK( stopped == 0 );
        CHECK( values == 0 );
        CHECK( !ctx.core.run_once() );
}

struct _ll_source_watcher
{
        _plain_ll_source* src;
        bool*             linked_at_destruction;

        ~_ll_source_watcher()
        {
                *linked_at_destruction = !src->empty();
        }
};

template < typename CFG >
static task< void, CFG >
wait_on_ll_entry_beside_watcher( task_ctx&, _plain_ll_source& src, bool& linked_at_destruction )
{
        _ll_source_watcher watcher{ &src, &linked_at_destruction };
        co_await src.schedule();
}

TEST_CASE_TEMPLATE(
    "ll_source - a destroyed task takes its entry out before destroying its locals",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        _plain_ll_source src;
        bool             linked_at_destruction = true;
        int              values = 0, stopped = 0;
        {
                auto op = wait_on_ll_entry_beside_watcher< CFG >( ctx, src, linked_at_destruction )
                              .connect( _completion_counter{ &values, &stopped } );
                op.start();
                ctx.core.run_once();
        }
        CHECK( !linked_at_destruction );
        CHECK( src.empty() );
        CHECK( stopped == 0 );
}

struct _destruction_log_entry
{
        std::string* log;
        char         tag;

        ~_destruction_log_entry()
        {
                log->push_back( tag );
        }
};

template < typename CFG >
static task< void, CFG >
child_logging_destruction( task_ctx&, _plain_ll_source& src, std::string& log )
{
        _destruction_log_entry entry{ &log, 'c' };
        co_await src.schedule();
}

template < typename CFG >
static task< void, CFG >
parent_logging_destruction( task_ctx& ctx, _plain_ll_source& src, std::string& log )
{
        _destruction_log_entry entry{ &log, 'p' };
        co_await child_logging_destruction< CFG >( ctx, src, log );
}

TEST_CASE_TEMPLATE(
    "task - a destroyed parent destroys its child before its own locals",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem           mem;
        task_ctx         ctx{ mem };
        _plain_ll_source src;
        std::string      log;
        int              values = 0, stopped = 0;
        {
                auto op = parent_logging_destruction< CFG >( ctx, src, log )
                              .connect( _completion_counter{ &values, &stopped } );
                op.start();
                ctx.core.run_once();
                ctx.core.run_once();
                CHECK( log.empty() );
        }
        CHECK( log == "cp" );
        CHECK( src.empty() );
        CHECK( stopped == 0 );
}

struct _reschedule_then_stop
{
        [[nodiscard]] bool await_ready() const noexcept
        {
                return false;
        }
        template < typename P >
        void await_suspend( std::coroutine_handle< P > h ) noexcept
        {
                h.promise()._reschedule();
                h.promise().invoke_set_stopped();
        }
        void await_resume() const noexcept
        {
        }
};

template < typename CFG >
static task< void, CFG > stop_while_queued( task_ctx& )
{
        co_await _reschedule_then_stop{};
}

TEST_CASE_TEMPLATE(
    "task - destroying a task that completed while queued takes it off the ready list",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      values = 0, stopped = 0;
        {
                auto op = stop_while_queued< CFG >( ctx ).connect(
                    _completion_counter{ &values, &stopped } );
                op.start();
                ctx.core.run_once();
                CHECK( stopped == 1 );
        }
        CHECK( !ctx.core.run_once() );
}

enum class _op_end
{
        value,
        park,
        error
};

struct _counting_sender
{
        using sender_concept = sender_t;
        using completion_signatures =
            ecor::completion_signatures< set_value_t(), set_error_t( task_error ) >;

        _op_end end;
        int*    destroyed;

        template < typename R >
        struct _op
        {
                using operation_state_concept = operation_state_t;

                _op( _op_end end, int* destroyed, R receiver ) noexcept
                  : _end( end )
                  , _destroyed( destroyed )
                  , _receiver( std::move( receiver ) )
                {
                }
                _op( _op&& ) = delete;
                ~_op()
                {
                        ++*_destroyed;
                }

                void start() noexcept
                {
                        if ( _end == _op_end::value )
                                _receiver.set_value();
                        else if ( _end == _op_end::error )
                                _receiver.set_error( task_error::task_missing );
                }

                _op_end _end;
                int*    _destroyed;
                R       _receiver;
        };

        template < typename R >
        _op< R > connect( R receiver ) &&
        {
                return { end, destroyed, std::move( receiver ) };
        }
};

template < typename CFG >
static task< void, CFG > await_counted( task_ctx&, _op_end end, int& destroyed )
{
        co_await _counting_sender{ end, &destroyed };
}

template < typename CFG >
static task< void, CFG > read_count_within_co_await( task_ctx&, int& destroyed, int& seen )
{
        seen = ( co_await _counting_sender{ _op_end::value, &destroyed }, destroyed );
}

TEST_CASE_TEMPLATE(
    "task - an awaited operation state is destroyed exactly once",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      values = 0, stopped = 0, errors = 0, destroyed = 0;

        SUBCASE( "after it completes" )
        {
                {
                        auto op = await_counted< CFG >( ctx, _op_end::value, destroyed )
                                      .connect( _completion_counter{ &values, &stopped, &errors } );
                        op.start();
                        ctx.core.run_once();
                        ctx.core.run_once();
                        CHECK( values == 1 );
                        CHECK( destroyed == 1 );
                }
                CHECK( destroyed == 1 );
        }
        SUBCASE( "when its task is destroyed while it is pending" )
        {
                {
                        auto op = await_counted< CFG >( ctx, _op_end::park, destroyed )
                                      .connect( _completion_counter{ &values, &stopped, &errors } );
                        op.start();
                        ctx.core.run_once();
                        CHECK( destroyed == 0 );
                }
                CHECK( stopped == 0 );
                CHECK( destroyed == 1 );
        }
        SUBCASE( "when it fails in start() and its task is destroyed" )
        {
                {
                        auto op = await_counted< CFG >( ctx, _op_end::error, destroyed )
                                      .connect( _completion_counter{ &values, &stopped, &errors } );
                        op.start();
                        ctx.core.run_once();
                        CHECK( errors == 1 );
                        CHECK( destroyed == 0 );
                }
                CHECK( stopped == 0 );
                CHECK( destroyed == 1 );
        }
}

TEST_CASE_TEMPLATE(
    "task - with promise_owns_operations an operation state ends before its co_await returns",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      values = 0, stopped = 0, destroyed = 0, seen = -1;

        auto op = read_count_within_co_await< CFG >( ctx, destroyed, seen )
                      .connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        ctx.core.run_once();
        CHECK( values == 1 );
        CHECK( seen == ( CFG::promise_owns_operations ? 1 : 0 ) );
        CHECK( destroyed == 1 );
}

TEST_CASE(
    "task - promise_owns_operations adds three pointers to the promise and no awaitable destructor" )
{
        using default_promise = task< void >::promise_type;
        using owning_promise  = task< void, _owning_cfg >::promise_type;
        static_assert(
            sizeof( owning_promise ) == sizeof( default_promise ) + 3 * sizeof( void* ) );

        using default_awaitable = decltype( std::declval< default_promise& >().await_transform(
            std::declval< _plain_ll_source& >().schedule() ) );
        using owning_awaitable  = decltype( std::declval< owning_promise& >().await_transform(
            std::declval< _plain_ll_source& >().schedule() ) );
        static_assert( !std::is_trivially_destructible_v< default_awaitable > );
        static_assert( std::is_trivially_destructible_v< owning_awaitable > );

        using owning_int_awaitable = decltype( std::declval< owning_promise& >().await_transform(
            std::declval< ll_source< unit, set_value_t( int ) >& >().schedule() ) );
        static_assert( std::is_trivially_destructible_v< owning_int_awaitable > );
}

struct _captured_promise
{
        void*                promise = nullptr;
        _promise_debug_link* link    = nullptr;
};

/// Records the promise of the coroutine that awaits it, without suspending.
struct _capture_promise
{
        _captured_promise* out;

        [[nodiscard]] bool await_ready() const noexcept
        {
                return false;
        }
        template < typename P >
        bool await_suspend( std::coroutine_handle< P > h ) noexcept
        {
                out->promise = &h.promise();
                if constexpr ( std::derived_from< P, _promise_debug_link > )
                        out->link = &h.promise();
                return false;
        }
        void await_resume() const noexcept
        {
        }
};

using dp_source_t = ll_source< unit, set_value_t(), set_error_t( task_error ), set_stopped_t() >;

template < typename CFG >
static task< void, CFG > dp_child( task_ctx&, dp_source_t& src, _captured_promise& self )
{
        co_await _capture_promise{ &self };
        co_await src.schedule();
}

template < typename ParentCFG, typename ChildCFG >
static task< void, ParentCFG >
dp_parent( task_ctx& ctx, dp_source_t& src, _captured_promise& self, _captured_promise& child )
{
        co_await _capture_promise{ &self };
        co_await dp_child< ChildCFG >( ctx, src, child );
}

template < typename CFG >
static task< void, CFG > dp_grandparent(
    task_ctx&          ctx,
    dp_source_t&       src,
    _captured_promise& self,
    _captured_promise& parent,
    _captured_promise& child )
{
        co_await _capture_promise{ &self };
        co_await dp_parent< CFG, CFG >( ctx, src, parent, child );
}

template < typename CFG >
static task< void, CFG > dp_parent_of_two(
    task_ctx&          ctx,
    dp_source_t&       src,
    _captured_promise& self,
    _captured_promise& first,
    _captured_promise& second )
{
        co_await _capture_promise{ &self };
        co_await dp_child< CFG >( ctx, src, first );
        co_await dp_child< CFG >( ctx, src, second );
}

template < typename Parent, typename Child >
struct dp_pair
{
        using parent = Parent;
        using child  = Child;
};

/// Every pair of `Cfgs`, in both orders and with itself.
template < typename... Cfgs >
struct dp_pairs_of
{
        template < typename Parent >
        using row = std::tuple< dp_pair< Parent, Cfgs >... >;

        using type = decltype( std::tuple_cat( std::declval< row< Cfgs > >()... ) );
};

using dp_cfg_pairs = dp_pairs_of<
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg,
    _debug_shared_suspend_cfg,
    _owning_debug_shared_suspend_cfg >::type;

static_assert( std::tuple_size_v< dp_cfg_pairs > == 36 );

TEST_CASE( "_task_cfg_debug_parent - false unless the configuration sets it" )
{
        static_assert( !_task_cfg_debug_parent< task_default_cfg > );
        static_assert( !_task_cfg_debug_parent< _undeclared_flag_cfg > );
        static_assert( !_task_cfg_debug_parent< _owning_cfg > );
        static_assert( !_task_cfg_debug_parent< _owning_shared_suspend_cfg > );
        static_assert( _task_cfg_debug_parent< _debug_parent_cfg > );
        static_assert( _task_cfg_debug_parent< _owning_debug_parent_cfg > );
        static_assert( _task_cfg_debug_parent< _debug_shared_suspend_cfg > );
        static_assert( _task_cfg_debug_parent< _owning_debug_shared_suspend_cfg > );
}

TEST_CASE( "task - debug_parent adds one pointer to the promise and none to an awaitable" )
{
        using default_promise      = task< void >::promise_type;
        using debug_promise        = task< void, _debug_parent_cfg >::promise_type;
        using owning_promise       = task< void, _owning_cfg >::promise_type;
        using owning_debug_promise = task< void, _owning_debug_parent_cfg >::promise_type;
        static_assert( !std::is_base_of_v< _promise_debug_link, default_promise > );
        static_assert( !std::is_base_of_v< _promise_debug_link, owning_promise > );
        static_assert( sizeof( debug_promise ) == sizeof( default_promise ) + sizeof( void* ) );
        static_assert(
            sizeof( owning_debug_promise ) == sizeof( owning_promise ) + sizeof( void* ) );

        using default_awaitable = decltype( std::declval< default_promise& >().await_transform(
            std::declval< _plain_ll_source& >().schedule() ) );
        using debug_awaitable   = decltype( std::declval< debug_promise& >().await_transform(
            std::declval< _plain_ll_source& >().schedule() ) );
        static_assert( sizeof( debug_awaitable ) == sizeof( default_awaitable ) );

        using owning_awaitable = decltype( std::declval< owning_promise& >().await_transform(
            std::declval< _plain_ll_source& >().schedule() ) );
        using owning_debug_awaitable =
            decltype( std::declval< owning_debug_promise& >().await_transform(
                std::declval< _plain_ll_source& >().schedule() ) );
        static_assert( sizeof( owning_debug_awaitable ) == sizeof( owning_awaitable ) );
        static_assert( std::is_trivially_destructible_v< owning_debug_awaitable > );
}

TEST_CASE_TEMPLATE_DEFINE(
    "task - debug_parent links an awaited task exactly when both configurations set it",
    Pair,
    dp_link_test )
{
        using P                  = typename Pair::parent;
        using C                  = typename Pair::child;
        constexpr bool    linked = _task_cfg_debug_parent< P > && _task_cfg_debug_parent< C >;
        nd_mem            mem;
        task_ctx          ctx{ mem };
        dp_source_t       src;
        _captured_promise parent, child;
        int               values = 0, stopped = 0, errors = 0;

        auto op = dp_parent< P, C >( ctx, src, parent, child )
                      .connect( _completion_counter{ &values, &stopped, &errors } );
        op.start();
        ctx.core.run_once();
        ctx.core.run_once();
        REQUIRE( child.promise != nullptr );
        CHECK( ( parent.link != nullptr ) == _task_cfg_debug_parent< P > );
        CHECK( ( child.link != nullptr ) == _task_cfg_debug_parent< C > );
        if constexpr ( _task_cfg_debug_parent< P > ) {
                CHECK( static_cast< void* >( parent.link ) == parent.promise );
                CHECK( parent.link->_debug_parent == nullptr );
        }
        if constexpr ( _task_cfg_debug_parent< C > )
                CHECK( static_cast< void* >( child.link ) == child.promise );
        _promise_debug_link const* const expected   = linked ? parent.link : nullptr;
        auto const                       child_link = [&]() -> _promise_debug_link const* {
                return child.link ? child.link->_debug_parent : nullptr;
        };
        CHECK( child_link() == expected );

        SUBCASE( "and keeps the link once it completes with a value" )
        {
                broadcast( src, []( auto& e ) {
                        e.set_value();
                } );
                ctx.core.run_once();
                CHECK( child_link() == expected );
                CHECK( values == 0 );
                ctx.core.run_once();
                CHECK( values == 1 );
        }
        SUBCASE( "and keeps the link once it completes with an error" )
        {
                broadcast( src, []( auto& e ) {
                        e.set_error( task_error::task_missing );
                } );
                CHECK( child_link() == expected );
                CHECK( errors == 1 );
        }
        SUBCASE( "and keeps the link once it completes stopped" )
        {
                broadcast( src, []( auto& e ) {
                        e.set_stopped();
                } );
                CHECK( child_link() == expected );
                CHECK( stopped == 1 );
        }
        CHECK( values + errors + stopped == 1 );
}

TEST_CASE_TEMPLATE_APPLY( dp_link_test, dp_cfg_pairs );

TEST_CASE_TEMPLATE_DEFINE(
    "task - a chain suspended in a child can be destroyed, whatever the two configurations",
    Pair,
    dp_destroy_test )
{
        using P = typename Pair::parent;
        using C = typename Pair::child;
        nd_mem            mem;
        task_ctx          ctx{ mem };
        dp_source_t       src;
        _captured_promise parent, child;
        int               values = 0, stopped = 0, errors = 0;
        {
                auto op = dp_parent< P, C >( ctx, src, parent, child )
                              .connect( _completion_counter{ &values, &stopped, &errors } );
                op.start();
                ctx.core.run_once();
                ctx.core.run_once();
                CHECK( !src.empty() );
        }
        CHECK( values == 0 );
        CHECK( errors == 0 );
        CHECK( stopped == 0 );
        CHECK( src.empty() );
        CHECK( !ctx.core.run_once() );
}

TEST_CASE_TEMPLATE_APPLY( dp_destroy_test, dp_cfg_pairs );

TEST_CASE_TEMPLATE(
    "task - debug_parent links each task of a chain of three to the one above",
    CFG,
    _debug_parent_cfg,
    _owning_debug_parent_cfg,
    _debug_shared_suspend_cfg,
    _owning_debug_shared_suspend_cfg )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        dp_source_t       src;
        _captured_promise grandparent, parent, child;
        int               values = 0, stopped = 0;

        auto op = dp_grandparent< CFG >( ctx, src, grandparent, parent, child )
                      .connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        ctx.core.run_once();
        ctx.core.run_once();
        REQUIRE( child.link != nullptr );
        CHECK( child.link->_debug_parent == parent.link );
        CHECK( parent.link->_debug_parent == grandparent.link );
        CHECK( grandparent.link->_debug_parent == nullptr );

        broadcast( src, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_once();
        CHECK( child.link->_debug_parent == parent.link );
        CHECK( parent.link->_debug_parent == grandparent.link );
        ctx.core.run_once();
        CHECK( parent.link->_debug_parent == grandparent.link );
        CHECK( values == 0 );
        ctx.core.run_once();
        CHECK( values == 1 );
}

TEST_CASE_TEMPLATE(
    "task - debug_parent links each child a task awaits in turn",
    CFG,
    _debug_parent_cfg,
    _owning_debug_parent_cfg,
    _debug_shared_suspend_cfg,
    _owning_debug_shared_suspend_cfg )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        dp_source_t       src;
        _captured_promise parent, first, second;
        int               values = 0, stopped = 0;

        auto op = dp_parent_of_two< CFG >( ctx, src, parent, first, second )
                      .connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        ctx.core.run_once();
        REQUIRE( first.link != nullptr );
        CHECK( first.link->_debug_parent == parent.link );
        CHECK( second.link == nullptr );

        broadcast( src, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_once();
        ctx.core.run_once();
        ctx.core.run_once();
        REQUIRE( second.link != nullptr );
        CHECK( second.link->_debug_parent == parent.link );

        broadcast( src, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_once();
        CHECK( second.link->_debug_parent == parent.link );
        ctx.core.run_once();
        CHECK( values == 1 );
}

template < typename CFG >
static task< void, CFG > dp_parent_of_when_any(
    task_ctx&          ctx,
    dp_source_t&       src_a,
    dp_source_t&       src_b,
    _captured_promise& self,
    _captured_promise& a,
    _captured_promise& b )
{
        co_await _capture_promise{ &self };
        co_await when_any( dp_child< CFG >( ctx, src_a, a ), dp_child< CFG >( ctx, src_b, b ) );
}

template < typename CFG >
static task< void, CFG > dp_parent_of_then(
    task_ctx&          ctx,
    dp_source_t&       src,
    _captured_promise& self,
    _captured_promise& child )
{
        co_await _capture_promise{ &self };
        co_await ( dp_child< CFG >( ctx, src, child ) | then( [] {} ) );
}

TEST_CASE_TEMPLATE(
    "task - debug_parent links the tasks inside when_any to the task awaiting it",
    CFG,
    _debug_parent_cfg,
    _owning_debug_parent_cfg,
    _debug_shared_suspend_cfg,
    _owning_debug_shared_suspend_cfg )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        dp_source_t       src_a, src_b;
        _captured_promise parent, a, b;
        int               values = 0, stopped = 0;

        auto op = dp_parent_of_when_any< CFG >( ctx, src_a, src_b, parent, a, b )
                      .connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        ctx.core.run_once();
        ctx.core.run_once();
        REQUIRE( a.link != nullptr );
        REQUIRE( b.link != nullptr );
        CHECK( a.link->_debug_parent == parent.link );
        CHECK( b.link->_debug_parent == parent.link );

        broadcast( src_a, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_once();
        broadcast( src_b, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_once();
        CHECK( b.link->_debug_parent == parent.link );
        CHECK( values == 0 );
        ctx.core.run_once();
        CHECK( values == 1 );
}

TEST_CASE_TEMPLATE(
    "task - debug_parent links a task inside then to the task awaiting it",
    CFG,
    _debug_parent_cfg,
    _owning_debug_parent_cfg,
    _debug_shared_suspend_cfg,
    _owning_debug_shared_suspend_cfg )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        dp_source_t       src;
        _captured_promise parent, child;
        int               values = 0, stopped = 0;

        auto op = dp_parent_of_then< CFG >( ctx, src, parent, child )
                      .connect( _completion_counter{ &values, &stopped } );
        op.start();
        ctx.core.run_once();
        ctx.core.run_once();
        REQUIRE( child.link != nullptr );
        CHECK( child.link->_debug_parent == parent.link );

        broadcast( src, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_once();
        ctx.core.run_once();
        CHECK( values == 1 );
}

/// Trivial to destroy, but not to construct.
struct ms_initialized
{
        int v = 7;
};

TEST_CASE( "_manual_slot - trivially destructible exactly when its value type is" )
{
        static_assert( std::is_trivially_destructible_v< _manual_slot< int > > );
        static_assert( std::is_trivially_destructible_v< _manual_slot< ms_initialized > > );
        static_assert( !std::is_trivially_destructible_v< _manual_slot< std::string > > );
}

TEST_CASE( "set_value_signature - one value, or none for void" )
{
        static_assert( std::same_as< set_value_signature< int >, set_value_t( int ) > );
        static_assert(
            std::same_as< set_value_signature< std::string >, set_value_t( std::string ) > );
        static_assert( std::same_as< set_value_signature< void >, set_value_t() > );
}

template < typename T, typename... Args >
concept ms_can_emplace =
    requires( _manual_slot< T >& o, Args&&... args ) { o.emplace( (Args&&) args... ); };

TEST_CASE( "_manual_slot - emplace() takes what constructs the value, and casts nothing" )
{
        static_assert( ms_can_emplace< int*, int* > );
        static_assert( ms_can_emplace< int const*, int* > );
        static_assert( !ms_can_emplace< int*, long > );
        static_assert( !ms_can_emplace< int*, char* > );
        static_assert( !ms_can_emplace< int*, int const* > );
        static_assert( ms_can_emplace< std::string, char const* > );
        static_assert( !ms_can_emplace< std::string, int* > );
        // A reference binds, but not to a temporary made by a conversion.
        static_assert( ms_can_emplace< std::string&, std::string& > );
        static_assert( ms_can_emplace< std::string const&, std::string > );
        static_assert( !ms_can_emplace< std::string&, std::string const& > );
        static_assert( !ms_can_emplace< std::string const&, char const* > );
}

/// Counts its destructions.
struct ms_counted
{
        int* destroyed;

        ~ms_counted()
        {
                ++*destroyed;
        }
};

TEST_CASE( "_manual_slot - destroys what it holds once" )
{
        SUBCASE( "reset() destroys the value once" )
        {
                int                        destroyed = 0;
                _manual_slot< ms_counted > o;
                o.emplace( &destroyed );
                o.reset();
                CHECK( destroyed == 1 );
                o.reset();
                CHECK( destroyed == 1 );
        }
        SUBCASE( "the destructor destroys a value it holds" )
        {
                int destroyed = 0;
                {
                        _manual_slot< ms_counted > o;
                        o.emplace( &destroyed );
                        CHECK( ( *o ).destroyed == &destroyed );
                }
                CHECK( destroyed == 1 );
        }
}

/// Trivial to construct and destroy, but cannot be moved, as an operation state.
struct ms_immovable
{
        int v;

        ms_immovable() = default;
        explicit ms_immovable( int x )
          : v( x )
        {
        }
        ms_immovable( ms_immovable&& )            = delete;
        ms_immovable& operator=( ms_immovable&& ) = delete;
};

TEST_CASE( "_manual_slot - a trivial type that can be assigned has no flag" )
{
        static_assert( sizeof( _manual_slot< int > ) == sizeof( int ) );
        static_assert( sizeof( _manual_slot< char > ) == sizeof( char ) );

        _manual_slot< int > o;
        CHECK( o.emplace( 1 ) == 1 );
        CHECK( *o == 1 );
        o.reset();
        CHECK( o.emplace( 2 ) == 2 );
        CHECK( *o.operator->() == 2 );

        _manual_slot< ms_immovable > im;
        im.emplace( 3 );
        CHECK( im->v == 3 );
}

TEST_CASE( "_value_completion - how many value completions there are, and the only one's values" )
{
        using err_t  = set_error_t( task_error );
        using none   = _value_completion< completion_signatures< err_t, set_stopped_t() > >;
        using empty  = _value_completion< completion_signatures< set_value_t(), err_t > >;
        using single = _value_completion<
            completion_signatures< err_t, set_value_t( int, std::string& ), set_stopped_t() > >;
        using several =
            _value_completion< completion_signatures< set_value_t( int ), set_value_t( float ) > >;

        CHECK( none::count == 0 );
        CHECK( empty::count == 1 );
        CHECK( single::count == 1 );
        CHECK( several::count == 2 );
        CHECK( std::same_as< none::args, _type_list<> > );
        CHECK( std::same_as< empty::args, _type_list<> > );
        CHECK( std::same_as< single::args, _type_list< int, std::string& > > );
        CHECK( std::same_as< several::args, _type_list<> > );
}

/// Its constructor accepts anything, but compiles only for an `int`.
struct ms_forwarding
{
        int v;

        template < typename... Args >
        explicit ms_forwarding( Args&&... args )
          : v{ (Args&&) args... }
        {
        }
        ms_forwarding( ms_forwarding const& )            = delete;
        ms_forwarding& operator=( ms_forwarding const& ) = delete;
};

TEST_CASE( "_call_result - builds what the call returns, whatever its constructors" )
{
        int                                           calls = 0;
        std::optional< _call_result< ms_immovable > > im;
        im.emplace( [&] {
                ++calls;
                return ms_immovable{ 4 };
        } );
        CHECK( im->value.v == 4 );
        CHECK( calls == 1 );

        std::optional< _call_result< ms_forwarding > > fw;
        fw.emplace( [&] {
                return ms_forwarding( 5 );
        } );
        CHECK( fw->value.v == 5 );
}

/// Resets, in its destructor, the slot that holds it.
struct ms_resets_owner
{
        _manual_slot< ms_resets_owner >* owner;
        int*                             destroyed;

        ~ms_resets_owner()
        {
                if ( ++*destroyed == 1 )
                        owner->reset();
        }
};

TEST_CASE( "_manual_slot - is empty when the value's destructor runs" )
{
        int                             destroyed = 0;
        _manual_slot< ms_resets_owner > o;
        o.emplace( &o, &destroyed );
        o.reset();
        CHECK( destroyed == 1 );
}

TEST_CASE( "_raw_slot - builds what the call returns in place, whatever its constructors" )
{
        _raw_slot< ms_immovable > im;
        ms_immovable&             v = im.emplace_from( [] {
                return ms_immovable{ 4 };
        } );
        CHECK( &v == &*im );
        CHECK( im->v == 4 );
        im.destroy_then_clear();

        _raw_slot< ms_forwarding > fw;
        fw.emplace_from( [] {
                return ms_forwarding( 5 );
        } );
        CHECK( fw->v == 5 );
        fw.destroy_then_clear();

        _raw_slot< std::string > str;
        CHECK( str.emplace( 3, 'a' ) == "aaa" );
        str.destroy_then_clear();
}

namespace
{

        struct rs_asks_owner
        {
                _raw_slot< rs_asks_owner >* owner;
                bool*                       was_full;

                ~rs_asks_owner()
                {
                        *was_full = owner->has_value();
                }
        };

}  // namespace

TEST_CASE( "_raw_slot - the owner decides whether it is full while the value is destroyed" )
{
        _raw_slot< rs_asks_owner > o;
        CHECK( !o.has_value() );

        bool was_full = false;
        o.emplace_from( [&] {
                return rs_asks_owner{ &o, &was_full };
        } );
        CHECK( o.has_value() );
        o.destroy_then_clear();
        CHECK( was_full );
        CHECK( !o.has_value() );

        o.emplace_from( [&] {
                return rs_asks_owner{ &o, &was_full };
        } );
        o.clear_then_destroy();
        CHECK( !was_full );
        CHECK( !o.has_value() );
}

TEST_CASE( "_raw_slot - stays empty when the call that makes the value throws" )
{
        _raw_slot< ms_immovable > o;
        CHECK_THROWS_AS(
            o.emplace_from( []() -> ms_immovable {
                    throw 1;
            } ),
            int );
        CHECK( !o.has_value() );
}

TEST_CASE( "_raw_slot - its destructor leaves the value alone" )
{
        static_assert( std::is_trivially_destructible_v< _raw_slot< ms_counted > > );

        int destroyed = 0;
        {
                _raw_slot< ms_counted > o;
                o.emplace_from( [&] {
                        return ms_counted{ &destroyed };
                } );
        }
        CHECK( destroyed == 0 );

        _raw_slot< ms_counted > o;
        o.emplace_from( [&] {
                return ms_counted{ &destroyed };
        } );
        o.destroy_then_clear();
        CHECK( destroyed == 1 );
}

namespace
{
        struct _tl_link : zll::ll_base< _tl_link >
        {
        };

        struct _tl_node : _tl_link
        {
                explicit _tl_node( int v )
                  : value( v )
                {
                }

                int value;
        };

        struct _tl_left : _tl_link
        {
        };

        struct _tl_right : _tl_link
        {
        };

        struct _tl_twice : _tl_left, _tl_right
        {
        };

        template < typename T >
        concept _has_typed_list = requires { typename _typed_list< T, _tl_link >; };
}  // namespace

TEST_CASE( "_typed_list - keeps FIFO order and hands back the node type" )
{
        _typed_list< _tl_node, _tl_link > l;
        _tl_node                          a{ 1 }, b{ 2 }, c{ 3 };
        static_assert( std::same_as< decltype( l.take_front() ), _tl_node& > );
        CHECK( l.empty() );

        l.link_back( a );
        l.link_back( b );
        l.link_back( c );
        CHECK( !l.empty() );
        CHECK( &l.front() == &a );
        CHECK( l.take_front().value == 1 );
        CHECK( l.take_front().value == 2 );
        CHECK( &l.front() == &c );
        CHECK( l.take_front().value == 3 );
        CHECK( l.empty() );
}

TEST_CASE( "_typed_list - a doubly-inherited link node is rejected at compile time" )
{
        // A node that reached the link twice would leave ll_header ambiguous and quietly
        // corrupt a list, so _typed_list constrains on std::derived_from, which is defined via
        // the pointer conversion and therefore fails for an ambiguous base.
        static_assert( _has_typed_list< _tl_left >, "an unambiguous link node must be usable" );
        static_assert( !_has_typed_list< _tl_twice >, "an ambiguous link node must be rejected" );
}

struct test_exception : std::exception
{
        char const* what() const noexcept override
        {
                return "test_exception";
        }
};

static ecor::task< void > throwing_task( task_ctx& ctx )
{
        throw test_exception{};
        co_return;
}

TEST_CASE( "unhandled_exception" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        bool exception_caught = false;

        struct exception_receiver
        {
                using receiver_concept = ecor::receiver_t;
                bool* _caught;

                void set_value() noexcept
                {
                }

                void set_error( task_error e ) noexcept
                {
                        if ( e == task_error::task_unhandled_exception )
                                *_caught = true;
                }

                void set_stopped() noexcept
                {
                }
        };

        auto h = throwing_task( ctx ).connect( exception_receiver{ ._caught = &exception_caught } );
        h.start();

        while ( ctx.core.run_once() )
                ;

        CHECK( exception_caught );
}

struct custom_error
{
};

struct custom_config
{
        using error_signatures =
            completion_signatures< set_error_t( custom_error ), set_error_t( task_error ) >;
        using trace_type = task_default_trace;

        static task_error convert_error( task_error err ) noexcept
        {
                return err;
        }
};

static ecor::task< void, custom_config > yielding_task( task_ctx& )
{
        co_yield with_error( custom_error{} );
}

TEST_CASE( "yield_value with error" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        bool error_caught = false;

        struct error_receiver
        {
                using receiver_concept = ecor::receiver_t;
                bool* _caught;

                void set_value() noexcept
                {
                }

                void set_error( custom_error ) noexcept
                {
                        *_caught = true;
                }

                void set_error( task_error ) noexcept
                {
                }

                void set_stopped() noexcept
                {
                }
        };

        auto h = yielding_task( ctx ).connect( error_receiver{ ._caught = &error_caught } );
        h.start();

        while ( ctx.core.run_once() )
                ;

        CHECK( error_caught );
}

static task< void > set_stopped_helper( task_ctx&, ll_source< unit, set_value_t() >& src )
{
        co_await src.schedule();
}

TEST_CASE( "task - destroying a pending operation does not complete its receiver" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        bool stopped = false;

        struct stopped_receiver
        {
                using receiver_concept = ecor::receiver_t;
                bool* _stopped;

                void set_value() noexcept
                {
                }

                void set_stopped() noexcept
                {
                        *_stopped = true;
                }

                void set_error( task_error ) noexcept
                {
                }
        };

        ll_source< unit, set_value_t() > src;


        {
                auto op = set_stopped_helper( ctx, src )
                              .connect( stopped_receiver{ ._stopped = &stopped } );
                op.start();
                ctx.core.run_once();  // Task suspends on src.schedule()
        }

        CHECK_FALSE( stopped );
        CHECK( src.empty() );
}

TEST_CASE( "task cleanup on destruction before start" )
{
        struct tracker
        {
                int* _destructed_count;
                tracker( int* count )
                  : _destructed_count( count )
                {
                }
                tracker( tracker const& ) = default;
                tracker( tracker&& )      = default;
                ~tracker()
                {
                        if ( _destructed_count )
                                ( *_destructed_count )++;
                }
        };

        struct Coro
        {
                static task< void > run( task_ctx&, tracker )
                {
                        co_return;
                }
        };

        nd_mem   mem;
        task_ctx ctx{ mem };

        int destructed_count = 0;
        {
                auto t = Coro::run( ctx, tracker{ &destructed_count } );
                // tracker temporary destroyed here after call returns
                CHECK( destructed_count == 1 );
        }
        // task 't' destroyed here -> frame destroyed -> argument inside frame destroyed
        CHECK( destructed_count == 2 );
}

static task< void > task_frame_free_helper( task_ctx& )
{
        co_return;
}

TEST_CASE( "~_task_op frees frame after normal completion" )
{
        // Regression test: _task_op must destroy the coroutine handle even when
        // the coroutine has already reached final_suspend (h.done() == true).
        // final_suspend returns suspend_always, so the frame is NOT freed by the
        // runtime — whoever holds the last handle (i.e. _task_op) is responsible.

        struct tracking_mem
        {
                std::size_t allocated   = 0;
                std::size_t deallocated = 0;

                void* allocate( std::size_t bytes, std::size_t align )
                {
                        allocated += bytes;
                        return ::operator new( bytes, std::align_val_t( align ) );
                }
                void deallocate( void* p, std::size_t bytes, std::size_t align )
                {
                        deallocated += bytes;
                        ::operator delete( p, std::align_val_t( align ) );
                }
        };

        tracking_mem mem;
        {
                task_ctx ctx{ mem };

                {
                        auto op = task_frame_free_helper( ctx ).connect( _dummy_receiver{} );
                        op.start();
                        // Drive the coroutine to co_return (reaches final_suspend, done()==true)
                        while ( ctx.core.run_once() )
                                ;
                        // op destroyed here — must call h.destroy() despite h.done()==true
                }
        }

        CHECK( mem.allocated > 0 );
        CHECK( mem.allocated == mem.deallocated );
}

TEST_CASE( "all_value_signatures_singular concept" )
{
        // Basic singular signatures
        static_assert( !all_value_signatures_singular< set_value_t() > );
        static_assert( all_value_signatures_singular< set_value_t( int ) > );
        static_assert( all_value_signatures_singular< set_value_t( std::string ) > );

        // Mix of singular and non-value signatures
        static_assert( all_value_signatures_singular<
                       set_value_t( int ),
                       set_error_t( std::exception_ptr ) > );
        static_assert( !all_value_signatures_singular< set_value_t(), set_stopped_t() > );

        // Multiple singular value signatures
        static_assert( all_value_signatures_singular< set_value_t( int ), set_value_t( double ) > );

        // Non-singular value signatures (should fail concept check)
        static_assert( !all_value_signatures_singular< set_value_t( int, int ) > );
        static_assert( !all_value_signatures_singular< set_value_t( int, double, char ) > );

        // Mix including a non-singular value signature
        static_assert(
            !all_value_signatures_singular< set_value_t( int ), set_value_t( int, int ) > );
        static_assert(
            !all_value_signatures_singular< set_error_t( int ), set_value_t( int, int ) > );

        // Error and Stop signatures are not considered multi-value value signatures
        // (even if they have multiple arguments, though standard ones don't usually)
        // But set_error_t is typically (E), set_stopped_t is ().
        // If we made a custom multi-arg error, it shouldn't trigger the value check logic unless it
        // matches set_value_t.
        static_assert( all_value_signatures_singular< set_error_t( int ) > );
}


namespace as_variant_test
{
        struct error_receiver
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;
                void  set_value( auto )
                {
                        CHECK( false );
                }
                void set_error( int e )
                {
                        CHECK( e == 42 );
                        *_called = true;
                }
                void set_stopped()
                {
                        CHECK( false );
                }
        };

        struct stopped_receiver
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;
                void  set_value( auto )
                {
                        CHECK( false );
                }
                void set_error( auto )
                {
                        CHECK( false );
                }
                void set_stopped()
                {
                        *_called = true;
                }
        };
}  // namespace as_variant_test

TEST_CASE( "as_variant - error, stopped propagation and constraints" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        // Test Error Propagation
        {
                ll_source< unit, set_value_t( int ), set_error_t( int ) > src;
                bool                                                      error_called = false;

                auto op = as_variant( src.schedule() )
                              .connect( as_variant_test::error_receiver{ &error_called } );
                op.start();
                broadcast( src, []( auto& e ) {
                        e.set_error( 42 );
                } );
                CHECK( error_called );
        }

        // Test Stopped Propagation
        {
                ll_source< unit, set_value_t( int ), set_stopped_t() > src;
                bool                                                   stopped_called = false;

                auto op = as_variant( src.schedule() )
                              .connect( as_variant_test::stopped_receiver{ &stopped_called } );
                op.start();
                broadcast( src, []( auto& e ) {
                        e.set_stopped();
                } );
                CHECK( stopped_called );
        }

        // Test Constraint: Multi-value signature rejection
        {
                // This sender has set_value(int, int), which is not singular.
                // Connecting to as_variant should invoke the static_assert failure constraint.
                // Since we can't test compile failure easily in this file, we verify the
                // trait/concept check directly.

                // Positive control: singular sender should be connectable
                using singular_sender = ll_source< unit, set_value_t( int ) >;
                using as_variant_singular =
                    decltype( as_variant( std::declval< singular_sender >().schedule() ) );

                // Check that singular IS connectable
                static_assert( requires( as_variant_singular s, _dummy_receiver r ) {
                        { std::move( s ).connect( std::move( r ) ) };
                } );
        }
}


namespace
{
        struct check_value_receiver
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;
                int*  _val;

                void set_value( int v )
                {
                        *_called = true;
                        *_val    = v;
                }
                void set_error( auto&&... )
                {
                        FAIL( "set_error should not be called" );
                }
                void set_stopped()
                {
                        FAIL( "set_stopped should not be called" );
                }
        };

        struct check_string_receiver
        {
                using receiver_concept = ecor::receiver_t;
                bool*        _called;
                std::string* _val;

                void set_value( std::string v )
                {
                        *_called = true;
                        *_val    = v;
                }
                void set_error( auto&&... )
                {
                        FAIL( "set_error should not be called" );
                }
                void set_stopped()
                {
                        FAIL( "set_stopped should not be called" );
                }
        };

        struct check_stopped_receiver
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;

                void set_value( auto&&... )
                {
                        FAIL( "set_value should not be called" );
                }
                void set_error( auto&&... )
                {
                        FAIL( "set_error should not be called" );
                }
                void set_stopped()
                {
                        *_called = true;
                }
        };
}  // namespace

TEST_CASE( "err_to_val - basic operations" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        SUBCASE( "error to value transformation" )
        {
                ll_source< unit, set_error_t( int ) > src;
                bool                                  value_called   = false;
                int                                   received_value = -1;

                auto op = ( src.schedule() | err_to_val )
                              .connect( check_value_receiver{ &value_called, &received_value } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_error( 42 );
                } );
                CHECK( value_called );
                CHECK( received_value == 42 );
        }

        SUBCASE( "value pass-through" )
        {
                ll_source< unit, set_value_t( std::string ) > src;
                bool                                          value_called = false;
                std::string                                   received_value;

                auto op = ( src.schedule() | err_to_val )
                              .connect( check_string_receiver{ &value_called, &received_value } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_value( "hello" );
                } );
                CHECK( value_called );
                CHECK( received_value == "hello" );
        }

        SUBCASE( "stopped pass-through" )
        {
                ll_source< unit, set_stopped_t() > src;
                bool                               stopped_called = false;

                auto op = ( src.schedule() | err_to_val )
                              .connect( check_stopped_receiver{ &stopped_called } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_stopped();
                } );
                CHECK( stopped_called );
        }
}


namespace
{
        struct sink_err_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;
                bool* _has_value;
                bool* _holds_int;
                int*  _val_int;

                void set_value( auto v )
                {
                        *_called    = true;
                        *_has_value = v.has_value();
                        if ( v.has_value() ) {
                                auto& var = *v;
                                if ( std::holds_alternative< int >( var ) ) {
                                        *_holds_int = true;
                                        *_val_int   = std::get< int >( var );
                                }
                        }
                }
                void set_error( auto&&... )
                {
                        FAIL( "Should not be called" );
                }
                void set_stopped()
                {
                        FAIL( "Should not be called" );
                }
        };

        struct sink_err_recv_null
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;
                bool* _has_value;

                void set_value( auto v )
                {
                        *_called    = true;
                        *_has_value = v.has_value();
                }
                void set_error( auto&&... )
                {
                        FAIL( "Should not be called" );
                }
                void set_stopped()
                {
                        FAIL( "Should not be called" );
                }
        };

        struct sink_err_multi_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool*                             _called;
                std::variant< int, std::string >* _val;

                void set_value( auto v )
                {
                        *_called = true;
                        if ( v.has_value() ) {
                                std::visit(
                                    [this]( auto&& arg ) {
                                            using T = std::decay_t< decltype( arg ) >;
                                            if constexpr ( std::is_same_v< T, int > )
                                                    *_val = arg;
                                            else if constexpr ( std::is_same_v< T, std::string > )
                                                    *_val = arg;
                                    },
                                    *v );
                        }
                }
                void set_error( auto&&... )
                {
                        FAIL( "Should be handled by sink_err" );
                }
                void set_stopped()
                {
                        FAIL( "Should not stop" );
                }
        };

        struct sink_err_stopped_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool* _stopped;

                void set_value( auto... )
                {
                        FAIL( "Should not be called" );
                }
                void set_error( auto&&... )
                {
                        FAIL( "Should not be called" );
                }
                void set_stopped()
                {
                        *_stopped = true;
                }
        };
}  // namespace

TEST_CASE( "sink_err - basic operations" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        SUBCASE( "error to value transformation" )
        {
                ll_source< unit, set_error_t( int ) > src;
                bool                                  called    = false;
                bool                                  has_value = false;
                bool                                  holds_int = false;
                int                                   val_int   = -1;

                auto op =
                    ( src.schedule() | sink_err )
                        .connect( sink_err_recv{ &called, &has_value, &holds_int, &val_int } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_error( 42 );
                } );
                CHECK( called );
                CHECK( has_value );
                CHECK( holds_int );
                CHECK( val_int == 42 );
        }


        SUBCASE( "value to nullopt transformation" )
        {
                ll_source< unit, set_value_t(), set_error_t( int ) > src;
                bool                                                 called    = false;
                bool                                                 has_value = true;

                auto op = ( src.schedule() | sink_err )
                              .connect( sink_err_recv_null{ &called, &has_value } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_value();
                } );
                CHECK( called );
                CHECK( !has_value );
        }

        SUBCASE( "multiple error types" )
        {
                ll_source< unit, set_value_t(), set_error_t( int ), set_error_t( std::string ) >
                                                 src;
                bool                             called = false;
                std::variant< int, std::string > val;

                // Note: connect returns an op state that is typically not reusable for start().
                // We need to re-connect for the second test or use two separate ops.
                // But ll_source supports multiple receivers anyway.

                {
                        auto op = ( src.schedule() | sink_err )
                                      .connect( sink_err_multi_recv{ &called, &val } );
                        op.start();
                        broadcast( src, []( auto& e ) {
                                e.set_error( 123 );
                        } );
                }
                CHECK( called );
                CHECK( std::holds_alternative< int >( val ) );
                CHECK( std::get< int >( val ) == 123 );

                called = false;
                val    = 0;  // reset variant to int

                {
                        auto op = ( src.schedule() | sink_err )
                                      .connect( sink_err_multi_recv{ &called, &val } );
                        op.start();
                        broadcast( src, []( auto& e ) {
                                e.set_error( std::string( "oops" ) );
                        } );
                }
                CHECK( called );
                CHECK( std::holds_alternative< std::string >( val ) );
                CHECK( std::get< std::string >( val ) == "oops" );
        }

        SUBCASE( "stopped propagation" )
        {
                ll_source< unit, set_error_t( int ), set_value_t(), set_stopped_t() > src;
                bool stopped_called = false;

                auto op = ( src.schedule() | sink_err )
                              .connect( sink_err_stopped_recv{ &stopped_called } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_stopped();
                } );
                CHECK( stopped_called );
        }
}

namespace
{
        struct then_int_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;
                int*  _val;

                void set_value( int v )
                {
                        *_called = true;
                        *_val    = v;
                }
                void set_error( auto&&... )
                {
                        FAIL( "set_error should not be called" );
                }
                void set_stopped()
                {
                        FAIL( "set_stopped should not be called" );
                }
        };

        struct then_string_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool*        _called;
                std::string* _val;

                void set_value( std::string v )
                {
                        *_called = true;
                        *_val    = std::move( v );
                }
                void set_error( auto&&... )
                {
                        FAIL( "set_error should not be called" );
                }
                void set_stopped()
                {
                        FAIL( "set_stopped should not be called" );
                }
        };

        struct then_void_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;

                void set_value()
                {
                        *_called = true;
                }
                void set_error( auto&&... )
                {
                        FAIL( "set_error should not be called" );
                }
                void set_stopped()
                {
                        FAIL( "set_stopped should not be called" );
                }
        };

        struct then_error_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;
                int*  _val;

                void set_value( auto&&... )
                {
                        FAIL( "set_value should not be called" );
                }
                void set_error( int e )
                {
                        *_called = true;
                        *_val    = e;
                }
                void set_stopped()
                {
                        FAIL( "set_stopped should not be called" );
                }
        };

        struct then_stopped_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool* _called;

                void set_value( auto&&... )
                {
                        FAIL( "set_value should not be called" );
                }
                void set_error( auto&&... )
                {
                        FAIL( "set_error should not be called" );
                }
                void set_stopped()
                {
                        *_called = true;
                }
        };
}  // namespace

/// An adaptor written against the public base class only.
struct ac_twice : sender_adaptor_closure< ac_twice >
{
        template < sender S >
        auto operator()( S s ) const
        {
                return ecor::then( std::move( s ), []( int v ) {
                        return 2 * v;
                } );
        }
};

struct ac_add
{
        int by;

        int operator()( int v ) const
        {
                return v + by;
        }
};

template < typename L, typename R >
concept ac_pipeable = requires( L l, R r ) { std::move( l ) | std::move( r ); };

TEST_CASE( "sender_adaptor_closure - combining adaptors changes no type" )
{
        auto     s = ecor::just( 1 );
        auto     a = ecor::then( ac_add{ 1 } );
        auto     b = ecor::then( []( int v ) {
                return static_cast< long >( v );
        } );
        ac_twice t;

        static_assert( std::same_as< decltype( a( s ) ), decltype( s | a ) > );
        static_assert( std::same_as< decltype( s | a ), decltype( ecor::then( s, ac_add{} ) ) > );
        static_assert( std::same_as< decltype( s | ( a | b ) ), decltype( s | a | b ) > );
        static_assert( std::same_as< decltype( s | ( a | t | b ) ), decltype( s | a | t | b ) > );
        static_assert(
            std::same_as< decltype( s | ( a | ( t | b ) ) ), decltype( s | a | t | b ) > );

        static_assert( !sender< decltype( a ) > );
        static_assert( !sender< decltype( a | b ) > );
        static_assert( ac_pipeable< decltype( s ), decltype( a ) > );
        static_assert( ac_pipeable< decltype( a ), decltype( b ) > );
        static_assert( !ac_pipeable< int, decltype( a ) > );
        static_assert( !ac_pipeable< decltype( a ), int > );
        static_assert( !ac_pipeable< decltype( a ), decltype( s ) > );
}

template < typename S, typename C >
concept ac_same_either_way = std::same_as<
    decltype( std::declval< C >()( std::declval< S >() ) ),
    decltype( std::declval< S >() | std::declval< C >() ) >;

TEST_CASE( "sender_adaptor_closure - every adaptor can be called, piped and combined" )
{
        using sender_t = decltype( std::declval< wa_source_t& >().schedule() );
        auto f         = []( auto&... ) {
                return ecor::just( 1 );
        };
        auto check = []< typename C >( C const& ) {
                using then_t = decltype( ecor::then( ac_add{} ) );
                static_assert( !sender< C > );
                static_assert( ac_same_either_way< sender_t, C > );
                static_assert( ac_pipeable< C, then_t > );
                static_assert( ac_pipeable< then_t, C > );
                static_assert(
                    std::same_as<
                        decltype( std::declval< sender_t >() | ( std::declval< then_t >() | std::declval< C >() ) ),
                        decltype( std::declval< sender_t >() | std::declval< then_t >() | std::declval< C >() ) > );
        };
        check( ecor::then( ac_add{} ) );
        check( ecor::let_value( f ) );
        check( ecor::let_error( f ) );
        check( ecor::let_stopped( f ) );
        check( ecor::as_variant );
        check( ecor::err_to_val );
        check( ecor::sink_err );
        check( ecor::unstoppable );
        check( ecor::stopped_as_optional );
}

TEST_CASE( "sender_adaptor_closure - a combined recovery handles each completion once" )
{
        wa_source_t src;
        wa_log      log;
        auto const  recover = ecor::let_error( []( int& e ) {
                                     return ecor::just( 100 + e );
                              } ) |
                              ecor::let_stopped( [] {
                                     return ecor::just( 200 );
                              } ) |
                              ecor::unstoppable;
        auto        op      = ( src.schedule() | recover ).connect( wa_recv{ &log } );
        op.start();

        SUBCASE( "a value" )
        {
                src.query_next()->set_value( 1 );
                CHECK( log.value == 1 );
        }
        SUBCASE( "an error" )
        {
                src.query_next()->set_error( 3 );
                CHECK( log.value == 103 );
        }
        SUBCASE( "a stop" )
        {
                src.query_next()->set_stopped();
                CHECK( log.value == 200 );
        }
        CHECK( log.values == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "sender_adaptor_closure - a combined adaptor applies its parts from left to right" )
{
        wa_source_t src;
        wa_log      log;
        auto const  c  = ecor::then( ac_add{ 1 } ) | ac_twice{} | ecor::then( ac_add{ 3 } );
        auto        op = ( src.schedule() | c ).connect( wa_recv{ &log } );
        op.start();

        SUBCASE( "a value" )
        {
                src.query_next()->set_value( 10 );
                CHECK( log.values == 1 );
                CHECK( log.value == 25 );
        }
        SUBCASE( "an error" )
        {
                src.query_next()->set_error( 3 );
                CHECK( log.errors == 1 );
                CHECK( log.error == 3 );
        }
        SUBCASE( "a stop" )
        {
                src.query_next()->set_stopped();
                CHECK( log.stops == 1 );
        }
        CHECK( log.calls() == 1 );
}

/// Adds `by.front()`. A moved-from one has an empty `by`, and gives -1.
struct ac_add_vec
{
        std::vector< int > by;

        int operator()( int v ) const
        {
                return by.empty() ? -1 : v + by.front();
        }
};

struct ac_just_add_vec
{
        ac_add_vec add;

        auto operator()( int& v ) const
        {
                return ecor::just( add( v ) );
        }
};

/// The value `s` completes with, -100 when it completes otherwise.
static int ac_run( auto s )
{
        wa_log log;
        auto   op = std::move( s ).connect( wa_recv{ &log } );
        op.start();
        return log.values == 1 && log.calls() == 1 ? log.value : -100;
}

TEST_CASE( "sender_adaptor_closure - an lvalue adaptor or sender is copied, not moved from" )
{
        auto a = ecor::then( ac_add_vec{ { 1 } } );
        auto l = ecor::let_value( ac_just_add_vec{ { { 5 } } } );
        auto c = a | l;
        static_assert(
            std::same_as< decltype( a | l ), decltype( std::move( a ) | std::move( l ) ) > );

        auto s    = ecor::just( std::vector< int >{ 7, 8 } );
        auto size = ecor::then( []( std::vector< int > v ) {
                return static_cast< int >( v.size() );
        } );

        for ( int i = 0; i < 2; ++i ) {
                CHECK( ac_run( ecor::just( 10 ) | a ) == 11 );
                CHECK( ac_run( a( ecor::just( 10 ) ) ) == 11 );
                CHECK( ac_run( ecor::just( 10 ) | l ) == 15 );
                CHECK( ac_run( l( ecor::just( 10 ) ) ) == 15 );
                CHECK( ac_run( ecor::just( 10 ) | c ) == 16 );
                CHECK( ac_run( c( ecor::just( 10 ) ) ) == 16 );
                CHECK( ac_run( s | size ) == 2 );
                CHECK( ac_run( size( s ) ) == 2 );
                CHECK( ac_run( s | ( size | a ) ) == 3 );
        }
}

/// A sender that also derives from the base class of adaptors.
struct ac_both : sender_adaptor_closure< ac_both >
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t( int ) >;

        template < sender S >
        auto operator()( S s ) const
        {
                return s;
        }
};

TEST_CASE( "sender_adaptor_closure - a type that is also a sender is no adaptor" )
{
        using then_t = decltype( ecor::then( ac_add{} ) );
        static_assert( sender< ac_both > );
        static_assert( !ac_pipeable< decltype( ecor::just( 1 ) ), ac_both > );
        static_assert( !ac_pipeable< then_t, ac_both > );
        static_assert( std::same_as<
                       decltype( std::declval< ac_both >() | std::declval< then_t >() ),
                       decltype( ecor::then( ac_both{}, ac_add{} ) ) > );
}

/// Takes a sender of an `int` only.
struct ac_int_only : sender_adaptor_closure< ac_int_only >
{
        template < sender S >
                requires std::same_as< S, decltype( ecor::just( 1 ) ) >
        auto operator()( S s ) const
        {
                return s;
        }
};

TEST_CASE( "sender_adaptor_closure - a sender that an adaptor rejects fails a constraint" )
{
        using int_t    = decltype( ecor::just( 1 ) );
        using long_t   = decltype( ecor::just( 1L ) );
        using before_t = decltype( ac_int_only{} | ecor::unstoppable );
        using after_t  = decltype( ecor::unstoppable | ac_int_only{} );

        static_assert( ac_pipeable< int_t, ac_int_only > );
        static_assert( !ac_pipeable< long_t, ac_int_only > );
        static_assert( ac_pipeable< int_t, before_t > );
        static_assert( !ac_pipeable< long_t, before_t > );
        static_assert( !ac_pipeable< int_t, after_t > );
        static_assert( !std::invocable< before_t&, long_t > );
}

inline constexpr auto ac_recover = ecor::then( ac_add{ 1 } ) | ecor::let_error( []( int& e ) {
                                           return ecor::just( -e );
                                   } ) |
                                   ecor::unstoppable;

TEST_CASE( "sender_adaptor_closure - a combined adaptor can be a constant" )
{
        CHECK( ac_run( ecor::just( 10 ) | ac_recover ) == 11 );
        CHECK( ac_run( ecor::just_error( 3 ) | ac_recover ) == -3 );
}

TEST_CASE( "sender_adaptor_closure - a move-only function moves through" )
{
        wa_log log;
        auto   c = ecor::then( [p = std::make_unique< int >( 5 )]( int v ) {
                         return v + *p;
                   } ) |
                   ac_twice{};
        static_assert( !std::copy_constructible< decltype( c ) > );

        auto op = ( ecor::just( 1 ) | std::move( c ) ).connect( wa_recv{ &log } );
        op.start();
        CHECK( log.value == 12 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "then - basic operations" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        SUBCASE( "value transformation" )
        {
                ll_source< unit, set_value_t( int ) > src;
                bool                                  called = false;
                int                                   result = -1;

                auto op = ( src.schedule() | then( []( int v ) {
                                    return v * 2;
                            } ) )
                              .connect( then_int_recv{ &called, &result } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_value( 21 );
                } );
                CHECK( called );
                CHECK( result == 42 );
        }

        SUBCASE( "type change" )
        {
                ll_source< unit, set_value_t( int ) > src;
                bool                                  called = false;
                std::string                           result;

                auto op = ( src.schedule() | then( []( int v ) {
                                    return std::to_string( v );
                            } ) )
                              .connect( then_string_recv{ &called, &result } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_value( 7 );
                } );
                CHECK( called );
                CHECK( result == "7" );
        }

        SUBCASE( "void return becomes set_value()" )
        {
                ll_source< unit, set_value_t( int ) > src;
                bool                                  called = false;

                auto op =
                    ( src.schedule() | then( []( int ) {} ) ).connect( then_void_recv{ &called } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_value( 99 );
                } );
                CHECK( called );
        }

        SUBCASE( "error pass-through" )
        {
                ll_source< unit, set_error_t( int ) > src;
                bool                                  called = false;
                int                                   err    = -1;

                auto op = ( src.schedule() | then( []( auto v ) {
                                    return v;
                            } ) )
                              .connect( then_error_recv{ &called, &err } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_error( 77 );
                } );
                CHECK( called );
                CHECK( err == 77 );
        }

        SUBCASE( "stopped pass-through" )
        {
                ll_source< unit, set_stopped_t() > src;
                bool                               called = false;

                auto op = ( src.schedule() | then( []( auto v ) {
                                    return v;
                            } ) )
                              .connect( then_stopped_recv{ &called } );
                op.start();

                broadcast( src, []( auto& e ) {
                        e.set_stopped();
                } );
                CHECK( called );
        }

        SUBCASE( "signature check" )
        {
                using src_t = ll_source< unit, set_value_t( int ) >;
                using then_sender_t =
                    decltype( std::declval< src_t >().schedule() | then( []( int v ) {
                                      return v * 2;
                              } ) );
                using sigs = decltype( std::declval< then_sender_t >().get_completion_signatures(
                    std::declval< ecor::empty_env >() ) );

                static_assert( std::same_as< sigs, completion_signatures< set_value_t( int ) > > );
        }
}

namespace
{
        struct unstoppable_probe_tag
        {
        };

        struct unstoppable_env
        {
                inplace_stop_token token;

                [[nodiscard]] inplace_stop_token query( get_stop_token_t /*tag*/ ) const noexcept
                {
                        return token;
                }

                [[nodiscard]] int query( unstoppable_probe_tag /*tag*/ ) const noexcept
                {
                        return 7;
                }
        };

        struct unstoppable_recv
        {
                using receiver_concept = receiver_t;

                inplace_stop_token          token;
                std::vector< std::string >* log;

                void set_value() noexcept
                {
                        log->push_back( "value" );
                }
                void set_value( int v ) noexcept
                {
                        log->push_back( "value:" + std::to_string( v ) );
                }
                void set_error( int e ) noexcept
                {
                        log->push_back( "error:" + std::to_string( e ) );
                }
                void set_error( auto&& ) noexcept
                {
                        log->push_back( "error" );
                }
                void set_stopped() noexcept
                {
                        log->push_back( "stopped" );
                }

                [[nodiscard]] unstoppable_env get_env() const noexcept
                {
                        return { token };
                }
        };

        struct env_probe
        {
                bool* stop_possible;
                int*  answer;
        };

        /// Completes at once, recording what the environment it was connected with answers.
        struct env_probe_sender
        {
                using sender_concept        = sender_t;
                using completion_signatures = ecor::completion_signatures< set_value_t() >;

                env_probe probe;

                template < typename R >
                struct op
                {
                        using operation_state_concept = operation_state_t;

                        R         r;
                        env_probe probe;

                        void start() noexcept
                        {
                                auto const env       = ecor::get_env( r );
                                *probe.stop_possible = get_stop_token( env ).stop_possible();
                                *probe.answer        = env.query( unstoppable_probe_tag{} );
                                r.set_value();
                        }
                };

                template < typename R >
                op< R > connect( R r ) &&
                {
                        return { std::move( r ), probe };
                }
        };

        using unstoppable_ints =
            ll_source< unit, set_value_t( int ), set_stopped_t(), get_stopped_t() >;
}  // namespace

static ecor::task< int > us_take_one( task_ctx&, unstoppable_ints& src )
{
        co_return co_await src.schedule();
}

static ecor::task< void >
us_take_unstoppably( task_ctx& ctx, unstoppable_ints& src, std::vector< std::string >& log )
{
        int const v = co_await ( us_take_one( ctx, src ) | unstoppable );
        log.push_back( "took:" + std::to_string( v ) );
}

static ecor::task< void >
us_take_stoppably( task_ctx& ctx, unstoppable_ints& src, std::vector< std::string >& log )
{
        int const v = co_await us_take_one( ctx, src );
        log.push_back( "took:" + std::to_string( v ) );
}

TEST_CASE( "unstoppable - the wrapped sender sees a token that cannot stop and every other query" )
{
        inplace_stop_source stop;
        stop.request_stop();
        std::vector< std::string > log;
        bool                       stop_possible = true;
        int                        answer        = 0;

        auto op = ( env_probe_sender{ { &stop_possible, &answer } } | unstoppable )
                      .connect( unstoppable_recv{ stop.get_token(), &log } );
        op.start();

        CHECK_FALSE( stop_possible );
        CHECK( answer == 7 );
        CHECK( log == std::vector< std::string >{ "value" } );
}

TEST_CASE( "unstoppable - a task's stop does not end a task it awaits unstoppably" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        unstoppable_ints           src;
        std::vector< std::string > log;
        inplace_stop_source        stop;

        auto op = us_take_unstoppably( ctx, src, log )
                      .connect( unstoppable_recv{ stop.get_token(), &log } );
        op.start();
        while ( ctx.core.run_once() ) {
        }

        stop.request_stop();
        CHECK( src.drain_stopped() == 0 );
        while ( ctx.core.run_once() ) {
        }
        CHECK( log.empty() );

        auto* e = src.query_next();
        REQUIRE( e != nullptr );
        e->set_value( 3 );
        while ( ctx.core.run_once() ) {
        }
        CHECK( log == std::vector< std::string >{ "took:3", "value" } );
}

TEST_CASE( "unstoppable - without it the same stop ends the awaited task and its awaiter" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        unstoppable_ints           src;
        std::vector< std::string > log;
        inplace_stop_source        stop;

        auto op = us_take_stoppably( ctx, src, log )
                      .connect( unstoppable_recv{ stop.get_token(), &log } );
        op.start();
        while ( ctx.core.run_once() ) {
        }

        stop.request_stop();
        CHECK( src.drain_stopped() == 1 );
        while ( ctx.core.run_once() ) {
        }
        CHECK( log == std::vector< std::string >{ "stopped" } );
}

TEST_CASE( "unstoppable - the wrapped sender's completions pass through" )
{
        ll_source< unit, set_value_t( int ), set_error_t( int ), set_stopped_t() > src;
        inplace_stop_source                                                        stop;
        std::vector< std::string >                                                 log;

        auto valued =
            unstoppable( src.schedule() ).connect( unstoppable_recv{ stop.get_token(), &log } );
        auto failed =
            unstoppable( src.schedule() ).connect( unstoppable_recv{ stop.get_token(), &log } );
        auto stopped =
            unstoppable( src.schedule() ).connect( unstoppable_recv{ stop.get_token(), &log } );
        valued.start();
        failed.start();
        stopped.start();

        src.query_next()->set_value( 3 );
        src.query_next()->set_error( 4 );
        src.query_next()->set_stopped();

        CHECK( log == std::vector< std::string >{ "value:3", "error:4", "stopped" } );
}

TEST_CASE( "unstoppable - pipe and call build one sender that adds nothing to what it wraps" )
{
        using src_t     = ll_source< unit, set_value_t( int ) >;
        using inner_t   = decltype( std::declval< src_t& >().schedule() );
        using wrapped_t = decltype( std::declval< src_t& >().schedule() | unstoppable );

        static_assert(
            std::same_as< wrapped_t, decltype( unstoppable( std::declval< inner_t >() ) ) > );
        static_assert( std::same_as<
                       _sender_completions_t< wrapped_t, empty_env >,
                       completion_signatures< set_value_t( int ) > > );
        static_assert( sizeof( wrapped_t ) == sizeof( inner_t ) );
        static_assert(
            sizeof( connect_type< wrapped_t, _dummy_receiver > ) ==
            sizeof( connect_type< inner_t, _dummy_receiver > ) );
}

// ─── task_holder test helpers ─────────────────────────────────────────────────

namespace
{
        /// Receiver for the sender returned by task_holder::stop(). Records when the loop has
        /// exited.
        struct th_done_recv
        {
                using receiver_concept = ecor::receiver_t;
                bool* done;
                void  set_value() noexcept
                {
                        *done = true;
                }
                void set_error( auto&& ) noexcept
                {
                        FAIL( "unexpected error from stop() sender" );
                }
                void set_stopped() noexcept
                {
                        FAIL( "unexpected stopped from stop() sender" );
                }
        };
}  // namespace

/// Waits for a void trigger, increments a counter, then completes with set_value.
static ecor::task< void >
th_count_task( task_ctx& ctx, ll_source< unit, set_value_t() >& trig, int& count )
{
        co_await trig.schedule();
        ++count;
        co_return;
}

/// Waits for a void trigger, increments a counter, then completes with set_error.
static ecor::task< void >
th_error_task( task_ctx& ctx, ll_source< unit, set_value_t() >& trig, int& count )
{
        co_await trig.schedule();
        ++count;
        co_yield with_error( task_error::task_unfinished );
}

/// Waits for a void trigger, then throws — causes set_error(task_unhandled_exception).
static ecor::task< void >
th_throwing_task( task_ctx&, ll_source< unit, set_value_t() >& trig, int& count )
{
        co_await trig.schedule();
        ++count;
        throw std::runtime_error( "intentional" );
        co_return;
}

/// Suspends until the holder's stop token is signalled, then co_returns (set_value).
static ecor::task< void > th_stop_aware_task( task_ctx& )
{
        co_await wait_until_stopped;
        co_return;
}

/// Waits on a source that can deliver set_value or set_stopped. Increments counter on set_value.
static ecor::task< void > th_cancel_task(
    task_ctx&,
    ll_source< unit, set_value_t(), set_stopped_t() >& cancel_src,
    int&                                               count )
{
        co_await cancel_src.schedule();
        ++count;
        co_return;
}

/// Immediately sets flag to true and returns — used to detect whether the factory was called.
static ecor::task< void > th_flag_task( task_ctx&, bool& flag )
{
        flag = true;
        co_return;
}

TEST_CASE( "task_holder - basic operations" )
{
        SUBCASE( "restarts on set_value" )
        {
                nd_mem                           mem;
                task_ctx                         ctx{ mem };
                ll_source< unit, set_value_t() > trig;
                int                              count = 0;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_count_task( c, trig, count );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;  // task suspended at co_await trig

                CHECK( count == 0 );

                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 1 );

                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 2 );

                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 3 );

                // tear-down: stop wins on the next set_value
                bool done = false;
                auto d    = h.stop().connect( th_done_recv{ &done } );
                d.start();
                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                REQUIRE( done );
        }

        SUBCASE( "restarts on set_error" )
        {
                nd_mem                           mem;
                task_ctx                         ctx{ mem };
                ll_source< unit, set_value_t() > trig;
                int                              count = 0;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_error_task( c, trig, count );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;

                CHECK( count == 0 );

                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 1 );

                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 2 );

                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 3 );

                // tear-down
                bool done = false;
                auto d    = h.stop().connect( th_done_recv{ &done } );
                d.start();
                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                REQUIRE( done );
        }

        SUBCASE( "stop exits before first task run" )
        {
                // stop() is called after start() but before the first task_core tick —
                // the factory must never be called and the done sender must fire on the
                // first run_once().
                nd_mem   mem;
                task_ctx ctx{ mem };
                bool     factory_called = false;
                bool     done           = false;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_flag_task( c, factory_called );
                              } };

                h.start();
                auto d = h.stop().connect( th_done_recv{ &done } );
                d.start();

                while ( ctx.core.run_once() )
                        ;

                CHECK( done );
                CHECK( !factory_called );
        }

        SUBCASE( "stop via stop token (wait_until_stopped)" )
        {
                // Task co_awaits wait_until_stopped. stop() fires the holder's stop source,
                // the stop callback wakes the task, which co_returns (set_value),
                // and the holder sees stop_requested → exits the loop.
                nd_mem   mem;
                task_ctx ctx{ mem };
                bool     done = false;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_stop_aware_task( c );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;  // task suspended at wait_until_stopped

                auto d = h.stop().connect( th_done_recv{ &done } );
                d.start();
                // request_stop() fires the stop callback synchronously,
                // rescheduling the task — run_once() drives it to completion.
                while ( ctx.core.run_once() )
                        ;

                CHECK( done );
        }

        SUBCASE( "stop wins on next set_value" )
        {
                // stop() is called while the task is waiting. The task then completes with
                // set_value. Because stop was requested, the holder exits instead of restarting.
                nd_mem                           mem;
                task_ctx                         ctx{ mem };
                ll_source< unit, set_value_t() > trig;
                int                              count = 0;
                bool                             done  = false;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_count_task( c, trig, count );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;

                auto d = h.stop().connect( th_done_recv{ &done } );
                d.start();

                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;

                CHECK( done );
                CHECK( count == 1 );

                // no further restarts: another trigger does nothing
                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 1 );
        }

        SUBCASE( "stop wins on next set_error" )
        {
                // Same as above but task exits via set_error.
                nd_mem                           mem;
                task_ctx                         ctx{ mem };
                ll_source< unit, set_value_t() > trig;
                int                              count = 0;
                bool                             done  = false;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_error_task( c, trig, count );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;

                auto d = h.stop().connect( th_done_recv{ &done } );
                d.start();

                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;

                CHECK( done );
                CHECK( count == 1 );
        }

        SUBCASE( "set_stopped from inner sender causes restart (no stop())" )
        {
                // The inner source fires set_stopped, propagating set_stopped to the holder's
                // _recv. Because stop() has NOT been called, the holder restarts the task
                // rather than exiting.
                nd_mem                                            mem;
                task_ctx                                          ctx{ mem };
                ll_source< unit, set_value_t(), set_stopped_t() > cancel_src;
                int                                               count = 0;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_cancel_task( c, cancel_src, count );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;  // task suspended at co_await cancel_src

                broadcast( cancel_src, []( auto& e ) {
                        e.set_stopped();
                } );  // propagates set_stopped → reschedule holder
                while ( ctx.core.run_once() )
                        ;  // holder restarts; new task suspended at co_await

                // ++count was NOT reached (set_stopped fired before co_await returned)
                CHECK( count == 0 );

                // new task is running; deliver set_value → task completes → restart again
                broadcast( cancel_src, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 1 );

                // tear-down
                bool done = false;
                auto d    = h.stop().connect( th_done_recv{ &done } );
                d.start();
                broadcast( cancel_src, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                REQUIRE( done );
        }

        SUBCASE( "stop exits on set_stopped propagation from inner sender" )
        {
                // stop() is called, then the inner source fires set_stopped. The holder's
                // _recv.set_stopped() reschedules the holder, and resume() sees stop_requested
                // → exits the loop and fires the done sender.
                nd_mem                                            mem;
                task_ctx                                          ctx{ mem };
                ll_source< unit, set_value_t(), set_stopped_t() > cancel_src;
                int                                               count = 0;
                bool                                              done  = false;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_cancel_task( c, cancel_src, count );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;

                auto d = h.stop().connect( th_done_recv{ &done } );
                d.start();

                broadcast( cancel_src, []( auto& e ) {
                        e.set_stopped();
                } );
                while ( ctx.core.run_once() )
                        ;

                CHECK( done );
                CHECK( count == 0 );  // set_stopped fired before ++count
        }

        SUBCASE( "restarts after unhandled exception" )
        {
                // A task that throws completes with task_error::task_unhandled_exception, which
                // reaches _recv::set_error and reschedules the holder — verifying that an
                // exception is treated as an error and the holder restarts transparently.
                nd_mem                           mem;
                task_ctx                         ctx{ mem };
                ll_source< unit, set_value_t() > trig;
                int                              count = 0;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      return th_throwing_task( c, trig, count );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;

                CHECK( count == 0 );

                // first run: task throws → set_error → restart
                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                CHECK( count == 1 );

                // second run: task throws again → restarted again
                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                ;
                CHECK( count == 2 );

                // tear-down
                bool done = false;
                auto d    = h.stop().connect( th_done_recv{ &done } );
                d.start();
                broadcast( trig, []( auto& e ) {
                        e.set_value();
                } );
                while ( ctx.core.run_once() )
                        ;
                REQUIRE( done );
        }

        SUBCASE( "context forwarded to factory on every restart" )
        {
                // The factory must receive a reference to the exact ctx object passed to the
                // constructor, on every invocation.
                nd_mem    mem;
                task_ctx  ctx{ mem };
                task_ctx* received = nullptr;
                int       calls    = 0;

                task_holder h{ ctx, [&]( task_ctx& c ) {
                                      received = &c;
                                      ++calls;
                                      return th_stop_aware_task( c );
                              } };
                h.start();
                while ( ctx.core.run_once() )
                        ;  // factory called once; task suspended

                CHECK( received == &ctx );
                CHECK( calls == 1 );

                // tear-down via stop token
                bool done = false;
                auto d    = h.stop().connect( th_done_recv{ &done } );
                d.start();
                while ( ctx.core.run_once() )
                        ;
                REQUIRE( done );
        }
}

TEST_CASE( "task_holder - a stop() sender started after the holder stopped completes" )
{
        nd_mem      mem;
        task_ctx    ctx{ mem };
        task_holder h{ ctx, &th_stop_aware_task };
        h.start();
        ctx.core.run_n( 4 );

        bool first = false, late = false, again = false;
        auto late_op  = h.stop().connect( th_done_recv{ &late } );
        auto first_op = h.stop().connect( th_done_recv{ &first } );
        first_op.start();
        ctx.core.run_n( 4 );
        CHECK( first );
        CHECK( !late );

        late_op.start();
        ctx.core.run_n( 4 );
        CHECK( late );

        auto again_op = h.stop().connect( th_done_recv{ &again } );
        again_op.start();
        ctx.core.run_n( 4 );
        CHECK( again );
        CHECK( !ctx.core.run_once() );
        CHECK( mem.live == 0 );
}

TEST_CASE( "task_holder - stop() completes on a holder that was never started" )
{
        nd_mem      mem;
        task_ctx    ctx{ mem };
        bool        called = false, done = false;
        task_holder h{ ctx, [&]( task_ctx& c ) {
                              return th_flag_task( c, called );
                      } };

        auto op = h.stop().connect( th_done_recv{ &done } );
        op.start();
        ctx.core.run_n( 4 );
        CHECK( done );
        CHECK( !called );
}

TEST_CASE( "task_holder - a stop() sender started while the task still runs waits for it" )
{
        nd_mem                           mem;
        task_ctx                         ctx{ mem };
        ll_source< unit, set_value_t() > trig;
        int                              count = 0;
        bool                             done  = false;
        task_holder                      h{ ctx, [&]( task_ctx& c ) {
                              return th_count_task( c, trig, count );
                                           } };
        h.start();
        ctx.core.run_n( 4 );

        auto op = h.stop().connect( th_done_recv{ &done } );
        op.start();
        ctx.core.run_n( 4 );
        CHECK( !done );
        CHECK( !trig.empty() );

        broadcast( trig, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 4 );
        CHECK( done );
        CHECK( count == 1 );
}

TEST_CASE( "task_holder - a stop() sender started by the factory waits for the task it makes" )
{
        nd_mem                           mem;
        task_ctx                         ctx{ mem };
        ll_source< unit, set_value_t() > trig;
        std::vector< std::string >       log;
        op_slot                          slot;
        int                              count = 0;

        std::function< void() > stop;
        task_holder             h{ ctx, [&]( task_ctx& c ) {
                              stop();
                              return th_count_task( c, trig, count );
                                  } };
        stop = [&] {
                slot.emplace_from( [&] {
                            return h.stop().connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
        };
        h.start();
        ctx.core.run_n( 8 );
        CHECK( log.empty() );
        CHECK( !trig.empty() );

        broadcast( trig, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 4 );
        CHECK( count == 1 );
        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "task_holder - a receiver of stop() may destroy the operation state" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        std::vector< std::string > log;
        task_holder                h{ ctx, &th_stop_aware_task };
        h.start();
        ctx.core.run_n( 4 );

        for ( int i = 0; i < 2; ++i ) {
                op_slot slot;
                slot.emplace_from( [&] {
                            return h.stop().connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                ctx.core.run_n( 4 );
                CHECK( slot.untouched() );
        }
        CHECK( log == std::vector< std::string >{ "value", "value" } );
}

namespace
{
        /// A factory with state of its own. Each call reports its ordinal through `made`, so a
        /// holder that calls the instance it stores shows 1, 2, 3, ... and a copy made per call
        /// would show 1 every time.
        struct th_counting_factory
        {
                ll_source< unit, set_value_t() >* trig;
                int*                              count;
                int*                              made;
                int                               calls = 0;

                ecor::task< void > operator()( task_ctx& c )
                {
                        *made = ++calls;
                        return th_count_task( c, *trig, *count );
                }
        };
}  // namespace

TEST_CASE( "task_holder - stateful functor factory" )
{
        nd_mem                           mem;
        task_ctx                         ctx{ mem };
        ll_source< unit, set_value_t() > trig;
        int                              count_a = 0, count_b = 0;
        int                              made_a = 0, made_b = 0;

        // Two holders of one type whose factories differ only in state.
        task_holder a{ ctx, th_counting_factory{ &trig, &count_a, &made_a } };
        task_holder b{ ctx, th_counting_factory{ &trig, &count_b, &made_b } };
        static_assert( std::is_same_v< decltype( a ), decltype( b ) > );
        a.start();
        b.start();
        while ( ctx.core.run_once() )
                ;  // both factories called once; tasks suspended at co_await trig
        CHECK( made_a == 1 );
        CHECK( made_b == 1 );
        CHECK( count_a == 0 );
        CHECK( count_b == 0 );

        broadcast( trig, []( auto& e ) {
                e.set_value();
        } );
        while ( ctx.core.run_once() )
                ;
        CHECK( count_a == 1 );
        CHECK( count_b == 1 );
        CHECK( made_a == 2 );
        CHECK( made_b == 2 );

        // Stop `a` through the configuration base; `b` keeps restarting.
        _task_holder_base<>& base_a = a;
        bool                 done_a = false;
        auto                 d_a    = base_a.stop().connect( th_done_recv{ &done_a } );
        d_a.start();
        broadcast( trig, []( auto& e ) {
                e.set_value();
        } );
        while ( ctx.core.run_once() )
                ;
        REQUIRE( done_a );
        CHECK( count_a == 2 );
        CHECK( made_a == 2 );
        CHECK( count_b == 2 );
        CHECK( made_b == 3 );

        broadcast( trig, []( auto& e ) {
                e.set_value();
        } );
        while ( ctx.core.run_once() )
                ;
        CHECK( count_a == 2 );
        CHECK( count_b == 3 );
        CHECK( made_b == 4 );

        // tear-down of `b`
        bool done_b = false;
        auto d_b    = b.stop().connect( th_done_recv{ &done_b } );
        d_b.start();
        broadcast( trig, []( auto& e ) {
                e.set_value();
        } );
        while ( ctx.core.run_once() )
                ;
        REQUIRE( done_b );
}

// -------------------------------------------------------------------------------
// ecor::wait_until_stopped tests

TEST_CASE_TEMPLATE(
    "task_holder - restarts a chain of two tasks with any configuration",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg,
    _debug_shared_suspend_cfg,
    _owning_debug_shared_suspend_cfg )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        dp_source_t       src;
        _captured_promise parent, child;
        auto              factory = [&]( task_ctx& c ) {
                return dp_parent< CFG, CFG >( c, src, parent, child );
        };
        task_holder< CFG, task_ctx, decltype( factory ) > h{ ctx, factory };
        auto const                                        linked_to_parent = [&] {
                if constexpr ( _task_cfg_debug_parent< CFG > )
                        return child.link->_debug_parent == parent.link;
                else
                        return child.link == nullptr;
        };

        h.start();
        ctx.core.run_once();
        ctx.core.run_once();
        ctx.core.run_once();
        CHECK( !src.empty() );
        CHECK( linked_to_parent() );

        broadcast( src, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_once();
        ctx.core.run_once();
        ctx.core.run_once();
        ctx.core.run_once();
        ctx.core.run_once();
        CHECK( !src.empty() );
        CHECK( linked_to_parent() );

        bool done = false;
        auto d    = h.stop().connect( th_done_recv{ &done } );
        d.start();
        broadcast( src, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_once();
        ctx.core.run_once();
        ctx.core.run_once();
        CHECK( done );
        CHECK( !ctx.core.run_once() );
}

TEST_CASE( "wait_until_stopped - a receiver completed in start() may destroy the operation state" )
{
        inplace_stop_source src;
        src.request_stop();

        std::vector< std::string > log;
        op_slot                    slot;
        auto&                      op = slot.emplace_from( [&] {
                return wait_until_stopped.connect(
                    self_destroying_recv{ &log, &slot, src.get_token() } );
        } );
        op.start();

        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
}

TEST_CASE(
    "wait_until_stopped - a receiver completed by a later stop may destroy the operation state" )
{
        inplace_stop_source        src;
        std::vector< std::string > log;
        op_slot                    slot;
        auto&                      op = slot.emplace_from( [&] {
                return wait_until_stopped.connect(
                    self_destroying_recv{ &log, &slot, src.get_token() } );
        } );
        op.start();
        CHECK( log.empty() );

        src.request_stop();

        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
}

// -------------------------------------------------------------------------------
// ecor::suspend tests

static task< void > suspend_ordering_task_a( task_ctx&, bool& b_ran, bool& a_done )
{
        co_await suspend;
        // B should have run while we were suspended
        a_done = b_ran;
}

static task< void > suspend_ordering_task_b( task_ctx&, bool& b_ran )
{
        b_ran = true;
        co_return;
}

static task< void > suspend_single_task( task_ctx&, bool& done )
{
        co_await suspend;
        done = true;
}

static task< void > suspend_stop_task( task_ctx&, bool& body_reached_after_suspend )
{
        co_await suspend;
        // If we reach here, stop was not observed at suspension time
        body_reached_after_suspend = true;
}

struct _stoppable_receiver
{
        using receiver_concept = ecor::receiver_t;

        bool*                stopped;
        inplace_stop_source* src;

        void set_value() noexcept
        {
        }
        void set_error( task_error ) noexcept
        {
        }
        void set_stopped() noexcept
        {
                *stopped = true;
        }

        struct env_t
        {
                inplace_stop_token token;
                inplace_stop_token query( get_stop_token_t ) const noexcept
                {
                        return token;
                }
        };

        [[nodiscard]] env_t get_env() const noexcept
        {
                return env_t{ src->get_token() };
        }
};

TEST_CASE( "suspend - basic ordering" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        bool     b_ran  = false;
        bool     a_done = false;

        auto ha = suspend_ordering_task_a( ctx, b_ran, a_done ).connect( _dummy_receiver{} );
        auto hb = suspend_ordering_task_b( ctx, b_ran ).connect( _dummy_receiver{} );
        ha.start();
        hb.start();

        ctx.core.run_once();  // A runs to co_await suspend, rescheduled; queue: [B, A]
        ctx.core.run_once();  // B runs, sets b_ran = true, completes; queue: [A]
        ctx.core.run_once();  // A resumes, sets a_done = b_ran, completes

        CHECK( b_ran );
        CHECK( a_done );
}

TEST_CASE( "suspend - single task makes progress" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        bool     done = false;

        auto h = suspend_single_task( ctx, done ).connect( _dummy_receiver{} );
        h.start();

        ctx.core.run_once();  // task runs to co_await suspend, rescheduled
        CHECK( !done );

        ctx.core.run_once();  // task resumes, sets done = true, completes
        CHECK( done );
}

TEST_CASE( "suspend - stop requested before suspension fires set_stopped" )
{
        nd_mem              mem;
        task_ctx            ctx{ mem };
        bool                stopped      = false;
        bool                body_reached = false;
        inplace_stop_source stop_src;

        auto h = suspend_stop_task( ctx, body_reached )
                     .connect( _stoppable_receiver{ &stopped, &stop_src } );
        h.start();

        stop_src.request_stop();

        ctx.core.run_once();  // task runs to co_await suspend → stop observed → set_stopped

        CHECK( stopped );
        CHECK_FALSE( body_reached );
}

// schedule() on a task_core

/// Counts completions; it cannot be stopped.
struct sched_recv
{
        using receiver_concept = receiver_t;

        int* values;

        void set_value() noexcept
        {
                ++*values;
        }
};

struct sched_stop_recv
{
        using receiver_concept = receiver_t;

        int*               values;
        int*               stops;
        inplace_stop_token token;

        void set_value() noexcept
        {
                ++*values;
        }

        void set_stopped() noexcept
        {
                ++*stops;
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { token };
        }
};

struct sched_not_comparable
{
        using scheduler_concept = scheduler_tag;

        [[nodiscard]] static auto schedule() noexcept
        {
                return just();
        }

        [[nodiscard]] static forward_progress_guarantee
        query( get_forward_progress_guarantee_t /*tag*/ ) noexcept
        {
                return forward_progress_guarantee::parallel;
        }
};

TEST_CASE( "scheduler - task_core_scheduler is one, equal to those of the same core" )
{
        static_assert( scheduler< task_core_scheduler > );
        static_assert( scheduler< task_core_scheduler const& > );
        static_assert( !scheduler< sched_not_comparable > );
        static_assert( !scheduler< task_core > );
        static_assert( !scheduler< int > );

        task_core a;
        task_core b;

        CHECK( a.sched() == a.sched() );
        CHECK( a.sched() != b.sched() );
        CHECK(
            get_forward_progress_guarantee( a.sched() ) ==
            forward_progress_guarantee::weakly_parallel );
}

TEST_CASE( "schedule - can stop only where the receiver can be stopped" )
{
        using sender_t = decltype( ecor::schedule( std::declval< task_core_scheduler >() ) );

        static_assert( std::same_as<
                       _sender_completions_t< sender_t, empty_env >,
                       completion_signatures< set_value_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t< sender_t, stop_token_env< inplace_stop_token > >,
                       completion_signatures< set_value_t(), set_stopped_t() > > );
}

TEST_CASE( "schedule - completes once, inside a later run_once()" )
{
        task_core core;
        int       values = 0;

        auto op = ecor::schedule( core.sched() ).connect( sched_recv{ &values } );
        CHECK( core.idle() );

        op.start();
        CHECK( values == 0 );
        CHECK( !core.idle() );

        CHECK( core.run_once() );
        CHECK( values == 1 );
        CHECK( !core.run_once() );
        CHECK( values == 1 );
}

TEST_CASE( "schedule - operations complete in the order they were started" )
{
        task_core core;
        int       first  = 0;
        int       second = 0;

        auto op2 = ecor::schedule( core.sched() ).connect( sched_recv{ &second } );
        auto op1 = ecor::schedule( core.sched() ).connect( sched_recv{ &first } );
        op1.start();
        op2.start();

        CHECK( core.run_once() );
        CHECK( first == 1 );
        CHECK( second == 0 );

        CHECK( core.run_once() );
        CHECK( second == 1 );
}

TEST_CASE( "schedule - a stop requested before its turn completes it stopped" )
{
        task_core           core;
        inplace_stop_source stop;
        int                 values = 0;
        int                 stops  = 0;

        auto op = ecor::schedule( core.sched() )
                      .connect( sched_stop_recv{ &values, &stops, stop.get_token() } );

        SUBCASE( "after start" )
        {
                op.start();
                stop.request_stop();
        }
        SUBCASE( "before start" )
        {
                stop.request_stop();
                op.start();
        }
        CHECK( stops == 0 );

        CHECK( core.run_once() );
        CHECK( stops == 1 );
        CHECK( values == 0 );
        CHECK( !core.run_once() );
}

TEST_CASE( "schedule - an operation destroyed while it waits never completes" )
{
        task_core core;
        int       values = 0;

        {
                auto op = ecor::schedule( core.sched() ).connect( sched_recv{ &values } );
                op.start();
        }

        CHECK( core.idle() );
        CHECK( !core.run_once() );
        CHECK( values == 0 );
}

TEST_CASE( "schedule - the receiver may destroy the operation in its completion" )
{
        task_core                  core;
        inplace_stop_source        stop;
        op_slot                    slot;
        std::vector< std::string > log;

        auto& op = slot.emplace_from( [&] {
                return ecor::schedule( core.sched() )
                    .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
        } );
        op.start();

        SUBCASE( "value" )
        {
                CHECK( core.run_once() );
                CHECK( log == std::vector< std::string >{ "value" } );
        }
        SUBCASE( "stopped" )
        {
                stop.request_stop();
                CHECK( core.run_once() );
                CHECK( log == std::vector< std::string >{ "stopped" } );
        }
        CHECK( slot.untouched() );
}

static task< void > sched_task( task_ctx& ctx, std::vector< int >& log )
{
        log.push_back( 1 );
        co_await ecor::schedule( ctx.core.sched() );
        log.push_back( 2 );
}

TEST_CASE( "schedule - awaited in a task" )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        std::vector< int > log;

        auto op = sched_task( ctx, log ).connect( _dummy_receiver{} );
        op.start();

        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< int >{ 1 } );
        CHECK( ctx.core.run_once() );  // the schedule operation completes
        CHECK( log == std::vector< int >{ 1 } );
        CHECK( ctx.core.run_once() );  // the task resumes
        CHECK( log == std::vector< int >{ 1, 2 } );
}

// -----------------------------------------------------------------------
// read_env and the scheduler queries

/// Keeps the scheduler it receives; its environment answers the three scheduler queries, each with
/// another core.
struct re_recv
{
        using receiver_concept = receiver_t;

        struct env_t
        {
                task_core* cores;

                [[nodiscard]] task_core_scheduler query( get_scheduler_t /*tag*/ ) const noexcept
                {
                        return cores[0].sched();
                }

                [[nodiscard]] task_core_scheduler
                query( get_start_scheduler_t /*tag*/ ) const noexcept
                {
                        return cores[1].sched();
                }

                [[nodiscard]] task_core_scheduler
                query( get_delegation_scheduler_t /*tag*/ ) const noexcept
                {
                        return cores[2].sched();
                }
        };

        task_core*                            cores;
        std::optional< task_core_scheduler >* result;

        void set_value( task_core_scheduler sch ) noexcept
        {
                *result = sch;
        }

        [[nodiscard]] env_t get_env() const noexcept
        {
                return { cores };
        }
};

TEST_CASE( "scheduler queries - callable only on an environment that answers them" )
{
        using task_env_t =
            env_type< _promise_core_of< task_default_cfg, completion_signatures<> > >;

        static_assert( std::invocable< get_scheduler_t, task_env_t > );
        static_assert( std::invocable< get_start_scheduler_t, task_env_t > );
        static_assert( std::invocable< get_delegation_scheduler_t, task_env_t > );
        static_assert( !std::invocable< get_scheduler_t, empty_env > );
        static_assert( !std::invocable< get_start_scheduler_t, empty_env > );
        static_assert( !std::invocable< get_delegation_scheduler_t, empty_env > );
        static_assert( !std::invocable< get_scheduler_t, stop_token_env< inplace_stop_token > > );
}

TEST_CASE( "read_env - completes with what the query returns" )
{
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::read_env( ecor::get_stop_token ) ),
                           empty_env >,
                       completion_signatures< set_value_t( never_stop_token ) > > );
        static_assert( std::same_as<
                       _sender_completions_t<
                           decltype( ecor::read_env( ecor::get_scheduler ) ),
                           re_recv::env_t >,
                       completion_signatures< set_value_t( task_core_scheduler ) > > );
}

TEST_CASE( "read_env - reads the environment of its receiver inside start()" )
{
        task_core                            cores[3];
        std::optional< task_core_scheduler > result;
        re_recv const                        recv{ cores, &result };

        auto sch   = ecor::read_env( ecor::get_scheduler ).connect( recv );
        auto start = ecor::read_env( ecor::get_start_scheduler ).connect( recv );
        auto deleg = ecor::read_env( ecor::get_delegation_scheduler ).connect( recv );
        CHECK( !result );

        sch.start();
        REQUIRE( result );
        CHECK( *result == cores[0].sched() );
        start.start();
        CHECK( *result == cores[1].sched() );
        deleg.start();
        CHECK( *result == cores[2].sched() );
}

TEST_CASE( "read_env - the receiver may destroy the operation in its completion" )
{
        inplace_stop_source        stop;
        op_slot                    slot;
        std::vector< std::string > log;

        auto& op = slot.emplace_from( [&] {
                return ecor::read_env( ecor::get_stop_token )
                    .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
        } );
        op.start();

        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
}

using re_log = std::vector< std::optional< task_core_scheduler > >;

template < typename CFG >
static task< void, CFG > re_child( task_ctx& /*ctx*/, re_log& log )
{
        log.emplace_back( co_await ecor::read_env( ecor::get_scheduler ) );
}

template < typename CFG >
static task< void, CFG > re_task( task_ctx& /*ctx*/, task_ctx& other, re_log& log, bool& stoppable )
{
        log.emplace_back( co_await ecor::read_env( ecor::get_scheduler ) );
        log.emplace_back( co_await ecor::read_env( ecor::get_start_scheduler ) );
        log.emplace_back( co_await ecor::read_env( ecor::get_delegation_scheduler ) );
        log.emplace_back( co_await ( ecor::read_env( ecor::get_scheduler ) | ecor::unstoppable ) );
        log.emplace_back(
            co_await ecor::when_any(
                ecor::read_env( ecor::get_scheduler ), ecor::read_env( ecor::get_scheduler ) ) );
        stoppable = ( co_await ecor::read_env( ecor::get_stop_token ) ).stop_possible();
        co_await re_child< CFG >( other, log );
}

TEST_CASE_TEMPLATE(
    "read_env - a task names the core it runs on as its scheduler",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem              mem;
        task_ctx            ctx{ mem };
        task_ctx            other{ mem };
        inplace_stop_source stop;
        op_slot             slot;
        re_log              log;
        bool                stoppable = false;

        std::vector< std::string > completions;
        auto&                      op = slot.emplace_from( [&] {
                return re_task< CFG >( ctx, other, log, stoppable )
                    .connect( self_destroying_recv{ &completions, &slot, stop.get_token() } );
        } );
        op.start();

        // The start, then one resumption after each of the first six awaits.
        for ( int i = 0; i < 7; ++i )
                CHECK( ctx.core.run_once() );
        CHECK( stoppable );
        CHECK( log == re_log( 5, ctx.core.sched() ) );
        CHECK( ctx.core.idle() );

        CHECK( other.core.run_once() );
        CHECK( log.size() == 5 );
        CHECK( other.core.run_once() );
        REQUIRE( log.size() == 6 );
        CHECK( log.back() == other.core.sched() );

        CHECK( completions.empty() );
        CHECK( ctx.core.run_once() );
        CHECK( completions == std::vector< std::string >{ "value" } );
}


// -----------------------------------------------------------------------
// continues_on

/// Has no stop token, and counts what it receives.
struct co_recv
{
        using receiver_concept = receiver_t;

        int* values;

        void set_value( auto&&... /*vals*/ ) noexcept
        {
                ++*values;
        }
};

TEST_CASE( "continues_on - each completion waits for its turn on the scheduler" )
{
        task_core   core;
        wa_source_t a;
        wa_log      log;

        auto op = ( a.schedule() | ecor::continues_on( core.sched() ) ).connect( wa_recv{ &log } );
        op.start();
        CHECK( core.idle() );

        SUBCASE( "a value" )
        {
                a.query_next()->set_value( 4 );
                CHECK( log.calls() == 0 );
                CHECK( core.run_once() );
                CHECK( log.values == 1 );
                CHECK( log.value == 4 );
        }
        SUBCASE( "an error of the value's type" )
        {
                a.query_next()->set_error( 5 );
                CHECK( log.calls() == 0 );
                CHECK( core.run_once() );
                CHECK( log.errors == 1 );
                CHECK( log.error == 5 );
        }
        SUBCASE( "a stop" )
        {
                a.query_next()->set_stopped();
                CHECK( log.calls() == 0 );
                CHECK( core.run_once() );
                CHECK( log.stops == 1 );
        }
        CHECK( log.calls() == 1 );
        CHECK( !core.run_once() );
}

TEST_CASE( "continues_on - a stop requested before its turn drops the kept completion" )
{
        task_core           core;
        wa_source_t         a;
        wa_log              log;
        inplace_stop_source stop;

        auto op =
            ( a.schedule() | ecor::continues_on( core.sched() ) ).connect( wa_recv{ &log, &stop } );
        op.start();
        a.query_next()->set_value( 4 );
        stop.request_stop();
        CHECK( log.calls() == 0 );

        CHECK( core.run_once() );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "continues_on - completion signatures" )
{
        using stop_env = stop_token_env< inplace_stop_token >;
        using ref_t =
            decltype( std::declval< ll_source< unit, set_value_t( int const& ) >& >().schedule() | ecor::continues_on( std::declval< task_core_scheduler >() ) );
        using call_t = decltype( ecor::continues_on(
            std::declval< ll_source< unit, set_value_t( int const& ) >& >().schedule(),
            std::declval< task_core_scheduler >() ) );
        using error_t =
            decltype( ecor::just_error( 1 ) | ecor::continues_on( std::declval< task_core_scheduler >() ) );

        static_assert( std::same_as< ref_t, call_t > );
        static_assert( std::same_as<
                       _sender_completions_t< ref_t, empty_env >,
                       completion_signatures< set_value_t( int ) > > );
        static_assert( std::same_as<
                       _sender_completions_t< ref_t, stop_env >,
                       completion_signatures< set_value_t( int ), set_stopped_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t< error_t, empty_env >,
                       completion_signatures< set_error_t( int ) > > );
        static_assert( !std::invocable< continues_on_t, int > );
}

TEST_CASE( "continues_on - the kept arguments are destroyed with the operation" )
{
        wa_counted::alive = 0;
        task_core           core;
        wa_counted_source_t a;
        int                 calls = 0;
        {
                auto op = ( a.schedule() | ecor::continues_on( core.sched() ) )
                              .connect( lt_any_recv{ &calls } );
                op.start();
                a.query_next()->set_value( wa_counted{ 5 } );
                CHECK( wa_counted::alive == 1 );
                SUBCASE( "before its turn" )
                {
                }
                SUBCASE( "after its turn" )
                {
                        CHECK( core.run_once() );
                        CHECK( calls == 1 );
                }
        }
        CHECK( wa_counted::alive == 0 );
        CHECK( !core.run_once() );
}

TEST_CASE( "continues_on - a move-only value" )
{
        task_core              core;
        std::unique_ptr< int > got;

        auto op =
            ( ecor::just( std::make_unique< int >( 4 ) ) | ecor::continues_on( core.sched() ) )
                .connect( lt_ptr_recv{ &got } );
        op.start();
        CHECK( !got );
        CHECK( core.run_once() );
        REQUIRE( got );
        CHECK( *got == 4 );
}

TEST_CASE( "continues_on - the sender before it sees the receiver's environment" )
{
        task_core cores[3];
        task_core other;

        std::optional< task_core_scheduler > result;

        auto op = ( ecor::read_env( ecor::get_scheduler ) | ecor::continues_on( other.sched() ) )
                      .connect( re_recv{ cores, &result } );
        op.start();
        CHECK( !result );
        CHECK( other.run_once() );
        CHECK( result == cores[0].sched() );
}

TEST_CASE( "continues_on - one after another moves through both cores" )
{
        task_core          first;
        task_core          second;
        std::vector< int > log;
        int                values = 0;

        auto op = ( ecor::just() | ecor::continues_on( first.sched() ) | ecor::then( [&] {
                            log.push_back( 1 );
                    } ) |
                    ecor::continues_on( second.sched() ) | ecor::then( [&] {
                            log.push_back( 2 );
                    } ) )
                      .connect( co_recv{ &values } );
        op.start();
        CHECK( !second.run_once() );
        CHECK( first.run_once() );
        CHECK( log == std::vector< int >{ 1 } );
        CHECK( !first.run_once() );
        CHECK( second.run_once() );
        CHECK( log == std::vector< int >{ 1, 2 } );
        CHECK( values == 1 );
}

TEST_CASE( "continues_on - the receiver may destroy the operation in its completion" )
{
        task_core                  core;
        wa_source_t                a;
        inplace_stop_source        stop;
        std::vector< std::string > log;
        op_slot                    slot;

        auto& op = slot.emplace_from( [&] {
                return ( a.schedule() | ecor::continues_on( core.sched() ) )
                    .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
        } );
        op.start();

        std::string expected;
        SUBCASE( "the value" )
        {
                a.query_next()->set_value( 1 );
                expected = "value";
        }
        SUBCASE( "an error" )
        {
                a.query_next()->set_error( 1 );
                expected = "error";
        }
        SUBCASE( "a stop of the sender before it" )
        {
                a.query_next()->set_stopped();
                expected = "stopped";
        }
        SUBCASE( "a stop while it waits for its turn" )
        {
                a.query_next()->set_value( 1 );
                stop.request_stop();
                expected = "stopped";
        }
        CHECK( log.empty() );
        CHECK( core.run_once() );
        CHECK( log == std::vector< std::string >{ expected } );
        CHECK( slot.untouched() );
}

TEST_CASE_TEMPLATE(
    "continues_on - after a task that finishes with co_return",
    CFG,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        task_core                  other;
        std::vector< std::string > log;
        op_slot                    slot;

        slot.emplace_from( [&] {
                    return ( tc_returns_int< CFG >( ctx, log ) |
                             ecor::continues_on( other.sched() ) )
                        .connect( self_destroying_recv{ &log, &slot } );
            } )
            .start();
        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< std::string >{ "local" } );
        CHECK( mem.all_freed() );
        CHECK( other.run_once() );
        CHECK( log == std::vector< std::string >{ "local", "value" } );
        CHECK( mem.freed_untouched() );
        CHECK( slot.untouched() );
}

static task< void > co_task( task_ctx& /*ctx*/, task_core& other, std::vector< int >& log )
{
        log.push_back( 1 );
        co_await (
            ecor::just( 2 ) | ecor::continues_on( other.sched() ) | ecor::then( [&log]( int v ) {
                    log.push_back( v );
            } ) );
        log.push_back( 3 );
}

TEST_CASE( "continues_on - a task that awaits it resumes on its own core" )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        task_core          other;
        std::vector< int > log;

        auto op = co_task( ctx, other, log ).connect( _dummy_receiver{} );
        op.start();
        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< int >{ 1 } );
        CHECK( ctx.core.idle() );

        CHECK( other.run_once() );
        CHECK( log == std::vector< int >{ 1, 2 } );

        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< int >{ 1, 2, 3 } );
        CHECK( other.idle() );
}

/// Its `schedule()` fails with an `int`.
struct co_failing_sched
{
        using scheduler_concept = scheduler_tag;

        int error;

        [[nodiscard]] auto schedule() const noexcept
        {
                return just_error( error );
        }

        [[nodiscard]] static forward_progress_guarantee
        query( get_forward_progress_guarantee_t /*tag*/ ) noexcept
        {
                return forward_progress_guarantee::parallel;
        }

        bool operator==( co_failing_sched const& ) const noexcept = default;
};

TEST_CASE( "continues_on - an error of the scheduling operation replaces the kept completion" )
{
        op_slot                    slot;
        std::vector< std::string > log;

        auto snd = ecor::just( std::make_unique< int >( 1 ) ) |
                   ecor::continues_on( co_failing_sched{ 6 } );
        static_assert( std::same_as<
                       _sender_completions_t< decltype( snd ), empty_env >,
                       completion_signatures<
                           set_value_t( std::unique_ptr< int > ),
                           set_error_t( int ) > > );

        slot.emplace_from( [&] {
                    return std::move( snd ).connect( self_destroying_recv{ &log, &slot } );
            } )
            .start();
        CHECK( log == std::vector< std::string >{ "error" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "continues_on - completions that differ only in how they pass the value" )
{
        task_core                                                     core;
        ll_source< unit, set_value_t( int ), set_stopped_t() >        a;
        ll_source< unit, set_value_t( int const& ), set_stopped_t() > b;
        wa_log                                                        log;

        auto op = ( a.schedule() | ecor::let_stopped( [&] {
                            return b.schedule();
                    } ) |
                    ecor::continues_on( core.sched() ) )
                      .connect( wa_recv{ &log } );
        op.start();
        a.query_next()->set_stopped();
        b.query_next()->set_value( 3 );
        CHECK( core.run_once() );
        CHECK( log.values == 1 );
        CHECK( log.value == 3 );
}

// -----------------------------------------------------------------------
// get_completion_scheduler

template < typename Tag, typename S, typename... Env >
concept cs_answers =
    std::invocable< get_completion_scheduler_t< Tag >, env_type< S >, Env const&... >;

/// A scheduler that names no completion scheduler.
struct cs_silent_sched
{
        using scheduler_concept = scheduler_tag;

        int id;

        [[nodiscard]] static auto schedule() noexcept
        {
                return just();
        }

        [[nodiscard]] static forward_progress_guarantee
        query( get_forward_progress_guarantee_t /*tag*/ ) noexcept
        {
                return forward_progress_guarantee::parallel;
        }

        bool operator==( cs_silent_sched const& ) const noexcept = default;
};

/// Its values complete on `to`.
template < typename To >
struct cs_chain_sched
{
        using scheduler_concept = scheduler_tag;

        int id;
        To  to;

        [[nodiscard]] static auto schedule() noexcept
        {
                return just();
        }

        [[nodiscard]] static forward_progress_guarantee
        query( get_forward_progress_guarantee_t /*tag*/ ) noexcept
        {
                return forward_progress_guarantee::parallel;
        }

        [[nodiscard]] To query( get_completion_scheduler_t< set_value_t > /*tag*/ ) const noexcept
        {
                return to;
        }

        bool operator==( cs_chain_sched const& ) const noexcept = default;
};

/// Its values complete on the scheduler with the next lower `id`, down to 0.
struct cs_countdown_sched : cs_silent_sched
{
        [[nodiscard]] cs_countdown_sched
        query( get_completion_scheduler_t< set_value_t > /*tag*/ ) const noexcept
        {
                return { { id == 0 ? 0 : id - 1 } };
        }

        using cs_silent_sched::query;
};

TEST_CASE( "get_completion_scheduler - schedule() completes on its scheduler" )
{
        task_core core;
        auto      attrs = get_env( ecor::schedule( core.sched() ) );

        CHECK( get_completion_scheduler< set_value_t >( attrs ) == core.sched() );
        CHECK( get_completion_scheduler< set_stopped_t >( attrs ) == core.sched() );
        CHECK( get_completion_scheduler< set_value_t >( attrs, empty_env{} ) == core.sched() );
        CHECK( get_completion_scheduler< set_value_t >( core.sched() ) == core.sched() );
        CHECK( get_completion_scheduler< set_stopped_t >( core.sched() ) == core.sched() );

        using sender_t = _schedule_type< task_core_scheduler >;
        static_assert( !cs_answers< set_error_t, sender_t > );
}

TEST_CASE( "get_completion_scheduler - a sender that completes at once does so where it started" )
{
        task_core            cores[3];
        re_recv::env_t const env{ cores };

        CHECK(
            get_completion_scheduler< set_value_t >( get_env( ecor::just( 1 ) ), env ) ==
            cores[0].sched() );
        CHECK(
            get_completion_scheduler< set_value_t >(
                get_env( ecor::read_env( ecor::get_stop_token ) ), env ) == cores[0].sched() );
        CHECK(
            get_completion_scheduler< set_error_t >( get_env( ecor::just_error( 1 ) ), env ) ==
            cores[0].sched() );
        CHECK(
            get_completion_scheduler< set_stopped_t >( get_env( ecor::just_stopped() ), env ) ==
            cores[0].sched() );

        using just_t = decltype( ecor::just( 1 ) );
        static_assert( cs_answers< set_value_t, just_t, re_recv::env_t > );
        static_assert( !cs_answers< set_value_t, just_t > );
        static_assert( !cs_answers< set_value_t, just_t, empty_env > );
        static_assert( !cs_answers< set_error_t, just_t, re_recv::env_t > );
        static_assert( !cs_answers< set_stopped_t, just_t, re_recv::env_t > );
        static_assert(
            !cs_answers< set_value_t, decltype( ecor::just_error( 1 ) ), re_recv::env_t > );
        static_assert(
            !cs_answers< set_value_t, decltype( ecor::just_stopped() ), re_recv::env_t > );
}

TEST_CASE( "get_completion_scheduler - not callable where the sender does not know" )
{
        static_assert( !cs_answers< set_value_t, wa_source_t::sender_type, re_recv::env_t > );
        static_assert( !cs_answers<
                       set_value_t,
                       decltype( ecor::when_any( ecor::just(), ecor::just() ) ),
                       re_recv::env_t > );
        static_assert(
            !std::
                invocable< get_completion_scheduler_t< set_value_t >, empty_env, re_recv::env_t > );
}

TEST_CASE( "get_completion_scheduler - then, as_variant and unstoppable answer as their sender" )
{
        task_core            core;
        task_core            cores[3];
        re_recv::env_t const env{ cores };

        auto scheduled = ecor::schedule( core.sched() );
        CHECK( get_completion_scheduler< set_value_t >( get_env( scheduled | ecor::then( [] {
                                                                 } ) ) ) == core.sched() );
        CHECK(
            get_completion_scheduler< set_value_t >( get_env( scheduled | ecor::unstoppable ) ) ==
            core.sched() );
        CHECK(
            get_completion_scheduler< set_value_t >(
                get_env( ecor::just( 1 ) | ecor::as_variant ), env ) == cores[0].sched() );
        CHECK(
            get_completion_scheduler< set_value_t >(
                get_env( ecor::just( 1 ) | ecor::unstoppable ), env ) == cores[0].sched() );
}

TEST_CASE( "get_completion_scheduler - continues_on delivers values on its scheduler" )
{
        task_core            core;
        task_core            cores[3];
        re_recv::env_t const env{ cores };

        auto snd = ecor::just() | ecor::continues_on( core.sched() );
        CHECK( get_completion_scheduler< set_value_t >( get_env( snd ) ) == core.sched() );
        CHECK( get_completion_scheduler< set_value_t >( get_env( snd ), env ) == core.sched() );
        CHECK( get_completion_scheduler< set_value_t >( get_env( std::move( snd ) | ecor::then( [] {
                                                                 } ) ) ) == core.sched() );

        using on_core_t = decltype( ecor::just() | ecor::continues_on( core.sched() ) );
        static_assert( !cs_answers< set_error_t, on_core_t, re_recv::env_t > );
        static_assert( !cs_answers< set_stopped_t, on_core_t, re_recv::env_t > );

        using on_silent_t = decltype( ecor::just() | ecor::continues_on( cs_silent_sched{ 1 } ) );
        static_assert( cs_answers< set_value_t, on_silent_t, empty_env > );
        static_assert( !cs_answers< set_value_t, on_silent_t > );
}

TEST_CASE( "get_completion_scheduler - a scheduler that does not answer is its own, given an env" )
{
        CHECK(
            get_completion_scheduler< set_value_t >( cs_silent_sched{ 1 }, empty_env{} ) ==
            cs_silent_sched{ 1 } );
        static_assert(
            !std::invocable< get_completion_scheduler_t< set_value_t >, cs_silent_sched > );
}

TEST_CASE( "get_completion_scheduler - follows the answers to a scheduler that is its own" )
{
        using inner = cs_chain_sched< cs_silent_sched >;
        using outer = cs_chain_sched< inner >;
        outer const sch{ 1, { 2, { 3 } } };

        CHECK( get_completion_scheduler< set_value_t >( sch ) == cs_silent_sched{ 3 } );
        CHECK(
            get_completion_scheduler< set_value_t >( sch, empty_env{} ) == cs_silent_sched{ 3 } );
        CHECK(
            get_completion_scheduler< set_value_t >( cs_countdown_sched{ { 3 } } ) ==
            cs_countdown_sched{ { 0 } } );
}

// -----------------------------------------------------------------------
// starts_on

TEST_CASE( "starts_on - the sender starts in its turn on the scheduler and completes from there" )
{
        task_core   core;
        wa_source_t a;
        wa_log      log;

        auto op = ecor::starts_on( core.sched(), a.schedule() ).connect( wa_recv{ &log } );
        CHECK( core.idle() );
        op.start();
        CHECK( a.empty() );

        CHECK( core.run_once() );
        CHECK( !a.empty() );
        CHECK( log.calls() == 0 );

        SUBCASE( "a value" )
        {
                a.query_next()->set_value( 4 );
                CHECK( log.values == 1 );
                CHECK( log.value == 4 );
        }
        SUBCASE( "an error" )
        {
                a.query_next()->set_error( 5 );
                CHECK( log.errors == 1 );
                CHECK( log.error == 5 );
        }
        SUBCASE( "a stop" )
        {
                a.query_next()->set_stopped();
                CHECK( log.stops == 1 );
        }
        CHECK( log.calls() == 1 );
        CHECK( core.idle() );
}

TEST_CASE( "starts_on - a stop requested before its turn, and the sender never starts" )
{
        task_core           core;
        wa_source_t         a;
        wa_log              log;
        inplace_stop_source stop;

        auto op = ecor::starts_on( core.sched(), a.schedule() ).connect( wa_recv{ &log, &stop } );
        op.start();
        stop.request_stop();
        CHECK( log.calls() == 0 );

        CHECK( core.run_once() );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
        CHECK( a.empty() );
        CHECK( core.idle() );
}

TEST_CASE( "starts_on - an error of the scheduling operation, and the sender never starts" )
{
        wa_source_t a;
        wa_log      log;

        auto op = ecor::starts_on( co_failing_sched{ 6 }, a.schedule() ).connect( wa_recv{ &log } );
        op.start();
        CHECK( log.errors == 1 );
        CHECK( log.error == 6 );
        CHECK( log.calls() == 1 );
        CHECK( a.empty() );
}

TEST_CASE( "starts_on - tells the sender where it was started, and nothing else changes" )
{
        task_core cores[3];
        task_core other;

        std::optional< task_core_scheduler > result;
        re_recv const                        recv{ cores, &result };

        auto start = ecor::starts_on( other.sched(), ecor::read_env( ecor::get_start_scheduler ) )
                         .connect( recv );
        start.start();
        CHECK( other.run_once() );
        CHECK( result == other.sched() );

        auto sch =
            ecor::starts_on( other.sched(), ecor::read_env( ecor::get_scheduler ) ).connect( recv );
        sch.start();
        CHECK( other.run_once() );
        CHECK( result == cores[0].sched() );
}

struct so_token_recv
{
        using receiver_concept = receiver_t;

        inplace_stop_token  token;
        inplace_stop_token* result;

        void set_value( inplace_stop_token t ) noexcept
        {
                *result = t;
        }

        void set_stopped() noexcept
        {
        }

        [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
        {
                return { token };
        }
};

TEST_CASE( "starts_on - the sender sees the receiver's stop token" )
{
        task_core           core;
        inplace_stop_source stop;
        inplace_stop_token  result;

        auto op = ecor::starts_on( core.sched(), ecor::read_env( ecor::get_stop_token ) )
                      .connect( so_token_recv{ stop.get_token(), &result } );
        op.start();
        CHECK( core.run_once() );
        CHECK( result == stop.get_token() );
}

TEST_CASE( "starts_on - the inner one of two decides where the sender starts" )
{
        task_core cores[3];
        task_core outer;
        task_core inner;

        std::optional< task_core_scheduler > result;

        auto op =
            ecor::starts_on(
                outer.sched(),
                ecor::starts_on( inner.sched(), ecor::read_env( ecor::get_start_scheduler ) ) )
                .connect( re_recv{ cores, &result } );
        op.start();
        CHECK( inner.idle() );
        CHECK( outer.run_once() );
        CHECK( !result );
        CHECK( inner.run_once() );
        CHECK( result == inner.sched() );
        CHECK( outer.idle() );
}

TEST_CASE( "starts_on - completion signatures" )
{
        using stop_env = stop_token_env< inplace_stop_token >;
        using just_t =
            decltype( ecor::starts_on( std::declval< task_core_scheduler >(), ecor::just( 1 ) ) );
        using fail_t = decltype( ecor::starts_on( co_failing_sched{ 1 }, ecor::just( 1 ) ) );
        using read_t = decltype( ecor::starts_on(
            std::declval< task_core_scheduler >(), ecor::read_env( ecor::get_start_scheduler ) ) );

        static_assert( std::same_as<
                       _sender_completions_t< just_t, empty_env >,
                       completion_signatures< set_value_t( int ) > > );
        static_assert( std::same_as<
                       _sender_completions_t< just_t, stop_env >,
                       completion_signatures< set_value_t( int ), set_stopped_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t< fail_t, empty_env >,
                       completion_signatures< set_value_t( int ), set_error_t( int ) > > );
        static_assert( std::same_as<
                       _sender_completions_t< read_t, empty_env >,
                       completion_signatures< set_value_t( task_core_scheduler ) > > );
        static_assert( !std::invocable< starts_on_t, int, decltype( ecor::just() ) > );
        static_assert( !std::invocable< starts_on_t, task_core_scheduler, int > );
}

TEST_CASE( "starts_on - the operation may be destroyed at any time before it completes" )
{
        task_core   core;
        wa_source_t a;
        wa_log      log;
        {
                auto op = ecor::starts_on( core.sched(), a.schedule() ).connect( wa_recv{ &log } );
                SUBCASE( "before its start" )
                {
                }
                SUBCASE( "before its turn" )
                {
                        op.start();
                }
                SUBCASE( "while the sender runs" )
                {
                        op.start();
                        CHECK( core.run_once() );
                        CHECK( !a.empty() );
                }
        }
        CHECK( core.idle() );
        CHECK( a.empty() );
        CHECK( log.calls() == 0 );
}

TEST_CASE( "starts_on - the receiver may destroy the operation in its completion" )
{
        task_core                  core;
        wa_source_t                a;
        inplace_stop_source        stop;
        std::vector< std::string > log;
        op_slot                    slot;
        std::string                expected;

        SUBCASE( "of the sender" )
        {
                auto& op = slot.emplace_from( [&] {
                        return ecor::starts_on( core.sched(), a.schedule() )
                            .connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
                } );
                op.start();
                SUBCASE( "a value" )
                {
                        CHECK( core.run_once() );
                        a.query_next()->set_value( 1 );
                        expected = "value";
                }
                SUBCASE( "an error" )
                {
                        CHECK( core.run_once() );
                        a.query_next()->set_error( 1 );
                        expected = "error";
                }
                SUBCASE( "a stop" )
                {
                        CHECK( core.run_once() );
                        a.query_next()->set_stopped();
                        expected = "stopped";
                }
                SUBCASE( "a stop before its turn" )
                {
                        stop.request_stop();
                        CHECK( core.run_once() );
                        expected = "stopped";
                }
        }
        SUBCASE( "of a sender that completes at once" )
        {
                auto& op = slot.emplace_from( [&] {
                        return ecor::starts_on( core.sched(), ecor::just( 1 ) )
                            .connect( self_destroying_recv{ &log, &slot } );
                } );
                op.start();
                CHECK( core.run_once() );
                expected = "value";
        }
        SUBCASE( "of the scheduling operation, with an error" )
        {
                auto& op = slot.emplace_from( [&] {
                        return ecor::starts_on( co_failing_sched{ 1 }, a.schedule() )
                            .connect( self_destroying_recv{ &log, &slot } );
                } );
                op.start();
                expected = "error";
        }
        CHECK( log == std::vector< std::string >{ expected } );
        CHECK( slot.untouched() );
}

TEST_CASE_TEMPLATE(
    "starts_on - a task's body runs on its own core",
    CFG,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        task_core                  other;
        std::vector< std::string > log;
        op_slot                    slot;

        auto& op = slot.emplace_from( [&] {
                return ecor::starts_on( other.sched(), tc_returns_int< CFG >( ctx, log ) )
                    .connect( self_destroying_recv{ &log, &slot } );
        } );
        op.start();
        CHECK( ctx.core.idle() );
        CHECK( other.run_once() );
        CHECK( log.empty() );
        CHECK( other.idle() );

        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< std::string >{ "local", "value" } );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
        CHECK( slot.untouched() );
}

static task< void > so_task( task_ctx& /*ctx*/, task_core& other, std::vector< int >& log )
{
        log.push_back( 1 );
        co_await ecor::starts_on( other.sched(), ecor::just( 2 ) | ecor::then( [&log]( int v ) {
                                                         log.push_back( v );
                                                 } ) );
        log.push_back( 3 );
}

TEST_CASE( "starts_on - a task that awaits it resumes on its own core" )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        task_core          other;
        std::vector< int > log;

        auto op = so_task( ctx, other, log ).connect( _dummy_receiver{} );
        op.start();
        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< int >{ 1 } );
        CHECK( ctx.core.idle() );

        CHECK( other.run_once() );
        CHECK( log == std::vector< int >{ 1, 2 } );

        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< int >{ 1, 2, 3 } );
        CHECK( other.idle() );
}

// -----------------------------------------------------------------------
// on

struct on_env
{
        task_core*         home;
        inplace_stop_token token{};

        [[nodiscard]] task_core_scheduler query( get_scheduler_t /*tag*/ ) const noexcept
        {
                return home->sched();
        }

        [[nodiscard]] task_core_scheduler query( get_start_scheduler_t /*tag*/ ) const noexcept
        {
                return home->sched();
        }

        [[nodiscard]] inplace_stop_token query( get_stop_token_t /*tag*/ ) const noexcept
        {
                return token;
        }
};

/// Started on `home`.
struct on_recv : wa_recv
{
        task_core* home;

        [[nodiscard]] on_env get_env() const noexcept
        {
                return { home, stop ? stop->get_token() : inplace_stop_token{} };
        }
};

struct on_self_destroying_recv : self_destroying_recv
{
        task_core* home;

        [[nodiscard]] on_env get_env() const noexcept
        {
                return { home, token };
        }
};

TEST_CASE( "on - starts the sender on the scheduler and completes where it was started" )
{
        task_core   home;
        task_core   other;
        wa_source_t a;
        wa_log      log;

        auto op = ecor::on( other.sched(), a.schedule() ).connect( on_recv{ { &log }, &home } );
        op.start();
        CHECK( home.idle() );
        CHECK( a.empty() );
        CHECK( other.run_once() );
        CHECK( !a.empty() );

        SUBCASE( "a value" )
        {
                a.query_next()->set_value( 4 );
                CHECK( log.calls() == 0 );
                CHECK( home.run_once() );
                CHECK( log.values == 1 );
                CHECK( log.value == 4 );
        }
        SUBCASE( "an error" )
        {
                a.query_next()->set_error( 5 );
                CHECK( log.calls() == 0 );
                CHECK( home.run_once() );
                CHECK( log.errors == 1 );
                CHECK( log.error == 5 );
        }
        SUBCASE( "a stop" )
        {
                a.query_next()->set_stopped();
                CHECK( log.calls() == 0 );
                CHECK( home.run_once() );
                CHECK( log.stops == 1 );
        }
        CHECK( log.calls() == 1 );
        CHECK( home.idle() );
        CHECK( other.idle() );
}

TEST_CASE( "on - a stop on the way there or back completes it stopped, where it was started" )
{
        task_core           home;
        task_core           other;
        wa_source_t         a;
        wa_log              log;
        inplace_stop_source stop;

        auto op =
            ecor::on( other.sched(), a.schedule() ).connect( on_recv{ { &log, &stop }, &home } );
        op.start();
        SUBCASE( "there" )
        {
                stop.request_stop();
                CHECK( other.run_once() );
                CHECK( a.empty() );
        }
        SUBCASE( "back" )
        {
                CHECK( other.run_once() );
                a.query_next()->set_value( 1 );
                stop.request_stop();
        }
        CHECK( log.calls() == 0 );
        CHECK( home.run_once() );
        CHECK( log.stops == 1 );
        CHECK( log.calls() == 1 );
}

TEST_CASE( "on - an inner one returns to the scheduler of the outer one" )
{
        task_core          home;
        task_core          outer;
        task_core          inner;
        std::vector< int > order;
        wa_log             log;

        auto op = ecor::on(
                      outer.sched(),
                      ecor::on( inner.sched(), ecor::just( 1 ) | ecor::then( [&order]( int v ) {
                                                       order.push_back( 1 );
                                                       return v;
                                               } ) ) |
                          ecor::then( [&order]( int v ) {
                                  order.push_back( 2 );
                                  return v;
                          } ) )
                      .connect( on_recv{ { &log }, &home } );
        op.start();
        CHECK( outer.run_once() );
        CHECK( order.empty() );
        CHECK( inner.run_once() );
        CHECK( order == std::vector< int >{ 1 } );
        CHECK( home.idle() );
        CHECK( outer.run_once() );
        CHECK( order == std::vector< int >{ 1, 2 } );
        CHECK( log.calls() == 0 );
        CHECK( home.run_once() );
        CHECK( log.values == 1 );
        CHECK( home.idle() );
        CHECK( outer.idle() );
        CHECK( inner.idle() );
}

TEST_CASE(
    "on - with a closure runs it on the scheduler and returns to where the sender completed" )
{
        task_core          home;
        task_core          first;
        task_core          other;
        std::vector< int > order;
        wa_log             log;

        auto op = ( ecor::schedule( first.sched() ) | ecor::then( [&order] {
                            order.push_back( 1 );
                    } ) |
                    ecor::on( other.sched(), ecor::then( [&order] {
                                      order.push_back( 2 );
                                      return 7;
                              } ) ) )
                      .connect( on_recv{ { &log }, &home } );
        op.start();
        CHECK( first.run_once() );
        CHECK( order == std::vector< int >{ 1 } );
        CHECK( first.idle() );
        CHECK( other.run_once() );
        CHECK( order == std::vector< int >{ 1, 2 } );
        CHECK( log.calls() == 0 );
        CHECK( home.idle() );
        CHECK( first.run_once() );
        CHECK( log.values == 1 );
        CHECK( log.value == 7 );
}

TEST_CASE( "on - with a closure after a sender that completes at once returns to its start" )
{
        task_core home;
        task_core other;
        wa_log    log;

        auto op = ecor::on( ecor::just( 3 ), other.sched(), ecor::then( []( int v ) {
                                    return v + 1;
                            } ) )
                      .connect( on_recv{ { &log }, &home } );
        op.start();
        CHECK( home.idle() );
        CHECK( other.run_once() );
        CHECK( log.calls() == 0 );
        CHECK( home.run_once() );
        CHECK( log.values == 1 );
        CHECK( log.value == 4 );
}

TEST_CASE( "on - completion signatures and completion scheduler" )
{
        task_core home;
        task_core other;

        auto snd     = ecor::on( other.sched(), ecor::just( 1 ) );
        using snd_t  = decltype( snd );
        auto pass    = ecor::as_variant;
        auto call    = ecor::on( ecor::just( 1 ), other.sched(), pass );
        auto pipe    = ecor::just( 1 ) | ecor::on( other.sched(), pass );
        using home_t = re_recv::env_t;

        static_assert( std::same_as< decltype( call ), decltype( pipe ) > );
        static_assert( std::same_as<
                       _sender_completions_t< snd_t, home_t >,
                       completion_signatures< set_value_t( int ) > > );
        static_assert( std::same_as<
                       _sender_completions_t< snd_t, on_env >,
                       completion_signatures< set_value_t( int ), set_stopped_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t< decltype( call ), home_t >,
                       completion_signatures< set_value_t( std::variant< int > ) > > );
        static_assert( !cs_answers< set_value_t, snd_t > );
        static_assert( !cs_answers< set_value_t, snd_t, empty_env > );
        static_assert( !std::invocable< on_t, task_core_scheduler, int > );
        static_assert( !std::invocable< on_t, int, decltype( ecor::just() ) > );

        on_env const env{ &home };
        CHECK( get_completion_scheduler< set_value_t >( get_env( snd ), env ) == home.sched() );
        CHECK( get_completion_scheduler< set_value_t >( get_env( call ), env ) == home.sched() );
}

TEST_CASE( "on - the operation may be destroyed at any time before it completes" )
{
        task_core   home;
        task_core   other;
        wa_source_t a;
        wa_log      log;
        {
                auto op =
                    ecor::on( other.sched(), a.schedule() ).connect( on_recv{ { &log }, &home } );
                SUBCASE( "before its start" )
                {
                }
                SUBCASE( "on the way there" )
                {
                        op.start();
                        CHECK( !other.idle() );
                }
                SUBCASE( "while the sender runs" )
                {
                        op.start();
                        CHECK( other.run_once() );
                        CHECK( !a.empty() );
                }
                SUBCASE( "on the way back" )
                {
                        op.start();
                        CHECK( other.run_once() );
                        a.query_next()->set_value( 1 );
                        CHECK( !home.idle() );
                }
        }
        CHECK( home.idle() );
        CHECK( other.idle() );
        CHECK( a.empty() );
        CHECK( log.calls() == 0 );
}

TEST_CASE( "on - the receiver may destroy the operation in its completion" )
{
        task_core                  home;
        task_core                  other;
        wa_source_t                a;
        inplace_stop_source        stop;
        std::vector< std::string > log;
        op_slot                    slot;
        std::string                expected;
        on_self_destroying_recv    recv{ { &log, &slot, stop.get_token() }, &home };

        SUBCASE( "on( sch, s )" )
        {
                slot.emplace_from( [&] {
                            return ecor::on( other.sched(), a.schedule() ).connect( recv );
                    } )
                    .start();
                SUBCASE( "a value" )
                {
                        CHECK( other.run_once() );
                        a.query_next()->set_value( 1 );
                        expected = "value";
                }
                SUBCASE( "an error" )
                {
                        CHECK( other.run_once() );
                        a.query_next()->set_error( 1 );
                        expected = "error";
                }
                SUBCASE( "a stop on the way there" )
                {
                        stop.request_stop();
                        CHECK( other.run_once() );
                        expected = "stopped";
                }
                SUBCASE( "a stop on the way back" )
                {
                        CHECK( other.run_once() );
                        a.query_next()->set_value( 1 );
                        stop.request_stop();
                        expected = "stopped";
                }
        }
        SUBCASE( "on( s, sch, closure )" )
        {
                slot.emplace_from( [&] {
                            return ecor::on( ecor::just(), other.sched(), ecor::then( [] {} ) )
                                .connect( recv );
                    } )
                    .start();
                SUBCASE( "a value" )
                {
                        CHECK( other.run_once() );
                        expected = "value";
                }
                SUBCASE( "a stop on the way there" )
                {
                        stop.request_stop();
                        CHECK( other.run_once() );
                        expected = "stopped";
                }
                SUBCASE( "a stop on the way back" )
                {
                        CHECK( other.run_once() );
                        stop.request_stop();
                        expected = "stopped";
                }
        }
        SUBCASE( "on( s, sch, closure ), with an error of the closure's sender" )
        {
                slot.emplace_from( [&] {
                            return ecor::on( ecor::just(), other.sched(), ecor::let_value( [] {
                                                     return ecor::just_error( 1 );
                                             } ) )
                                .connect( recv );
                    } )
                    .start();
                CHECK( other.run_once() );
                expected = "error";
        }
        CHECK( log.empty() );
        CHECK( home.run_once() );
        CHECK( log == std::vector< std::string >{ expected } );
        CHECK( slot.untouched() );
        CHECK( home.idle() );
}

TEST_CASE_TEMPLATE(
    "on - after a task that finishes with co_return",
    CFG,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        task_core                  home;
        task_core                  other;
        std::vector< std::string > log;
        op_slot                    slot;

        slot.emplace_from( [&] {
                    return ecor::on( other.sched(), tc_returns_int< CFG >( ctx, log ) )
                        .connect( on_self_destroying_recv{ { &log, &slot }, &home } );
            } )
            .start();
        CHECK( other.run_once() );
        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< std::string >{ "local" } );
        CHECK( mem.all_freed() );
        CHECK( home.run_once() );
        CHECK( log == std::vector< std::string >{ "local", "value" } );
        CHECK( mem.freed_untouched() );
        CHECK( slot.untouched() );
}

template < typename CFG >
static task< void, CFG > on_task( task_ctx& /*ctx*/, task_core& other, std::vector< int >& log )
{
        log.push_back( co_await ecor::on( other.sched(), ecor::just( 1 ) ) );
        log.push_back(
            co_await ( ecor::just( 2 ) | ecor::on( other.sched(), ecor::then( []( int v ) {
                                                           return v + 1;
                                                   } ) ) ) );
}

TEST_CASE_TEMPLATE(
    "on - awaited in a task, returns to the task's core",
    CFG,
    task_default_cfg,
    _owning_cfg )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        task_core          other;
        std::vector< int > log;

        auto op = on_task< CFG >( ctx, other, log ).connect( _dummy_receiver{} );
        op.start();
        CHECK( ctx.core.run_once() );
        CHECK( ctx.core.idle() );
        CHECK( other.run_once() );
        CHECK( ctx.core.run_once() );
        CHECK( log.empty() );

        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< int >{ 1 } );
        CHECK( ctx.core.idle() );
        CHECK( other.run_once() );
        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< int >{ 1 } );

        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< int >{ 1, 3 } );
        CHECK( other.idle() );
        CHECK( ctx.core.idle() );
}

// -----------------------------------------------------------------------
// affine and inline_scheduler

TEST_CASE( "affine - every completion comes where it was started, whatever stop is requested" )
{
        task_core           home;
        wa_source_t         a;
        wa_log              log;
        inplace_stop_source stop;

        auto op = ( a.schedule() | ecor::affine ).connect( on_recv{ { &log, &stop }, &home } );
        op.start();
        CHECK( home.idle() );
        CHECK( !a.empty() );

        SUBCASE( "a value" )
        {
                a.query_next()->set_value( 4 );
                CHECK( log.calls() == 0 );
                CHECK( home.run_once() );
                CHECK( log.values == 1 );
                CHECK( log.value == 4 );
        }
        SUBCASE( "a value, and a stop before its turn" )
        {
                a.query_next()->set_value( 4 );
                stop.request_stop();
                CHECK( log.calls() == 0 );
                CHECK( home.run_once() );
                CHECK( log.values == 1 );
                CHECK( log.value == 4 );
        }
        SUBCASE( "an error" )
        {
                a.query_next()->set_error( 5 );
                CHECK( log.calls() == 0 );
                CHECK( home.run_once() );
                CHECK( log.errors == 1 );
                CHECK( log.error == 5 );
        }
        SUBCASE( "a stop" )
        {
                a.query_next()->set_stopped();
                CHECK( log.calls() == 0 );
                CHECK( home.run_once() );
                CHECK( log.stops == 1 );
        }
        CHECK( log.calls() == 1 );
        CHECK( home.idle() );
}

TEST_CASE( "affine - returns to the scheduler it was started on, not to the one for new work" )
{
        task_core                            cores[3];
        task_core                            other;
        std::optional< task_core_scheduler > result;

        auto op = ( ecor::schedule( other.sched() ) | ecor::then( [&other] {
                            return other.sched();
                    } ) |
                    ecor::affine )
                      .connect( re_recv{ cores, &result } );
        op.start();
        CHECK( other.run_once() );
        CHECK( !result );
        CHECK( cores[0].idle() );
        CHECK( cores[1].run_once() );
        CHECK( result == other.sched() );
}

/// Only a non-const object of it can schedule.
struct af_mutable_sched
{
        using scheduler_concept = scheduler_tag;

        [[nodiscard]] _just_value<> schedule() noexcept
        {
                return {};
        }

        [[nodiscard]] static forward_progress_guarantee
        query( get_forward_progress_guarantee_t /*tag*/ ) noexcept
        {
                return forward_progress_guarantee::weakly_parallel;
        }

        bool operator==( af_mutable_sched const& ) const noexcept = default;
};

struct af_mutable_recv : wa_recv
{
        struct env_t
        {
                [[nodiscard]] af_mutable_sched query( get_start_scheduler_t /*tag*/ ) const noexcept
                {
                        return {};
                }
        };

        [[nodiscard]] static env_t get_env() noexcept
        {
                return {};
        }
};

TEST_CASE( "affine - with a scheduler whose schedule() is not const" )
{
        static_assert( scheduler< af_mutable_sched > );
        wa_source_t a;
        wa_log      log;

        auto op = ( a.schedule() | ecor::affine ).connect( af_mutable_recv{ { &log } } );
        op.start();
        a.query_next()->set_value( 2 );
        CHECK( log.values == 1 );
        CHECK( log.value == 2 );
}

TEST_CASE( "affine - senders that complete at once stay as they are" )
{
        static_assert( std::same_as<
                       decltype( ecor::just( 1 ) | ecor::affine ),
                       decltype( ecor::just( 1 ) ) > );
        static_assert( std::same_as<
                       decltype( ecor::affine( ecor::just_error( 1 ) ) ),
                       decltype( ecor::just_error( 1 ) ) > );
        static_assert( std::same_as<
                       decltype( ecor::affine( ecor::just_stopped() ) ),
                       decltype( ecor::just_stopped() ) > );
        static_assert( std::same_as<
                       decltype( ecor::affine( ecor::read_env( ecor::get_scheduler ) ) ),
                       decltype( ecor::read_env( ecor::get_scheduler ) ) > );

        std::unique_ptr< int > got;

        auto op = ( ecor::just( std::make_unique< int >( 4 ) ) | ecor::affine )
                      .connect( lt_ptr_recv{ &got } );
        op.start();
        REQUIRE( got );
        CHECK( *got == 4 );
}

TEST_CASE( "affine - completion signatures and completion scheduler" )
{
        task_core home;
        task_core other;

        auto snd    = ecor::schedule( other.sched() ) | ecor::affine;
        using snd_t = decltype( snd );
        using err_t = decltype( std::declval< wa_source_t& >().schedule() | ecor::affine );

        static_assert( std::same_as<
                       _sender_completions_t< snd_t, re_recv::env_t >,
                       completion_signatures< set_value_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t< snd_t, on_env >,
                       completion_signatures< set_value_t(), set_stopped_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t< err_t, re_recv::env_t >,
                       _decay_sigs_t< wa_source_t::sender_type::completion_signatures > > );
        static_assert( !std::invocable< affine_t, int > );

        on_env const env{ &home };
        CHECK( get_completion_scheduler< set_value_t >( get_env( snd ), env ) == home.sched() );
}

TEST_CASE( "affine - the receiver may destroy the operation in its completion" )
{
        task_core                  home;
        wa_source_t                a;
        inplace_stop_source        stop;
        std::vector< std::string > log;
        op_slot                    slot;
        std::string                expected;

        slot.emplace_from( [&] {
                    return ( a.schedule() | ecor::affine )
                        .connect(
                            on_self_destroying_recv{ { &log, &slot, stop.get_token() }, &home } );
            } )
            .start();
        SUBCASE( "a value" )
        {
                a.query_next()->set_value( 1 );
                stop.request_stop();
                expected = "value";
        }
        SUBCASE( "an error" )
        {
                a.query_next()->set_error( 1 );
                expected = "error";
        }
        SUBCASE( "a stop" )
        {
                a.query_next()->set_stopped();
                expected = "stopped";
        }
        CHECK( log.empty() );
        CHECK( home.run_once() );
        CHECK( log == std::vector< std::string >{ expected } );
        CHECK( slot.untouched() );
}

TEST_CASE( "affine - the operation may be destroyed while it waits for its turn" )
{
        task_core   home;
        wa_source_t a;
        wa_log      log;
        {
                auto op = ( a.schedule() | ecor::affine ).connect( on_recv{ { &log }, &home } );
                op.start();
                a.query_next()->set_value( 1 );
                CHECK( !home.idle() );
        }
        CHECK( home.idle() );
        CHECK( log.calls() == 0 );
}

TEST_CASE_TEMPLATE(
    "affine - after a task that runs on another core",
    CFG,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem                 mem;
        task_ctx                   ctx{ mem };
        task_core                  home;
        std::vector< std::string > log;
        op_slot                    slot;

        slot.emplace_from( [&] {
                    return ( tc_returns_int< CFG >( ctx, log ) | ecor::affine )
                        .connect( on_self_destroying_recv{ { &log, &slot }, &home } );
            } )
            .start();
        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< std::string >{ "local" } );
        CHECK( mem.all_freed() );
        CHECK( home.run_once() );
        CHECK( log == std::vector< std::string >{ "local", "value" } );
        CHECK( mem.freed_untouched() );
        CHECK( slot.untouched() );
}

TEST_CASE( "inline_scheduler - completes inside start(), where the receiver is" )
{
        static_assert( scheduler< inline_scheduler > );
        static_assert( std::is_empty_v< inline_scheduler > );
        static_assert( std::same_as<
                       _sender_completions_t< _schedule_type< inline_scheduler >, on_env >,
                       completion_signatures< set_value_t() > > );
        CHECK( inline_scheduler{} == inline_scheduler{} );

        int  values = 0;
        auto op     = ecor::schedule( inline_scheduler{} ).connect( sched_recv{ &values } );
        CHECK( values == 0 );
        op.start();
        CHECK( values == 1 );

        task_core    home;
        on_env const env{ &home };
        auto         attrs = get_env( ecor::schedule( inline_scheduler{} ) );
        CHECK( get_completion_scheduler< set_value_t >( attrs, env ) == home.sched() );
        CHECK( get_completion_scheduler< set_value_t >( inline_scheduler{}, env ) == home.sched() );
        CHECK(
            get_completion_scheduler< set_value_t >( inline_scheduler{}, empty_env{} ) ==
            inline_scheduler{} );
}

TEST_CASE( "inline_scheduler - continues_on, starts_on and on add no wait" )
{
        wa_log    log;
        task_core home;

        auto cont = ( ecor::just( 1 ) | ecor::continues_on( inline_scheduler{} ) )
                        .connect( wa_recv{ &log } );
        cont.start();
        CHECK( log.values == 1 );

        auto starts =
            ecor::starts_on( inline_scheduler{}, ecor::just( 2 ) ).connect( wa_recv{ &log } );
        starts.start();
        CHECK( log.values == 2 );

        auto on =
            ecor::on( inline_scheduler{}, ecor::just( 3 ) ).connect( on_recv{ { &log }, &home } );
        on.start();
        CHECK( log.values == 2 );
        CHECK( home.run_once() );
        CHECK( log.values == 3 );
}

// -----------------------------------------------------------------------
// simple_counting_scope, and what counting_scope shares with it

using sc_log = std::vector< std::string >;

/// Its start scheduler is `Sch`.
template < typename Sch >
struct sc_env
{
        Sch                sch;
        inplace_stop_token token{};

        [[nodiscard]] Sch query( get_start_scheduler_t /*tag*/ ) const noexcept
        {
                return sch;
        }

        [[nodiscard]] inplace_stop_token query( get_stop_token_t /*tag*/ ) const noexcept
        {
                return token;
        }
};

/// Logs `name` and its completion, and then destroys what is in `slots`.
template < typename Sch = task_core_scheduler >
struct sc_recv
{
        using receiver_concept = receiver_t;

        sc_log*                 log;
        std::string             name;
        Sch                     sch;
        inplace_stop_token      token{};
        std::vector< op_slot* > slots{};

        void set_value()
        {
                _finish( " value" );
        }

        void set_error( auto&& /*err*/ )
        {
                _finish( " error" );
        }

        void set_stopped()
        {
                _finish( " stopped" );
        }

        [[nodiscard]] sc_env< Sch > get_env() const noexcept
        {
                return { sch, token };
        }

        void _finish( char const* completion )
        {
                log->push_back( name + completion );
                auto to_destroy = std::move( slots );
                for ( op_slot* s : to_destroy )
                        s->destroy();
        }
};

template < typename Scope >
static auto sc_make_scope = [] {
        return Scope{};
};

TEST_CASE( "simple_counting_scope - concepts and completion signatures" )
{
        using token_t = simple_counting_scope::token;
        using assoc_t = decltype( std::declval< token_t const& >().try_associate() );
        using join_t  = decltype( std::declval< simple_counting_scope& >().join() );

        static_assert( scope_association< assoc_t > );
        static_assert( scope_token< token_t > );
        static_assert( !scope_association< int > );
        static_assert( !scope_association< token_t > );
        static_assert( !scope_token< assoc_t > );
        static_assert( !std::move_constructible< simple_counting_scope > );
        static_assert( std::same_as<
                       decltype( std::declval< token_t const& >().wrap( ecor::just( 1 ) ) ),
                       _just_value< int >&& > );

        static_assert( sender< join_t > );
        static_assert( std::same_as<
                       _sender_completions_t< join_t, sc_env< task_core_scheduler > >,
                       completion_signatures< set_value_t(), set_stopped_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t< join_t, sc_env< inline_scheduler > >,
                       completion_signatures< set_value_t() > > );
        static_assert( std::same_as<
                       _sender_completions_t< join_t, sc_env< co_failing_sched > >,
                       completion_signatures< set_value_t(), set_error_t( int ) > > );
}

TEST_CASE_TEMPLATE(
    "counting scopes - who holds an association",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        task_core core;
        sc_log    log;
        Scope     scope;
        auto      token = scope.get_token();
        auto      op    = scope.join().connect( sc_recv<>{ &log, "join", core.sched() } );

        auto a = token.try_associate();
        CHECK( a );
        op.start();

        decltype( a ) none;
        CHECK( !none );
        CHECK( !none.try_associate() );

        auto b = std::move( a );
        CHECK( b );
        CHECK( !a );  // NOLINT(bugprone-use-after-move)
        CHECK( !a.try_associate() );

        auto c = b.try_associate();
        CHECK( c );
        CHECK( b );

        b = std::move( c );  // releases one of the two
        CHECK( b );
        CHECK( !c );  // NOLINT(bugprone-use-after-move)
        CHECK( core.idle() );

        b = {};
        CHECK( !b );
        CHECK( core.run_once() );
        CHECK( log == sc_log{ "join value" } );
}

TEST_CASE_TEMPLATE(
    "counting scopes - a closed or joined scope refuses associations",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        task_core core;
        sc_log    log;
        Scope     scope;
        auto      token = scope.get_token();
        auto      op    = scope.join().connect( sc_recv<>{ &log, "join", core.sched() } );

        SUBCASE( "closed before any" )
        {
                scope.close();
                CHECK( !token.try_associate() );
        }
        SUBCASE( "closed with one" )
        {
                auto a = token.try_associate();
                scope.close();
                CHECK( a );
                CHECK( !token.try_associate() );
                CHECK( !a.try_associate() );
                a = {};
                op.start();
                CHECK( log == sc_log{ "join value" } );
        }
        SUBCASE( "joined while unused" )
        {
                op.start();
                CHECK( log == sc_log{ "join value" } );
                CHECK( !token.try_associate() );
        }
        SUBCASE( "joined with one, open until then" )
        {
                auto a = token.try_associate();
                op.start();
                auto b = token.try_associate();
                CHECK( b );
                a = {};
                CHECK( core.idle() );
                b = {};
                CHECK( !token.try_associate() );
                CHECK( core.run_once() );
                CHECK( log == sc_log{ "join value" } );
        }
        SUBCASE( "closed while joining" )
        {
                auto a = token.try_associate();
                op.start();
                scope.close();
                CHECK( !token.try_associate() );
                CHECK( core.idle() );
                a = {};
                CHECK( core.run_once() );
                CHECK( log == sc_log{ "join value" } );
        }
        CHECK( core.idle() );
}

TEST_CASE_TEMPLATE(
    "counting scopes - join completes inside start() when nothing is running",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        task_core core;
        sc_log    log;
        Scope     scope;

        SUBCASE( "never used" )
        {
        }
        SUBCASE( "used, and all released" )
        {
                CHECK( scope.get_token().try_associate() );
        }

        inplace_stop_source stop;
        stop.request_stop();
        auto a = scope.join().connect( sc_recv<>{ &log, "a", core.sched(), stop.get_token() } );
        a.start();
        CHECK( log == sc_log{ "a value" } );

        auto b = scope.join().connect( sc_recv<>{ &log, "b", core.sched() } );
        b.start();
        CHECK( log == sc_log{ "a value", "b value" } );
        CHECK( core.idle() );
}

TEST_CASE_TEMPLATE(
    "counting scopes - every join waits for the last association",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        task_core core;
        sc_log    log;
        Scope     scope;
        auto      x = scope.get_token().try_associate();
        auto      y = scope.get_token().try_associate();

        auto a = scope.join().connect( sc_recv<>{ &log, "a", core.sched() } );
        auto b = scope.join().connect( sc_recv<>{ &log, "b", core.sched() } );
        a.start();
        b.start();
        CHECK( core.idle() );
        x = {};
        CHECK( core.idle() );
        y = {};
        CHECK( log.empty() );
        CHECK( core.run_once() );
        CHECK( log == sc_log{ "a value" } );
        CHECK( core.run_once() );
        CHECK( log == sc_log{ "a value", "b value" } );
        CHECK( core.idle() );
}

TEST_CASE_TEMPLATE(
    "counting scopes - a stop request does not end the wait of join",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        task_core           core;
        sc_log              log;
        inplace_stop_source stop;
        Scope               scope;
        auto                x = scope.get_token().try_associate();

        auto op = scope.join().connect( sc_recv<>{ &log, "join", core.sched(), stop.get_token() } );
        op.start();
        stop.request_stop();
        CHECK( log.empty() );
        CHECK( core.idle() );
        CHECK( scope.get_token().try_associate() );

        x = {};
        CHECK( log.empty() );
        CHECK( core.run_once() );
        CHECK( log == sc_log{ "join stopped" } );
        CHECK( !scope.get_token().try_associate() );
}

TEST_CASE_TEMPLATE(
    "counting scopes - join passes on an error of the scheduling operation",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        sc_log log;
        Scope  scope;
        auto   x = scope.get_token().try_associate();

        auto op = scope.join().connect( sc_recv{ &log, "join", co_failing_sched{ 6 } } );
        op.start();
        CHECK( log.empty() );
        x = {};
        CHECK( log == sc_log{ "join error" } );
}

TEST_CASE_TEMPLATE(
    "counting scopes - refuses more than max_associations",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        task_core core;
        sc_log    log;
        Scope     scope;
        auto      token = scope.get_token();

        std::vector< decltype( token.try_associate() ) > all( scope.max_associations );
        for ( auto& a : all )
                a = token.try_associate();
        CHECK( std::ranges::all_of( all, []( auto const& a ) {
                return static_cast< bool >( a );
        } ) );
        CHECK( !token.try_associate() );

        all.pop_back();
        all.push_back( token.try_associate() );
        CHECK( all.back() );
        CHECK( !token.try_associate() );

        all.clear();
        auto op = scope.join().connect( sc_recv<>{ &log, "join", core.sched() } );
        op.start();
        CHECK( log == sc_log{ "join value" } );
}

TEST_CASE_TEMPLATE(
    "counting scopes - a join destroyed while it waits is never completed",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        task_core core;
        sc_log    log;
        op_slot   slot;

        Scope scope;
        auto  x = scope.get_token().try_associate();

        slot.emplace_from( [&] {
                    return scope.join().connect( sc_recv<>{ &log, "a", core.sched() } );
            } )
            .start();
        auto b = scope.join().connect( sc_recv<>{ &log, "b", core.sched() } );

        SUBCASE( "the only one" )
        {
                slot.destroy();
                x = {};
                CHECK( core.idle() );
                CHECK( log.empty() );

                // Nobody has joined the scope yet
                CHECK( scope.get_token().try_associate() );
                b.start();
                CHECK( log == sc_log{ "b value" } );
        }
        SUBCASE( "one of two" )
        {
                b.start();
                slot.destroy();
                x = {};
                CHECK( core.run_once() );
                CHECK( log == sc_log{ "b value" } );
        }
        SUBCASE( "after its turn on the scheduler was requested" )
        {
                x = {};
                CHECK( !core.idle() );
                slot.destroy();
                CHECK( log.empty() );
        }
        CHECK( core.idle() );
        CHECK( slot.untouched() );
        CHECK( !scope.get_token().try_associate() );
}

TEST_CASE_TEMPLATE(
    "counting scopes - a join's receiver may destroy the operation and the scope",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        task_core           core;
        sc_log              log;
        inplace_stop_source stop;
        op_slot             scope_slot;
        op_slot             a_slot;
        op_slot             b_slot;

        auto& scope = scope_slot.emplace_from( sc_make_scope< Scope > );

        SUBCASE( "inside start()" )
        {
                a_slot
                    .emplace_from( [&] {
                            return scope.join().connect(
                                sc_recv<>{
                                    &log, "a", core.sched(), {}, { &a_slot, &scope_slot } } );
                    } )
                    .start();
                CHECK( log == sc_log{ "a value" } );
        }
        SUBCASE( "on the scheduler" )
        {
                auto x = scope.get_token().try_associate();
                a_slot
                    .emplace_from( [&] {
                            return scope.join().connect(
                                sc_recv<>{
                                    &log,
                                    "a",
                                    core.sched(),
                                    stop.get_token(),
                                    { &scope_slot, &a_slot } } );
                    } )
                    .start();
                x = {};
                SUBCASE( "with a value" )
                {
                        CHECK( core.run_once() );
                        CHECK( log == sc_log{ "a value" } );
                }
                SUBCASE( "stopped" )
                {
                        stop.request_stop();
                        CHECK( core.run_once() );
                        CHECK( log == sc_log{ "a stopped" } );
                }
        }
        SUBCASE( "inside the release of the last association, with another join waiting" )
        {
                auto  x = scope.get_token().try_associate();
                auto& b = b_slot.emplace_from( [&] {
                        return scope.join().connect( sc_recv{ &log, "b", inline_scheduler{} } );
                } );
                a_slot
                    .emplace_from( [&] {
                            return scope.join().connect(
                                sc_recv{
                                    &log,
                                    "a",
                                    inline_scheduler{},
                                    {},
                                    { &scope_slot, &b_slot, &a_slot } } );
                    } )
                    .start();
                b.start();
                x = {};
                CHECK( log == sc_log{ "a value" } );
        }
        SUBCASE( "inside the release of the last association, with an error" )
        {
                auto x = scope.get_token().try_associate();
                a_slot
                    .emplace_from( [&] {
                            return scope.join().connect(
                                sc_recv{
                                    &log,
                                    "a",
                                    co_failing_sched{ 6 },
                                    {},
                                    { &scope_slot, &a_slot } } );
                    } )
                    .start();
                x = {};
                CHECK( log == sc_log{ "a error" } );
        }
        CHECK( core.idle() );
        CHECK( scope_slot.untouched() );
        CHECK( a_slot.untouched() );
}

template < typename CFG >
static task< void, CFG > sc_joins( task_ctx& /*ctx*/, simple_counting_scope& scope, sc_log& log )
{
        log.push_back( "waits" );
        co_await scope.join();
        log.push_back( "joined" );
}

TEST_CASE_TEMPLATE(
    "simple_counting_scope - a task awaits join",
    CFG,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem            mem;
        task_ctx              ctx{ mem };
        sc_log                log;
        op_slot               slot;
        simple_counting_scope scope;
        auto                  x = scope.get_token().try_associate();

        slot.emplace_from( [&] {
                    return sc_joins< CFG >( ctx, scope, log )
                        .connect( self_destroying_recv{ &log, &slot } );
            } )
            .start();
        CHECK( ctx.core.run_once() );
        CHECK( log == sc_log{ "waits" } );
        CHECK( ctx.core.idle() );

        SUBCASE( "until the last association is gone" )
        {
                x = {};
                CHECK( log == sc_log{ "waits" } );
                CHECK( ctx.core.run_once() );  // the turn that join() asked for
                CHECK( ctx.core.run_once() );  // the task goes on
                CHECK( log == sc_log{ "waits", "joined", "value" } );
        }
        SUBCASE( "and is destroyed meanwhile" )
        {
                slot.destroy();
                x = {};
                CHECK( log == sc_log{ "waits" } );

                auto again = scope.join().connect( sc_recv<>{ &log, "again", ctx.core.sched() } );
                again.start();
                CHECK( log == sc_log{ "waits", "again value" } );
        }
        CHECK( ctx.core.idle() );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

// -----------------------------------------------------------------------
// counting_scope

struct cs_op_base
{
        virtual void value( int& v )        = 0;
        virtual void error( std::string e ) = 0;
        virtual void stop()                 = 0;

protected:
        ~cs_op_base() = default;
};

/// The operation that waits, for the test to complete.
struct cs_ctl
{
        cs_op_base* op     = nullptr;
        int         starts = 0;
};

/// Work that waits until the test completes it. When its receiver can be stopped, a stop request
/// completes it at once.
struct cs_work
{
        using sender_concept = sender_t;

        template < typename Env >
        static constexpr bool _stoppable = !unstoppable_token< _stop_token_of_t< Env > >;

        template < typename Env >
        auto get_completion_signatures( Env&& /*env*/ ) const noexcept
        {
                using sigs_t =
                    completion_signatures< set_value_t( int& ), set_error_t( std::string ) >;
                if constexpr ( _stoppable< Env > )
                        return _sigs_merge_t< sigs_t, completion_signatures< set_stopped_t() > >{};
                else
                        return sigs_t{};
        }

        template < typename R >
        struct op_t final : cs_op_base
        {
                using operation_state_concept = operation_state_t;

                struct on_stop
                {
                        op_t* op;

                        void operator()() const noexcept
                        {
                                op->stop();
                        }
                };

                op_t( cs_ctl* c, R r )
                  : ctl( c )
                  , recv( std::move( r ) )
                {
                }

                op_t( op_t const& )            = delete;
                op_t& operator=( op_t const& ) = delete;

                ~op_t()
                {
                        if ( ctl->op == this )
                                ctl->op = nullptr;
                }

                void start()
                {
                        ++ctl->starts;
                        ctl->op = this;
                        if constexpr ( _stoppable< env_type< R > > ) {
                                inplace_stop_token token = get_stop_token( ecor::get_env( recv ) );
                                if ( token.stop_requested() )
                                        stop();
                                else
                                        cb.emplace( token, on_stop{ this } );
                        }
                }

                void value( int& v ) override
                {
                        finish();
                        recv.set_value( v );
                }

                void error( std::string e ) override
                {
                        finish();
                        recv.set_error( std::move( e ) );
                }

                void stop() override
                {
                        finish();
                        if constexpr ( _stoppable< env_type< R > > )
                                recv.set_stopped();
                }

                void finish()
                {
                        cb.reset();
                        ctl->op = nullptr;
                }

                cs_ctl*                                           ctl;
                R                                                 recv;
                std::optional< inplace_stop_callback< on_stop > > cb;
        };

        template < receiver R >
        op_t< R > connect( R r ) const
        {
                return { ctl, std::move( r ) };
        }

        cs_ctl* ctl;
};

/// Logs its completion, with the address of a value, and then destroys what is in `slots`.
template < typename Env >
struct cs_recv
{
        using receiver_concept = receiver_t;

        sc_log*                 log;
        Env                     env{};
        int**                   value = nullptr;
        std::vector< op_slot* > slots{};

        void set_value( int& v )
        {
                if ( value )
                        *value = &v;
                _finish( "value" );
        }

        void set_value()
        {
                _finish( "value" );
        }

        void set_error( std::string const& e )
        {
                _finish( "error " + e );
        }

        void set_error( task_error /*e*/ )
        {
                _finish( "task error" );
        }

        void set_stopped()
        {
                _finish( "stopped" );
        }

        [[nodiscard]] Env get_env() const noexcept
        {
                return env;
        }

        void _finish( std::string completion )
        {
                log->push_back( std::move( completion ) );
                auto to_destroy = std::move( slots );
                for ( op_slot* s : to_destroy )
                        s->destroy();
        }
};

using cs_stop_env = stop_token_env< inplace_stop_token >;

static auto cs_wrap( counting_scope& scope, cs_ctl& ctl )
{
        return scope.get_token().wrap( cs_work{ &ctl } );
}

TEST_CASE( "counting_scope - concepts and completion signatures" )
{
        using token_t   = counting_scope::token;
        using assoc_t   = decltype( std::declval< token_t const& >().try_associate() );
        using wrapped_t = decltype( std::declval< token_t const& >().wrap( cs_work{} ) );
        using join_t    = decltype( std::declval< counting_scope& >().join() );
        using sigs_t    = completion_signatures<
            set_value_t( int& ),
            set_error_t( std::string ),
            set_stopped_t() >;

        static_assert( scope_association< assoc_t > );
        static_assert( scope_token< token_t > );
        static_assert( !std::move_constructible< counting_scope > );
        static_assert(
            counting_scope::max_associations == simple_counting_scope::max_associations );

        static_assert( sender< wrapped_t > );
        static_assert( std::same_as< _sender_completions_t< wrapped_t, empty_env >, sigs_t > );
        static_assert( std::same_as< _sender_completions_t< wrapped_t, cs_stop_env >, sigs_t > );
        static_assert( std::same_as<
                       _sender_completions_t< join_t, sc_env< inline_scheduler > >,
                       completion_signatures< set_value_t() > > );

        // Nothing is added around work whose receiver cannot be stopped, but the scope's token
        using plain_recv_t = cs_recv< empty_env >;
        static_assert( std::same_as<
                       connect_type< wrapped_t, plain_recv_t >,
                       connect_type< cs_work, wrapped_t::_recv< plain_recv_t > > > );
        static_assert(
            sizeof( wrapped_t::_recv< plain_recv_t > ) ==
            sizeof( plain_recv_t ) + sizeof( inplace_stop_token ) );
}

/// Copying it may throw, moving it does not.
struct cs_throwing_copy : cs_work
{
        cs_throwing_copy( cs_throwing_copy const& ) noexcept( false );
        cs_throwing_copy( cs_throwing_copy&& ) noexcept = default;
};

TEST_CASE( "counting_scope - wrap() throws only what copying the sender throws" )
{
        using token_t = counting_scope::token;
        static_assert( noexcept(
            std::declval< token_t const& >().wrap( std::declval< cs_throwing_copy >() ) ) );
        static_assert( !noexcept(
            std::declval< token_t const& >().wrap( std::declval< cs_throwing_copy& >() ) ) );
}

TEST_CASE( "counting_scope - a wrapped sender completes where the sender does" )
{
        task_core      core;
        counting_scope scope;
        auto           s = scope.get_token().wrap( ecor::schedule( core.sched() ) );
        CHECK( get_completion_scheduler< set_value_t >( ecor::get_env( s ) ) == core.sched() );
}

struct cs_sched_env
{
        task_core_scheduler sch;

        [[nodiscard]] task_core_scheduler query( get_start_scheduler_t /*tag*/ ) const noexcept
        {
                return sch;
        }
};

struct cs_const_env_recv : cs_recv< cs_stop_env >
{
        // NOLINTNEXTLINE(readability-const-return-type)
        [[nodiscard]] cs_stop_env const get_env() const noexcept
        {
                return env;
        }
};

TEST_CASE( "counting_scope - the work gets the environment its signatures were computed for" )
{
        using wrapped_t = _stop_when< cs_work >;
        using child_r_t = _stop_when_op< cs_work, cs_const_env_recv >::_child_r;
        static_assert( std::same_as< env_type< cs_const_env_recv >, cs_stop_env const > );
        static_assert( std::same_as<
                       env_type< child_r_t >,
                       wrapped_t::_env_t< env_type< cs_const_env_recv > > > );
}

TEST_CASE( "counting_scope - the work sees the rest of the receiver's environment" )
{
        task_core             core;
        sc_log                log;
        counting_scope        scope;
        simple_counting_scope inner;
        auto                  x = inner.get_token().try_associate();

        auto check = [&]< typename Env >( Env env ) {
                auto op =
                    scope.get_token().wrap( inner.join() ).connect( cs_recv< Env >{ &log, env } );
                op.start();
                x = {};
                CHECK( log.empty() );
                CHECK( core.run_once() );
                CHECK( log == sc_log{ "value" } );
        };
        SUBCASE( "receiver that cannot be stopped" )
        {
                check( cs_sched_env{ core.sched() } );
        }
        SUBCASE( "receiver that can" )
        {
                check( sc_env< task_core_scheduler >{ core.sched() } );
        }
        CHECK( core.idle() );
}

TEST_CASE( "counting_scope - request_stop() stops work whose receiver cannot be stopped" )
{
        cs_ctl         ctl;
        sc_log         log;
        counting_scope scope;

        auto op = cs_wrap( scope, ctl ).connect( cs_recv< empty_env >{ &log } );
        op.start();
        CHECK( ctl.op );
        CHECK( log.empty() );

        scope.request_stop();
        CHECK( log == sc_log{ "stopped" } );
        scope.request_stop();
        CHECK( log == sc_log{ "stopped" } );
}

TEST_CASE( "counting_scope - the scope and the receiver can both stop the work" )
{
        cs_ctl              ctl;
        sc_log              log;
        inplace_stop_source stop;
        counting_scope      scope;

        auto op =
            cs_wrap( scope, ctl ).connect( cs_recv< cs_stop_env >{ &log, { stop.get_token() } } );
        op.start();
        CHECK( ctl.op );
        CHECK( log.empty() );

        SUBCASE( "the scope" )
        {
                scope.request_stop();
        }
        SUBCASE( "the receiver" )
        {
                stop.request_stop();
        }
        SUBCASE( "the scope, then the receiver" )
        {
                scope.request_stop();
                CHECK( log == sc_log{ "stopped" } );
                stop.request_stop();
        }
        SUBCASE( "the receiver, then the scope" )
        {
                stop.request_stop();
                CHECK( log == sc_log{ "stopped" } );
                scope.request_stop();
        }
        CHECK( log == sc_log{ "stopped" } );
}

TEST_CASE( "counting_scope - work started after a stop request is stopped at once" )
{
        cs_ctl              ctl;
        sc_log              log;
        inplace_stop_source stop;
        counting_scope      scope;

        SUBCASE( "of the scope, with a receiver that cannot be stopped" )
        {
                auto op = cs_wrap( scope, ctl ).connect( cs_recv< empty_env >{ &log } );
                scope.request_stop();
                CHECK( log.empty() );
                op.start();
        }
        SUBCASE( "with one that can" )
        {
                auto op = cs_wrap( scope, ctl )
                              .connect( cs_recv< cs_stop_env >{ &log, { stop.get_token() } } );
                SUBCASE( "of the scope" )
                {
                        scope.request_stop();
                }
                SUBCASE( "of the receiver" )
                {
                        stop.request_stop();
                }
                SUBCASE( "of both" )
                {
                        scope.request_stop();
                        stop.request_stop();
                }
                CHECK( log.empty() );
                op.start();
        }
        CHECK( ctl.starts == 1 );
        CHECK( log == sc_log{ "stopped" } );
}

template < typename Env >
static void cs_check_result( Env env, inplace_stop_source& stop )
{
        cs_ctl         ctl;
        sc_log         log;
        counting_scope scope;
        int            v    = 7;
        int*           seen = nullptr;

        auto op = cs_wrap( scope, ctl ).connect( cs_recv< Env >{ &log, env, &seen } );
        op.start();
        REQUIRE( ctl.op );

        sc_log expected;
        SUBCASE( "a value" )
        {
                ctl.op->value( v );
                CHECK( seen == &v );
                expected = { "value" };
        }
        SUBCASE( "an error" )
        {
                ctl.op->error( "e" );
                expected = { "error e" };
        }
        CHECK( log == expected );
        scope.request_stop();
        stop.request_stop();
        CHECK( log == expected );
}

TEST_CASE( "counting_scope - the result arrives unchanged, and no stop follows it" )
{
        inplace_stop_source stop;
        SUBCASE( "receiver that cannot be stopped" )
        {
                cs_check_result( empty_env{}, stop );
        }
        SUBCASE( "receiver that can" )
        {
                cs_check_result( cs_stop_env{ stop.get_token() }, stop );
        }
}

/// Can be stopped, though nobody does, and counts the callbacks registered with it.
struct cs_counting_token
{
        template < typename F >
        struct callback_type
        {
                explicit callback_type( cs_counting_token t, auto&& /*f*/ ) noexcept
                  : live( t.live )
                {
                        ++*live;
                }

                callback_type( callback_type const& )            = delete;
                callback_type& operator=( callback_type const& ) = delete;

                ~callback_type()
                {
                        --*live;
                }

                int* live;
        };

        [[nodiscard]] static bool stop_requested() noexcept
        {
                return false;
        }

        [[nodiscard]] static bool stop_possible() noexcept
        {
                return true;
        }

        bool operator==( cs_counting_token const& ) const noexcept = default;

        int* live = nullptr;
};

/// Logs how many callbacks its token has when it is completed.
struct cs_counting_recv
{
        using receiver_concept = receiver_t;

        std::vector< int >* at_completion;
        cs_counting_token   token;

        void set_value( int& /*v*/ )
        {
                at_completion->push_back( *token.live );
        }

        void set_error( std::string const& /*e*/ )
        {
                at_completion->push_back( *token.live );
        }

        void set_stopped()
        {
                at_completion->push_back( *token.live );
        }

        [[nodiscard]] stop_token_env< cs_counting_token > get_env() const noexcept
        {
                return { token };
        }
};

TEST_CASE( "counting_scope - no callback is left on the receiver's token when it completes" )
{
        cs_ctl             ctl;
        std::vector< int > at_completion;
        int                live = 0;
        int                v    = 7;
        counting_scope     scope;

        auto op = cs_wrap( scope, ctl ).connect( cs_counting_recv{ &at_completion, { &live } } );
        CHECK( live == 0 );
        op.start();
        CHECK( live == 1 );

        SUBCASE( "with a value" )
        {
                ctl.op->value( v );
        }
        SUBCASE( "with an error" )
        {
                ctl.op->error( "e" );
        }
        SUBCASE( "stopped" )
        {
                scope.request_stop();
        }
        CHECK( at_completion == std::vector< int >{ 0 } );
}

TEST_CASE( "counting_scope - an operation destroyed early leaves both stop sources" )
{
        cs_ctl              ctl;
        sc_log              log;
        op_slot             slot;
        inplace_stop_source stop;
        counting_scope      scope;

        auto& op = slot.emplace_from( [&] {
                return cs_wrap( scope, ctl )
                    .connect( cs_recv< cs_stop_env >{ &log, { stop.get_token() } } );
        } );
        SUBCASE( "before start()" )
        {
        }
        SUBCASE( "while it waits" )
        {
                op.start();
        }
        slot.destroy();
        scope.request_stop();
        stop.request_stop();
        CHECK( log.empty() );
        CHECK( slot.untouched() );
}

template < typename Env >
static void cs_check_destroy( Env env, inplace_stop_source& stop )
{
        cs_ctl  ctl;
        sc_log  log;
        op_slot slot;
        op_slot scope_slot;
        int     v = 7;

        auto& scope = scope_slot.emplace_from( sc_make_scope< counting_scope > );
        auto& op    = slot.emplace_from( [&] {
                return cs_wrap( scope, ctl )
                    .connect( cs_recv< Env >{ &log, env, nullptr, { &slot, &scope_slot } } );
        } );

        SUBCASE( "with a value" )
        {
                op.start();
                ctl.op->value( v );
                CHECK( log == sc_log{ "value" } );
        }
        SUBCASE( "with an error" )
        {
                op.start();
                ctl.op->error( "e" );
                CHECK( log == sc_log{ "error e" } );
        }
        SUBCASE( "stopped by the scope" )
        {
                op.start();
                scope.request_stop();
                CHECK( log == sc_log{ "stopped" } );
        }
        SUBCASE( "stopped by the scope before start()" )
        {
                scope.request_stop();
                op.start();
                CHECK( log == sc_log{ "stopped" } );
        }
        if constexpr ( !std::same_as< Env, empty_env > ) {
                SUBCASE( "stopped by the receiver" )
                {
                        op.start();
                        stop.request_stop();
                        CHECK( log == sc_log{ "stopped" } );
                }
                SUBCASE( "stopped by the receiver before start()" )
                {
                        stop.request_stop();
                        op.start();
                        CHECK( log == sc_log{ "stopped" } );
                }
        }
        stop.request_stop();
        CHECK( log.size() == 1 );
        CHECK( slot.untouched() );
        CHECK( scope_slot.untouched() );
}

TEST_CASE( "counting_scope - a receiver may destroy the operation and the scope" )
{
        inplace_stop_source stop;
        SUBCASE( "receiver that cannot be stopped" )
        {
                cs_check_destroy( empty_env{}, stop );
        }
        SUBCASE( "receiver that can" )
        {
                cs_check_destroy( cs_stop_env{ stop.get_token() }, stop );
        }
}

template < typename CFG >
static task< void, CFG > cs_task( task_ctx& /*ctx*/, cs_ctl& ctl, sc_log& log )
{
        log.push_back( "waits" );
        co_await ( cs_work{ &ctl } | ecor::let_error( []( std::string const& ) {
                           return ecor::just_stopped();
                   } ) );
        log.push_back( "got a value" );
}

template < typename CFG, typename Env >
static void cs_check_task( Env env )
{
        poison_mem     mem;
        task_ctx       ctx{ mem };
        cs_ctl         ctl;
        sc_log         log;
        op_slot        slot;
        counting_scope scope;
        int            v = 7;

        slot.emplace_from( [&] {
                    return scope.get_token()
                        .wrap( cs_task< CFG >( ctx, ctl, log ) )
                        .connect( cs_recv< Env >{ &log, env, nullptr, { &slot } } );
            } )
            .start();
        CHECK( ctx.core.run_once() );
        CHECK( ctx.core.idle() );
        CHECK( log == sc_log{ "waits" } );

        SUBCASE( "stopped" )
        {
                scope.request_stop();
                CHECK( ctx.core.idle() );
                CHECK( log == sc_log{ "waits", "stopped" } );
        }
        SUBCASE( "finished" )
        {
                REQUIRE( ctl.op );
                ctl.op->value( v );
                CHECK( ctx.core.run_once() );
                CHECK( ctx.core.idle() );
                CHECK( log == sc_log{ "waits", "got a value", "value" } );
                scope.request_stop();
                CHECK( log.size() == 3 );
        }
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

TEST_CASE_TEMPLATE( "counting_scope - a task in the scope", CFG, task_default_cfg, _owning_cfg )
{
        inplace_stop_source stop;
        SUBCASE( "receiver that cannot be stopped" )
        {
                cs_check_task< CFG >( empty_env{} );
        }
        SUBCASE( "receiver that can" )
        {
                cs_check_task< CFG >( cs_stop_env{ stop.get_token() } );
        }
}

TEST_CASE( "counting_scope - join waits for the associations of stopped work" )
{
        task_core      core;
        cs_ctl         ctl_a, ctl_b;
        sc_log         log, join_log;
        counting_scope scope;
        auto           token = scope.get_token();

        auto x = token.try_associate();
        auto y = token.try_associate();
        auto a = cs_wrap( scope, ctl_a ).connect( cs_recv< empty_env >{ &log } );
        auto b = cs_wrap( scope, ctl_b ).connect( cs_recv< empty_env >{ &log } );
        a.start();
        b.start();
        auto join = scope.join().connect( sc_recv<>{ &join_log, "join", core.sched() } );
        join.start();

        scope.request_stop();
        CHECK( log == sc_log{ "stopped", "stopped" } );
        CHECK( core.idle() );

        x = {};
        CHECK( core.idle() );
        y = {};
        CHECK( join_log.empty() );
        CHECK( core.run_once() );
        CHECK( join_log == sc_log{ "join value" } );
        CHECK( core.idle() );
}

TEST_CASE( "counting_scope - request_stop() leaves the scope open" )
{
        task_core      core;
        sc_log         log;
        counting_scope scope;
        auto           token = scope.get_token();

        scope.request_stop();
        CHECK( token.try_associate() );
        scope.close();
        CHECK( !token.try_associate() );

        auto join = scope.join().connect( sc_recv<>{ &log, "join", core.sched() } );
        join.start();
        CHECK( log == sc_log{ "join value" } );
}


// -----------------------------------------------------------------------
// associate

/// Checks, whenever an instance is destroyed, that nobody has joined the scope yet.
struct as_guest
{
        bool const* joined;
        int*        live;

        as_guest( bool const& j, int& l )
          : joined( &j )
          , live( &l )
        {
                ++*live;
        }

        as_guest( as_guest const& other )
          : joined( other.joined )
          , live( other.live )
        {
                ++*live;
        }

        as_guest& operator=( as_guest const& ) = delete;

        ~as_guest()
        {
                CHECK( !*joined );
                --*live;
        }
};

/// `cs_work` that keeps an `as_guest`, as does its operation. Its `connect()` may throw.
struct as_work
{
        using sender_concept = sender_t;

        template < typename R >
        struct op_t
        {
                using operation_state_concept = operation_state_t;

                void start()
                {
                        op.start();
                }

                as_guest           guest;
                cs_work::op_t< R > op;
        };

        template < typename Env >
        auto get_completion_signatures( Env&& env ) const noexcept
        {
                return work.get_completion_signatures( (Env&&) env );
        }

        template < receiver R >
        op_t< R > connect( R r ) const
        {
                if ( throws )
                        throw std::runtime_error{ "connect" };
                return { guest, work.connect( std::move( r ) ) };
        }

        cs_work  work;
        as_guest guest;
        bool     throws = false;
};

/// The receiver of a `join()` that completes inside the release of the last association.
struct as_join_recv
{
        using receiver_concept = receiver_t;

        bool*    joined;
        op_slot* scope = nullptr;

        void set_value()
        {
                *joined = true;
                if ( scope )
                        scope->destroy();
        }

        [[nodiscard]] auto get_env() const noexcept
        {
                return as_env{};
        }

        struct as_env
        {
                [[nodiscard]] inline_scheduler query( get_start_scheduler_t /*tag*/ ) const noexcept
                {
                        return {};
                }
        };
};

using as_recv = cs_recv< empty_env >;

/// A scope token whose `try_associate()` throws.
struct as_throwing_token
{
        [[nodiscard]] _association_t< simple_counting_scope::token > try_associate() const
        {
                throw std::runtime_error{ "try_associate" };
        }

        template < sender S >
        [[nodiscard]] S wrap( S s ) const
        {
                return s;
        }
};

/// An association that is always empty, and whose default constructor throws.
struct as_no_association
{
        as_no_association()
        {
                throw std::runtime_error{ "association" };
        }

        explicit as_no_association( unit /*tag*/ ) noexcept
        {
        }

        as_no_association( as_no_association&& ) noexcept            = default;
        as_no_association& operator=( as_no_association&& ) noexcept = default;

        explicit operator bool() const noexcept
        {
                return false;
        }

        [[nodiscard]] as_no_association try_associate() const noexcept
        {
                return as_no_association{ unit{} };
        }
};

/// A scope token that refuses, with an `as_no_association`.
struct as_refusing_token
{
        [[nodiscard]] as_no_association try_associate() const noexcept
        {
                return as_no_association{ unit{} };
        }

        template < sender S >
        [[nodiscard]] S wrap( S s ) const
        {
                return s;
        }
};

/// `as_work` whose copy constructor throws.
struct as_uncopied_work : as_work
{
        explicit as_uncopied_work( as_work w )
          : as_work( std::move( w ) )
        {
        }

        as_uncopied_work( as_uncopied_work&& ) = default;

        as_uncopied_work( as_uncopied_work const& other )
          : as_work( other )
        {
                throw std::runtime_error{ "copy" };
        }
};

TEST_CASE_TEMPLATE(
    "associate - completion signatures, type and size",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        using token_t = Scope::token;
        using result_t =
            decltype( ecor::associate( std::declval< cs_work >(), std::declval< token_t >() ) );
        using piped_t =
            decltype( std::declval< cs_work >() | ecor::associate( std::declval< token_t >() ) );
        using wrapped_t = std::remove_cvref_t< decltype( std::declval< token_t const& >().wrap(
            std::declval< cs_work >() ) ) >;
        using sigs_t    = completion_signatures<
            set_value_t( int& ),
            set_error_t( std::string ),
            set_stopped_t() >;

        static_assert( sender< result_t > );
        static_assert( std::same_as< result_t, piped_t > );
        static_assert( std::same_as< _sender_completions_t< result_t, empty_env >, sigs_t > );
        static_assert( std::same_as< _sender_completions_t< result_t, cs_stop_env >, sigs_t > );
        static_assert( std::same_as< env_type< result_t >, empty_env > );
        static_assert(
            sizeof( connect_type< result_t, as_recv > ) ==
            sizeof( connect_type< wrapped_t, as_recv > ) + sizeof( void* ) );
        static_assert( std::copy_constructible< result_t > );

        // Copying needs a sender that can be copied
        using task_t = decltype( ecor::associate(
            std::declval< task< void > >(), std::declval< token_t >() ) );
        static_assert( std::move_constructible< task_t > );
        static_assert( !std::copy_constructible< task_t > );
}

TEST_CASE( "associate - a sender counts from the call on, until it is destroyed" )
{
        task_core             core;
        cs_ctl                ctl;
        sc_log                log;
        simple_counting_scope scope;
        auto join = scope.join().connect( sc_recv<>{ &log, "join", core.sched() } );
        {
                auto s = ecor::associate( cs_work{ &ctl }, scope.get_token() );
                join.start();
                CHECK( core.idle() );
        }
        CHECK( log.empty() );
        CHECK( core.run_once() );
        CHECK( log == sc_log{ "join value" } );
        CHECK( ctl.starts == 0 );
}

TEST_CASE( "associate - the work completes unchanged and counts until its operation is destroyed" )
{
        task_core             core;
        cs_ctl                ctl;
        sc_log                log, join_log;
        op_slot               slot;
        inplace_stop_source   stop;
        simple_counting_scope scope;
        int                   v    = 7;
        int*                  seen = nullptr;

        auto& op   = slot.emplace_from( [&] {
                return ecor::associate( cs_work{ &ctl }, scope.get_token() )
                    .connect( cs_recv< cs_stop_env >{ &log, { stop.get_token() }, &seen } );
        } );
        auto  join = scope.join().connect( sc_recv<>{ &join_log, "join", core.sched() } );
        join.start();
        op.start();
        REQUIRE( ctl.op );
        CHECK( log.empty() );

        SUBCASE( "a value" )
        {
                ctl.op->value( v );
                CHECK( log == sc_log{ "value" } );
                CHECK( seen == &v );
        }
        SUBCASE( "an error" )
        {
                ctl.op->error( "e" );
                CHECK( log == sc_log{ "error e" } );
        }
        SUBCASE( "a stop" )
        {
                stop.request_stop();
                CHECK( log == sc_log{ "stopped" } );
        }
        CHECK( core.idle() );
        slot.destroy();
        CHECK( join_log.empty() );
        CHECK( core.run_once() );
        CHECK( join_log == sc_log{ "join value" } );
        CHECK( log.size() == 1 );
}

TEST_CASE_TEMPLATE(
    "associate - refused work is destroyed at once and completes stopped",
    Scope,
    simple_counting_scope,
    counting_scope )
{
        cs_ctl ctl;
        sc_log log;
        bool   joined = false;
        int    live   = 0;
        Scope  scope;
        auto   join = scope.join().connect( as_join_recv{ &joined } );

        SUBCASE( "closed" )
        {
                scope.close();
        }
        SUBCASE( "joined" )
        {
                join.start();
                CHECK( joined );
                joined = false;
        }

        as_work    work{ { &ctl }, { joined, live } };
        auto const before = live;
        auto       s      = ecor::associate( std::move( work ), scope.get_token() );
        CHECK( live == before );
        auto op = std::move( s ).connect( as_recv{ &log } );
        CHECK( live == before );
        CHECK( log.empty() );
        op.start();
        CHECK( log == sc_log{ "stopped" } );
        CHECK( ctl.starts == 0 );
}

TEST_CASE( "associate - work associated before close() still runs" )
{
        cs_ctl                ctl;
        sc_log                log;
        bool                  joined = false;
        int                   v      = 7;
        simple_counting_scope scope;
        auto                  join = scope.join().connect( as_join_recv{ &joined } );
        {
                auto s = ecor::associate( cs_work{ &ctl }, scope.get_token() );
                scope.close();
                auto op = std::move( s ).connect( as_recv{ &log } );
                op.start();
                REQUIRE( ctl.op );
                ctl.op->value( v );
                CHECK( log == sc_log{ "value" } );
                join.start();
                CHECK( !joined );
        }
        CHECK( joined );
}

TEST_CASE( "associate - a moved-from sender has no association, and a copy has its own" )
{
        cs_ctl                ctl;
        sc_log                log;
        bool                  joined = false;
        simple_counting_scope scope;
        auto                  join = scope.join().connect( as_join_recv{ &joined } );

        using s_t = decltype( ecor::associate( cs_work{}, scope.get_token() ) );
        std::optional< s_t > a;
        a.emplace( ecor::associate( cs_work{ &ctl }, scope.get_token() ) );

        SUBCASE( "moved" )
        {
                std::optional< s_t > b{ std::move( *a ) };
                join.start();
                auto op = std::move( *a ).connect( as_recv{ &log } );  // NOLINT
                op.start();
                CHECK( log == sc_log{ "stopped" } );
                CHECK( ctl.starts == 0 );
                a.reset();
                CHECK( !joined );
                b.reset();
        }
        SUBCASE( "copied" )
        {
                std::optional< s_t > b{ *a };
                join.start();
                a.reset();
                CHECK( !joined );
                b.reset();
        }
        SUBCASE( "copied after close()" )
        {
                scope.close();
                std::optional< s_t > b{ *a };
                join.start();
                auto op = std::move( *b ).connect( as_recv{ &log } );
                op.start();
                CHECK( log == sc_log{ "stopped" } );
                CHECK( !joined );
                a.reset();
        }
        SUBCASE( "connected as an lvalue" )
        {
                op_slot slot;
                slot.emplace_from( [&] {
                            return a->connect( as_recv{ &log } );
                    } )
                    .start();
                CHECK( ctl.starts == 1 );
                join.start();
                a.reset();
                CHECK( !joined );
                slot.destroy();
        }
        CHECK( joined );
}

TEST_CASE( "associate - request_stop() of a counting_scope reaches the work" )
{
        cs_ctl              ctl;
        sc_log              log;
        inplace_stop_source stop;
        counting_scope      scope;

        auto check = [&]< typename Env >( Env env ) {
                auto op = ( cs_work{ &ctl } | ecor::associate( scope.get_token() ) )
                              .connect( cs_recv< Env >{ &log, env } );
                op.start();
                CHECK( log.empty() );
                scope.request_stop();
                CHECK( log == sc_log{ "stopped" } );
        };
        SUBCASE( "receiver that cannot be stopped" )
        {
                check( empty_env{} );
        }
        SUBCASE( "receiver that can" )
        {
                check( cs_stop_env{ stop.get_token() } );
        }
        CHECK( ctl.starts == 1 );

        auto join = scope.join().connect( sc_recv{ &log, "join", inline_scheduler{} } );
        join.start();
        CHECK( log == sc_log{ "stopped", "join value" } );
}

TEST_CASE( "associate - the work is destroyed before the scope is joined" )
{
        cs_ctl                ctl;
        sc_log                log;
        bool                  joined = false;
        int                   live   = 0;
        op_slot               slot;
        simple_counting_scope scope;
        auto                  join = scope.join().connect( as_join_recv{ &joined } );

        auto make = [&] {
                return ecor::associate( as_work{ { &ctl }, { joined, live } }, scope.get_token() );
        };
        using s_t = decltype( make() );

        SUBCASE( "a sender" )
        {
                std::optional< s_t > s;
                s.emplace( make() );
                CHECK( live == 1 );
                join.start();
                s.reset();
        }
        SUBCASE( "a moved sender" )
        {
                std::optional< s_t > a;
                a.emplace( make() );
                std::optional< s_t > b{ std::move( *a ) };
                CHECK( live == 1 );
                join.start();
                b.reset();
                CHECK( joined );
        }
        SUBCASE( "an operation" )
        {
                auto& op = slot.emplace_from( [&] {
                        return make().connect( as_recv{ &log } );
                } );
                CHECK( live == 1 );
                join.start();
                SUBCASE( "not started" )
                {
                }
                SUBCASE( "waiting" )
                {
                        op.start();
                }
                slot.destroy();
        }
        CHECK( joined );
        CHECK( live == 0 );
        CHECK( log.empty() );
}

TEST_CASE( "associate - a receiver may destroy the operation, and with it the scope" )
{
        cs_ctl  ctl;
        sc_log  log;
        bool    joined = false;
        int     live   = 0;
        int     v      = 7;
        op_slot slot;
        op_slot scope_slot;

        auto& scope = scope_slot.emplace_from( sc_make_scope< counting_scope > );
        auto  join  = scope.join().connect( as_join_recv{ &joined, &scope_slot } );
        auto  make  = [&]() -> auto& {
                return slot.emplace_from( [&] {
                        return ecor::associate(
                                   as_work{ { &ctl }, { joined, live } }, scope.get_token() )
                            .connect( as_recv{ &log, {}, nullptr, { &slot } } );
                } );
        };

        SUBCASE( "with a value" )
        {
                make().start();
                join.start();
                ctl.op->value( v );
                CHECK( log == sc_log{ "value" } );
        }
        SUBCASE( "with an error" )
        {
                make().start();
                join.start();
                ctl.op->error( "e" );
                CHECK( log == sc_log{ "error e" } );
        }
        SUBCASE( "stopped by the scope" )
        {
                make().start();
                join.start();
                scope.request_stop();
                CHECK( log == sc_log{ "stopped" } );
        }
        SUBCASE( "refused" )
        {
                scope.close();
                make().start();
                CHECK( log == sc_log{ "stopped" } );
                CHECK( !joined );
                join.start();
        }
        CHECK( joined );
        CHECK( live == 0 );
        CHECK( slot.untouched() );
        CHECK( scope_slot.untouched() );
}

template < typename CFG >
static task< void, CFG >
as_parent( task_ctx& ctx, simple_counting_scope& scope, cs_ctl& ctl, sc_log& log )
{
        co_await ecor::associate( cs_task< CFG >( ctx, ctl, log ), scope.get_token() );
        log.push_back( "child done" );
        co_await scope.join();
        log.push_back( "joined" );
}

TEST_CASE_TEMPLATE( "associate - a task in a task", CFG, task_default_cfg, _owning_cfg )
{
        poison_mem            mem;
        task_ctx              ctx{ mem };
        cs_ctl                ctl;
        sc_log                log;
        op_slot               slot;
        simple_counting_scope scope;
        int                   v = 7;

        slot.emplace_from( [&] {
                    return as_parent< CFG >( ctx, scope, ctl, log )
                        .connect( as_recv{ &log, {}, nullptr, { &slot } } );
            } )
            .start();

        SUBCASE( "runs, and the parent joins the scope" )
        {
                CHECK( ctx.core.run_once() );  // the parent, up to the child
                CHECK( ctx.core.run_once() );  // the child, up to its work
                CHECK( ctx.core.idle() );
                CHECK( log == sc_log{ "waits" } );
                ctl.op->value( v );
                CHECK( ctx.core.run_once() );  // the child ends
                CHECK( ctx.core.run_once() );  // the parent, up to join()
                CHECK( log == sc_log{ "waits", "got a value", "child done" } );
                CHECK( ctx.core.run_once() );  // the parent ends; nothing was left to wait for
                CHECK( log == sc_log{ "waits", "got a value", "child done", "joined", "value" } );
        }
        SUBCASE( "is refused by a closed scope" )
        {
                scope.close();
                CHECK( ctx.core.run_once() );
                CHECK( log == sc_log{ "stopped" } );
                CHECK( mem.blocks.size() == 2 );
        }
        CHECK( ctx.core.idle() );
        CHECK( slot.untouched() );
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

TEST_CASE( "associate - a refused task is destroyed inside associate()" )
{
        poison_mem            mem;
        task_ctx              ctx{ mem };
        cs_ctl                ctl;
        sc_log                log;
        simple_counting_scope scope;
        scope.close();

        auto s = ecor::associate( cs_task< task_default_cfg >( ctx, ctl, log ), scope.get_token() );
        CHECK( mem.blocks.size() == 1 );
        CHECK( mem.all_freed() );
}

TEST_CASE( "associate - connect() that throws gives the association back" )
{
        cs_ctl                ctl;
        sc_log                log;
        bool                  joined = false;
        int                   live   = 0;
        simple_counting_scope scope;
        auto                  join = scope.join().connect( as_join_recv{ &joined } );

        CHECK_THROWS_AS(
            (void) ecor::associate( as_work{ { &ctl }, { joined, live }, true }, scope.get_token() )
                .connect( as_recv{ &log } ),
            std::runtime_error );
        CHECK( live == 0 );
        join.start();
        CHECK( joined );
        CHECK( log.empty() );
}

TEST_CASE( "associate - try_associate() that throws destroys the work once" )
{
        cs_ctl ctl;
        bool   joined = false;
        int    live   = 0;

        CHECK_THROWS_AS(
            (void) ecor::associate( as_work{ { &ctl }, { joined, live } }, as_throwing_token{} ),
            std::runtime_error );
        CHECK( live == 0 );
}

TEST_CASE( "associate - refused work needs no default-constructed association" )
{
        cs_ctl ctl;
        sc_log log;

        auto s     = ecor::associate( cs_work{ &ctl }, as_refusing_token{} );
        auto moved = std::move( s );
        auto op    = std::move( moved ).connect( as_recv{ &log } );
        op.start();
        CHECK( log == sc_log{ "stopped" } );
}

TEST_CASE( "associate - a copy that throws gives its association back" )
{
        cs_ctl                ctl;
        bool                  joined = false;
        int                   live   = 0;
        simple_counting_scope scope;
        auto                  join = scope.join().connect( as_join_recv{ &joined } );

        {
                auto s = ecor::associate(
                    as_uncopied_work{ as_work{ { &ctl }, { joined, live } } }, scope.get_token() );
                CHECK_THROWS_AS( (void) decltype( s ){ std::as_const( s ) }, std::runtime_error );
                CHECK( live == 1 );
                join.start();
                CHECK( !joined );
        }
        CHECK( live == 0 );
        CHECK( joined );
}

// -----------------------------------------------------------------------
// Concept tests: sender, receiver, receiver_for, receiver_for_sigs
// -----------------------------------------------------------------------

namespace sender_receiver_concepts_test
{
        // Receiver that handles set_value(int), set_error(task_error), set_stopped()
        struct int_recv
        {
                using receiver_concept = receiver_t;
                void set_value( int ) noexcept
                {
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };

        // Receiver whose set_value takes no arguments — cannot satisfy set_value_t(int)
        struct noarg_value_recv
        {
                using receiver_concept = receiver_t;
                void set_value() noexcept
                {
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };

        // Receiver with no set_error method at all
        struct no_error_recv
        {
                using receiver_concept = receiver_t;
                void set_value( int ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };

        // Receiver with no set_stopped method at all
        struct no_stopped_recv
        {
                using receiver_concept = receiver_t;
                void set_value( int ) noexcept
                {
                }
                void set_error( task_error ) noexcept
                {
                }
        };

        // Struct with all the right methods but no receiver_concept typedef
        struct no_concept_recv
        {
                void set_value( int ) noexcept
                {
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };

        // receiver_concept present but pointing to sender_t instead of receiver_t
        struct wrong_concept_recv
        {
                using receiver_concept = sender_t;
                void set_value( int ) noexcept
                {
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };

}  // namespace sender_receiver_concepts_test

TEST_CASE( "sender concept" )
{
        // Standard built-in senders all satisfy the concept
        static_assert( sender< _ll_sender< unit, set_value_t( int ) > > );
        static_assert(
            sender< _ll_sender< unit, set_value_t( int ), set_error_t( int ), set_stopped_t() > > );
        static_assert( sender< _just_error< int > > );
        static_assert( sender< task< void > > );
        static_assert( sender< task< int > > );

        // Scalars, receivers, and structs without sender_concept are not senders
        static_assert( !sender< int > );
        static_assert( !sender< _dummy_receiver > );
        static_assert( !sender< sender_receiver_concepts_test::int_recv > );
}

TEST_CASE( "receiver concept" )
{
        using namespace sender_receiver_concepts_test;

        // Properly tagged types satisfy the receiver concept
        static_assert( receiver< _dummy_receiver > );
        static_assert( receiver< int_recv > );
        static_assert( receiver< noarg_value_recv > );

        // Scalars, senders, and structs without receiver_concept are not receivers
        static_assert( !receiver< int > );
        static_assert( !receiver< _ll_sender< unit, set_value_t( int ) > > );
        static_assert( !receiver< no_concept_recv > );
        // receiver_concept present but points to sender_t, not receiver_t
        static_assert( !receiver< wrong_concept_recv > );
}

TEST_CASE( "receiver_for concept" )
{
        using namespace sender_receiver_concepts_test;

        using val_sender  = _ll_sender< unit, set_value_t( int ) >;
        using err_sender  = _just_error< task_error >;
        using stop_sender = _ll_sender< unit, set_stopped_t() >;

        // Full match: receiver handles every signature the sender declares
        static_assert( receiver_for< int_recv, val_sender > );
        static_assert( receiver_for< _dummy_receiver, val_sender > );
        static_assert( receiver_for< _dummy_receiver, err_sender > );
        static_assert( receiver_for< _dummy_receiver, stop_sender > );

        // set_value() does not satisfy set_value_t(int)
        static_assert( !receiver_for< noarg_value_recv, val_sender > );

        // no set_error: can't satisfy an error-only sender
        static_assert( !receiver_for< no_error_recv, err_sender > );

        // no set_stopped: can't satisfy a stopped-only sender
        static_assert( !receiver_for< no_stopped_recv, stop_sender > );

        // Extra methods on the receiver are fine: val_sender has no error/stopped sigs,
        // so receivers missing those methods still satisfy it
        static_assert( receiver_for< no_error_recv, val_sender > );
        static_assert( receiver_for< no_stopped_recv, val_sender > );
}

TEST_CASE( "receiver_for_sigs concept" )
{
        using namespace sender_receiver_concepts_test;

        // Checking against explicit signature lists
        static_assert( receiver_for_sigs< int_recv, set_value_t( int ) > );
        static_assert(
            receiver_for_sigs< int_recv, set_value_t( int ), set_error_t( task_error ) > );
        static_assert( receiver_for_sigs<
                       int_recv,
                       set_value_t( int ),
                       set_error_t( task_error ),
                       set_stopped_t() > );

        // Wrong set_value arity
        static_assert( !receiver_for_sigs< noarg_value_recv, set_value_t( int ) > );
        // Missing set_error
        static_assert( !receiver_for_sigs< no_error_recv, set_error_t( task_error ) > );
        // Missing set_stopped
        static_assert( !receiver_for_sigs< no_stopped_recv, set_stopped_t() > );

        // Non-receivers fail even when all methods are present
        static_assert( !receiver_for_sigs< no_concept_recv, set_value_t( int ) > );
}

namespace connect_cpo_test
{
        struct test_recv
        {
                using receiver_concept = ecor::receiver_t;
                int& val;
                void set_value( int v )
                {
                        val = v;
                }
                void set_error( auto&& ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };
}  // namespace connect_cpo_test

TEST_CASE( "connect CPO" )
{
        using namespace sender_receiver_concepts_test;
        using namespace connect_cpo_test;

        // connect CPO returns the same type as member .connect()
        using src_t    = ll_source< unit, set_value_t( int ) >;
        using sender_t = decltype( std::declval< src_t >().schedule() );
        static_assert(
            std::is_same_v<
                decltype( ecor::connect( std::declval< sender_t >(), std::declval< int_recv >() ) ),
                decltype( std::declval< sender_t >().connect( std::declval< int_recv >() ) ) > );

        // connect CPO produces a working op_state
        nd_mem   mem;
        task_ctx ctx{ mem };
        src_t    src;
        int      result = -1;

        auto op = ecor::connect( src.schedule(), test_recv{ .val = result } );
        op.start();
        ctx.core.run_once();
        broadcast( src, []( auto& e ) {
                e.set_value( 42 );
        } );
        CHECK( result == 42 );

        // _connectable concept holds for valid sender-receiver pairs
        static_assert( _connectable< sender_t, int_recv > );
        // _connectable fails for non-receiver
        static_assert( !_connectable< sender_t, int > );
        // _connectable fails for non-sender
        static_assert( !_connectable< int, int_recv > );
}

// ---------------------------------------------------------------------------
// async_arena tests
// ---------------------------------------------------------------------------

namespace async_arena_test
{

        /// A simple managed type whose async_destroy returns a sender from an ll_source.
        /// Tracks destruction order via a shared log vector.
        struct tracked_obj
        {
                int                               id;
                std::vector< int >&               log;
                ll_source< unit, set_value_t() >& destroy_src;

                auto async_destroy( task_ctx& )
                {
                        return destroy_src.schedule();
                }

                ~tracked_obj()
                {
                        log.push_back( id );
                }
        };

        /// A done-receiver: records into a bool when set_value() fires.
        struct _done_receiver
        {
                using receiver_concept = receiver_t;
                bool* done;

                void set_value( auto&&... ) noexcept
                {
                        *done = true;
                }
                void set_error( auto&&... ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };

        /// Managed type whose async_destroy is a task<void> coroutine.
        struct coro_obj
        {
                int                 id;
                std::vector< int >& log;
                bool*               destroy_started;

                static ecor::task< void > _do_destroy( task_ctx&, bool& started )
                {
                        started = true;
                        co_return;
                }

                ~coro_obj()
                {
                        log.push_back( id );
                }
        };

        auto async_destroy( task_ctx& ctx, coro_obj& obj )
        {
                return coro_obj::_do_destroy( ctx, *obj.destroy_started );
        }

        /// A task managed by the arena. Its async_destroy calls holder.stop() and waits
        /// for the task loop to exit before the arena releases the memory.
        struct arena_spawned_task
        {
                using factory_t = ecor::task< void > ( * )( ecor::task_ctx& );
                using holder_t  = ecor::task_holder< ecor::task_default_cfg, task_ctx, factory_t >;

                holder_t holder;
                bool*    destroyed;

                arena_spawned_task( task_ctx& ctx, factory_t factory, bool& is_destroyed )
                  : holder( ctx, factory )
                  , destroyed( &is_destroyed )
                {
                }

                ~arena_spawned_task()
                {
                        *destroyed = true;
                }

                /// The inner task: suspends until the stop token fires, then returns.
                static ecor::task< void > worker( ecor::task_ctx& )
                {
                        co_await ecor::wait_until_stopped;
                        co_return;
                }

                /// async_destroy: signal the holder to stop and return a sender that
                /// completes once the task loop has fully exited.
                auto async_destroy( task_ctx& )
                {
                        return holder.stop();
                }
        };

        /// Runs tasks on the core of another context, with their frames in a memory of its own.
        struct cleanup_ctx
        {
                task_core&           core;
                task_memory_resource alloc;

                task_core& query( get_task_core_t /*tag*/ ) noexcept
                {
                        return core;
                }

                std::reference_wrapper< task_memory_resource >
                query( get_memory_resource_t /*tag*/ ) noexcept
                {
                        return alloc;
                }
        };

        /// Object whose cleanup is a task that takes two scheduler rounds.
        struct task_cleaned_obj
        {
                bool* cleaned;
        };

        static task< void > async_destroy( cleanup_ctx&, task_cleaned_obj& obj )
        {
                co_await suspend;
                *obj.cleaned = true;
        }

        /// Object whose member hands the context to a coroutine of its own.
        struct member_cleaned_obj
        {
                bool* cleaned;

                task< void > async_destroy( cleanup_ctx& ctx )
                {
                        return clean( ctx, *cleaned );
                }

        private:
                static task< void > clean( cleanup_ctx&, bool& cleaned )
                {
                        co_await suspend;
                        cleaned = true;
                }
        };

        /// Has both forms of the cleanup, with a sender type each.
        struct both_forms_obj
        {
                decltype( just() ) async_destroy( task_ctx& )
                {
                        return just();
                }
        };

        [[maybe_unused]] decltype( just_stopped() ) async_destroy( task_ctx&, both_forms_obj& )
        {
                return just_stopped();
        }

        struct no_ctx_obj
        {
                decltype( just() ) async_destroy()
                {
                        return just();
                }
        };

        /// Refuses the next `fails` allocations made after `lets` others.
        struct refusing_mem : nd_mem
        {
                int lets  = 0;
                int fails = 0;

                void* allocate( std::size_t bytes, std::size_t align )
                {
                        if ( lets > 0 )
                                --lets;
                        else if ( fails > 0 ) {
                                --fails;
                                return nullptr;
                        }
                        return nd_mem::allocate( bytes, align );
                }
        };

        /// Object whose cleanup is a task that logs each try. The first `errors` tries end with an
        /// error and the `stops` after them stopped.
        struct logged_obj
        {
                std::vector< std::string >* log;
                std::string                 name;
                int                         errors = 0;
                int                         stops  = 0;

                logged_obj(
                    std::vector< std::string >& log,
                    std::string                 name,
                    int                         errors = 0,
                    int                         stops  = 0 )
                  : log( &log )
                  , name( std::move( name ) )
                  , errors( errors )
                  , stops( stops )
                {
                }

                logged_obj( logged_obj const& )            = delete;
                logged_obj& operator=( logged_obj const& ) = delete;

                ~logged_obj()
                {
                        log->push_back( name + " destroyed" );
                }
        };

        static task< void > async_destroy( task_ctx&, logged_obj& obj )
        {
                obj.log->push_back( obj.name + " cleaned" );
                if ( obj.errors > 0 ) {
                        --obj.errors;
                        co_await just_error( task_error::task_unfinished );
                }
                if ( obj.stops > 0 ) {
                        --obj.stops;
                        co_await just_stopped();
                }
        }

        /// Object whose cleanup completes as soon as it is started.
        struct sync_cleaned_obj
        {
                std::vector< std::string >* log;

                auto async_destroy( task_ctx& )
                {
                        log->push_back( "cleaned" );
                        return just();
                }

                ~sync_cleaned_obj()
                {
                        log->push_back( "destroyed" );
                }
        };

        static task< void >
        frees_mem( task_ctx&, std::vector< std::string >& log, refusing_mem& mem )
        {
                co_await suspend;
                log.push_back( "other" );
                mem.fails = 0;
        }

        /// Runs the arena until no cleanup of a `tracked_obj` is left.
        static void finish_cleanups( task_ctx& ctx, ll_source< unit, set_value_t() >& destroy_src )
        {
                for ( int i = 0; i < 10000 && ctx.core.run_once(); ++i )
                        if ( auto* e = destroy_src.query_next() )
                                e->set_value();
                REQUIRE( !ctx.core.run_once() );
        }

}  // namespace async_arena_test

TEST_CASE( "async_arena - basic lifecycle" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t() > destroy_src;
        std::vector< int >               log;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        {
                auto ptr = arena.make< tracked_obj >( 1, log, destroy_src );
                CHECK( ptr );
                CHECK( ptr->id == 1 );
        }
        // ptr dropped — refcount→0, destroy enqueued

        CHECK( log.empty() );  // ~T not yet called

        // run_once: arena picks up the destroy request, calls start_destroy
        ctx.core.run_once();

        CHECK( log.empty() );  // async_destroy sender still pending

        // external code fires the destroy sender
        if ( auto* e = destroy_src.query_next() )
                e->set_value();

        // run_once: arena calls finish_cleanup — destroys op, ~T(), deallocs
        ctx.core.run_once();

        CHECK( log.size() == 1 );
        CHECK( log[0] == 1 );

        // now stop the arena
        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();

        ctx.core.run_once();  // arena sees empty alive list, fires done
        CHECK( done );
}

TEST_CASE( "async_arena - a cleanup operation lives in the memory of the context" )
{
        using namespace async_arena_test;

        nd_mem   ctx_mem;
        nd_mem   obj_mem;
        task_ctx ctx{ ctx_mem };

        ll_source< unit, set_value_t() > destroy_src;
        std::vector< int >               log;

        async_arena< task_ctx, nd_mem > arena( ctx, obj_mem );

        auto ptr = arena.make< tracked_obj >( 1, log, destroy_src );
        CHECK( obj_mem.live == 1 );
        CHECK( ctx_mem.live == 0 );

        ptr.reset();
        CHECK( ctx.core.run_once() );  // starts the cleanup
        CHECK( obj_mem.live == 1 );
        CHECK( ctx_mem.live == 1 );

        destroy_src.query_next()->set_value();
        CHECK( ctx.core.run_once() );  // frees the operation and the object
        CHECK( log == std::vector< int >{ 1 } );
        CHECK( obj_mem.live == 0 );
        CHECK( ctx_mem.live == 0 );
        CHECK( !ctx.core.run_once() );
}

TEST_CASE_TEMPLATE(
    "async_arena - a cleanup task lives in the memory of its own context",
    T,
    async_arena_test::task_cleaned_obj,
    async_arena_test::member_cleaned_obj )
{
        using namespace async_arena_test;

        nd_mem      ctx_mem;
        nd_mem      cleanup_mem;
        nd_mem      obj_mem;
        task_ctx    ctx{ ctx_mem };
        cleanup_ctx cctx{ ctx.core, cleanup_mem };
        bool        cleaned = false;

        async_arena< cleanup_ctx, nd_mem > arena( cctx, obj_mem );

        arena.template make< T >( &cleaned ).reset();
        CHECK( ctx.core.run_once() );  // starts the cleanup
        CHECK( obj_mem.live == 1 );
        CHECK( cleanup_mem.live == 2 );  // operation and frame
        CHECK( ctx.core.run_once() );    // cleanup: suspends
        CHECK( !cleaned );
        CHECK( ctx.core.run_once() );  // cleanup: ends
        CHECK( cleaned );
        CHECK( ctx.core.run_once() );  // frees the operation and the object
        CHECK( !ctx.core.run_once() );
        CHECK( ctx_mem.live == 0 );
        CHECK( cleanup_mem.live == 0 );
        CHECK( obj_mem.live == 0 );
}

TEST_CASE( "async_destroy - prefers the member, which takes the context" )
{
        using namespace async_arena_test;

        static_assert( std::same_as<
                       decltype( ecor::async_destroy(
                           std::declval< task_ctx& >(), std::declval< both_forms_obj& >() ) ),
                       decltype( just() ) > );
        static_assert( !_has_member_async_destroy< task_ctx, no_ctx_obj > );
        static_assert( !_has_adl_async_destroy< task_ctx, no_ctx_obj > );
}

TEST_CASE( "async_arena - objects that fill a ring are all cleaned up" )
{
        using namespace async_arena_test;
        using arena_t = async_arena< task_ctx, circular_buffer_memory< uint16_t > >;

        nd_mem                                          ctx_mem;
        alignas( std::max_align_t ) uint8_t             buff[1024];
        circular_buffer_memory< uint16_t >              obj_mem{ buff };
        task_ctx                                        ctx{ ctx_mem };
        ll_source< unit, set_value_t() >                destroy_src;
        std::vector< int >                              log;
        arena_t                                         arena( ctx, obj_mem );
        std::vector< arena_t::ptr_type< tracked_obj > > objs;

        for ( ;; ) {
                auto p = arena.make< tracked_obj >( (int) objs.size(), log, destroy_src );
                if ( !p )
                        break;
                objs.push_back( std::move( p ) );
        }
        std::size_t const made = objs.size();
        REQUIRE( made > 2 );
        // No free byte is left in the ring.
        while ( obj_mem.allocate( 1, 1 ) ) {
        }

        SUBCASE( "dropped in the order they were made" )
        {
                for ( auto& p : objs )
                        p.reset();
        }
        SUBCASE( "dropped newest first" )
        {
                while ( !objs.empty() )
                        objs.pop_back();
        }
        finish_cleanups( ctx, destroy_src );
        CHECK( log.size() == made );
        CHECK( ctx_mem.live == 0 );
}

TEST_CASE( "async_arena - objects dropped in the order they were made fit a FIFO memory" )
{
        using namespace async_arena_test;
        using arena_t = async_arena< task_ctx, fifo_buffer_memory< uint16_t > >;

        nd_mem                              ctx_mem;
        alignas( std::max_align_t ) uint8_t buff[1024];
        fifo_buffer_memory< uint16_t >      obj_mem{ buff };
        task_ctx                            ctx{ ctx_mem };
        ll_source< unit, set_value_t() >    destroy_src;
        std::vector< int >                  log;
        arena_t                             arena( ctx, obj_mem );

        // Goes around the ring several times with two objects alive.
        auto old = arena.make< tracked_obj >( 0, log, destroy_src );
        for ( int i = 1; i <= 50; ++i ) {
                auto next = arena.make< tracked_obj >( i, log, destroy_src );
                REQUIRE( next );
                old = std::move( next );
                finish_cleanups( ctx, destroy_src );
                CHECK( log.size() == (std::size_t) i );
        }
        old.reset();
        finish_cleanups( ctx, destroy_src );
        CHECK( log.size() == 51 );
        CHECK( obj_mem.used_bytes() == 0 );
}

TEST_CASE( "async_arena - a cleanup without memory is started again in the next round" )
{
        using namespace async_arena_test;
        using log_t = std::vector< std::string >;

        refusing_mem                    ctx_mem;
        nd_mem                          obj_mem;
        task_ctx                        ctx{ ctx_mem };
        log_t                           log;
        async_arena< task_ctx, nd_mem > arena( ctx, obj_mem );
        bool                            stopped = false;

        arena.make< logged_obj >( log, "a" ).reset();
        arena.make< logged_obj >( log, "b" ).reset();
        auto stop = arena.async_destroy().connect( _done_receiver{ &stopped } );
        stop.start();

        int lets = 0;
        SUBCASE( "for the operation" )
        {
        }
        SUBCASE( "for the frame of the task" )
        {
                lets = 1;
        }
        for ( int i = 0; i < 3; ++i ) {
                ctx_mem.lets  = lets;
                ctx_mem.fails = 1;
                CHECK( ctx.core.run_once() );  // arena: fails to start the cleanup
                CHECK( ctx_mem.fails == 0 );
                CHECK( log.empty() );
                CHECK( ctx_mem.live == lets );
                CHECK( obj_mem.live == 2 );
        }

        CHECK( ctx.core.run_once() );  // arena: starts the cleanup of a
        CHECK( log.empty() );
        CHECK( ctx.core.run_once() );  // cleanup of a
        CHECK( log == log_t{ "a cleaned" } );
        CHECK( ctx.core.run_once() );  // arena: destroys a, starts the cleanup of b
        CHECK( log == log_t{ "a cleaned", "a destroyed" } );
        CHECK( ctx.core.run_once() );  // cleanup of b
        CHECK( !stopped );
        CHECK( ctx.core.run_once() );  // arena: destroys b, done
        CHECK( log == log_t{ "a cleaned", "a destroyed", "b cleaned", "b destroyed" } );
        CHECK( stopped );
        CHECK( !ctx.core.run_once() );
        CHECK( ctx_mem.live == 0 );
        CHECK( obj_mem.live == 0 );
}

TEST_CASE( "async_arena - a cleanup that fails or is stopped is started again" )
{
        using namespace async_arena_test;
        using log_t = std::vector< std::string >;

        nd_mem                          mem;
        task_ctx                        ctx{ mem };
        log_t                           log;
        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        arena.make< logged_obj >( log, "a", 1, 1 ).reset();
        CHECK( ctx.core.run_once() );  // arena: starts the cleanup
        CHECK( ctx.core.run_once() );  // cleanup: fails
        CHECK( log == log_t{ "a cleaned" } );
        CHECK( ctx.core.run_once() );  // arena: starts it again
        CHECK( mem.live == 3 );        // object, operation, frame
        CHECK( ctx.core.run_once() );  // cleanup: stops
        CHECK( log == log_t{ "a cleaned", "a cleaned" } );
        CHECK( ctx.core.run_once() );  // arena: starts it again
        CHECK( mem.live == 3 );
        CHECK( ctx.core.run_once() );  // cleanup: succeeds
        CHECK( log == log_t{ "a cleaned", "a cleaned", "a cleaned" } );
        CHECK( ctx.core.run_once() );  // arena: destroys a
        CHECK( log == log_t{ "a cleaned", "a cleaned", "a cleaned", "a destroyed" } );
        CHECK( !ctx.core.run_once() );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_arena - a cleanup that completes inside start() runs once" )
{
        using namespace async_arena_test;
        using log_t = std::vector< std::string >;

        nd_mem                          mem;
        task_ctx                        ctx{ mem };
        log_t                           log;
        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        arena.make< sync_cleaned_obj >( &log ).reset();
        CHECK( ctx.core.run_once() );  // arena: starts the cleanup, which completes
        CHECK( log == log_t{ "cleaned" } );
        CHECK( mem.live == 2 );        // object, operation
        CHECK( ctx.core.run_once() );  // arena: destroys the object
        CHECK( log == log_t{ "cleaned", "destroyed" } );
        CHECK( !ctx.core.run_once() );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_arena - a cleanup that fails after another succeeded is started again" )
{
        using namespace async_arena_test;
        using log_t = std::vector< std::string >;

        nd_mem                          mem;
        task_ctx                        ctx{ mem };
        log_t                           log;
        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        arena.make< logged_obj >( log, "a" ).reset();
        arena.make< logged_obj >( log, "b", 1 ).reset();
        CHECK( ctx.core.run_once() );  // arena: starts the cleanup of a
        CHECK( ctx.core.run_once() );  // cleanup of a
        CHECK( ctx.core.run_once() );  // arena: destroys a, starts the cleanup of b
        CHECK( ctx.core.run_once() );  // cleanup of b: fails
        CHECK( ctx.core.run_once() );  // arena: starts it again
        CHECK( log == log_t{ "a cleaned", "a destroyed", "b cleaned" } );
        CHECK( ctx.core.run_once() );  // cleanup of b
        CHECK( ctx.core.run_once() );  // arena: destroys b
        CHECK(
            log == log_t{ "a cleaned", "a destroyed", "b cleaned", "b cleaned", "b destroyed" } );
        CHECK( !ctx.core.run_once() );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_arena - a failed cleanup is followed by a try without memory" )
{
        using namespace async_arena_test;
        using log_t = std::vector< std::string >;

        refusing_mem                    ctx_mem;
        nd_mem                          obj_mem;
        task_ctx                        ctx{ ctx_mem };
        log_t                           log;
        async_arena< task_ctx, nd_mem > arena( ctx, obj_mem );

        arena.make< logged_obj >( log, "a", 1 ).reset();
        CHECK( ctx.core.run_once() );  // arena: starts the cleanup
        CHECK( ctx.core.run_once() );  // cleanup: fails
        CHECK( ctx_mem.live == 2 );    // operation, frame
        ctx_mem.fails = 1;
        CHECK( ctx.core.run_once() );  // arena: frees the failed try, gets no memory
        CHECK( ctx_mem.live == 0 );
        CHECK( ctx.core.run_once() );  // arena: starts the cleanup
        CHECK( ctx_mem.live == 2 );
        CHECK( ctx.core.run_once() );  // cleanup
        CHECK( ctx.core.run_once() );  // arena: destroys a
        CHECK( log == log_t{ "a cleaned", "a cleaned", "a destroyed" } );
        CHECK( !ctx.core.run_once() );
        CHECK( ctx_mem.live == 0 );
        CHECK( obj_mem.live == 0 );
}

TEST_CASE( "async_arena - other tasks run between the tries of a cleanup" )
{
        using namespace async_arena_test;
        using log_t = std::vector< std::string >;

        nd_mem                          obj_mem;
        refusing_mem                    ctx_mem;
        task_ctx                        ctx{ ctx_mem };
        log_t                           log;
        async_arena< task_ctx, nd_mem > arena( ctx, obj_mem );

        // Refuses memory until this task has ended.
        ctx_mem.lets  = 1;
        ctx_mem.fails = 1000;
        auto other    = frees_mem( ctx, log, ctx_mem ).connect( _dummy_receiver{} );
        arena.make< logged_obj >( log, "a" ).reset();
        other.start();
        CHECK( ctx.core.run_once() );  // arena: no memory
        CHECK( ctx.core.run_once() );  // other: suspends
        CHECK( ctx.core.run_once() );  // arena: no memory
        CHECK( log.empty() );
        CHECK( ctx.core.run_once() );  // other: ends
        CHECK( ctx.core.run_once() );  // arena: starts the cleanup
        CHECK( ctx.core.run_once() );  // cleanup
        CHECK( ctx.core.run_once() );  // arena: destroys a
        CHECK( log == log_t{ "other", "a cleaned", "a destroyed" } );
        CHECK( !ctx.core.run_once() );
}

TEST_CASE( "async_arena - copy semantics" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t() > destroy_src;
        std::vector< int >               log;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        auto p1 = arena.make< tracked_obj >( 1, log, destroy_src );
        {
                auto p2 = p1;  // copy — refcount becomes 2
                CHECK( p2->id == 1 );
        }
        // p2 dropped — refcount→1, no destroy
        CHECK( log.empty() );

        p1.reset();  // refcount→0, destroy enqueued

        ctx.core.run_once();  // start_destroy
        if ( auto* e = destroy_src.query_next() )
                e->set_value();  // async_destroy completes
        ctx.core.run_once();     // finish_cleanup

        CHECK( log.size() == 1 );
        CHECK( log[0] == 1 );

        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        ctx.core.run_once();
        CHECK( done );
}

TEST_CASE( "async_arena - move semantics" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t() > destroy_src;
        std::vector< int >               log;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        auto p1 = arena.make< tracked_obj >( 1, log, destroy_src );
        auto p2 = std::move( p1 );

        CHECK( !p1 );
        CHECK( p2 );
        CHECK( p2->id == 1 );

        p2.reset();

        ctx.core.run_once();
        if ( auto* e = destroy_src.query_next() )
                e->set_value();
        ctx.core.run_once();

        CHECK( log.size() == 1 );
        CHECK( log[0] == 1 );

        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        ctx.core.run_once();
        CHECK( done );
}

TEST_CASE( "async_arena - multiple objects" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t() > destroy_src_a;
        ll_source< unit, set_value_t() > destroy_src_b;
        std::vector< int >               log;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        auto pa = arena.make< tracked_obj >( 1, log, destroy_src_a );
        auto pb = arena.make< tracked_obj >( 2, log, destroy_src_b );

        pa.reset();  // only Foo queued

        ctx.core.run_once();  // start_destroy for object 1
        if ( auto* e = destroy_src_a.query_next() )
                e->set_value();
        ctx.core.run_once();  // finish_cleanup for object 1

        CHECK( log.size() == 1 );
        CHECK( log[0] == 1 );  // only object 1 destroyed

        pb.reset();  // now object 2 queued

        ctx.core.run_once();  // start_destroy for object 2
        if ( auto* e = destroy_src_b.query_next() )
                e->set_value();
        ctx.core.run_once();  // finish_cleanup for object 2

        CHECK( log.size() == 2 );
        CHECK( log[1] == 2 );

        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        ctx.core.run_once();
        CHECK( done );
}

TEST_CASE( "async_arena - destroy as plain sender" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t() > destroy_src;
        std::vector< int >               log;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        auto p = arena.make< tracked_obj >( 1, log, destroy_src );
        p.reset();

        ctx.core.run_once();  // start_destroy — arena connects the fifo sender

        CHECK( log.empty() );  // async_destroy not yet fired

        if ( auto* e = destroy_src.query_next() )
                e->set_value();  // external fire

        ctx.core.run_once();  // finish_cleanup

        CHECK( log.size() == 1 );
        CHECK( log[0] == 1 );

        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        ctx.core.run_once();
        CHECK( done );
}

namespace async_arena_test
{
        /// Its cleanup stores the scheduler that `Query` finds in the arena's environment.
        template < typename Query >
        struct scheduler_obj
        {
                std::optional< task_core_scheduler >* result;

                auto async_destroy( task_ctx& /*ctx*/ )
                {
                        return ecor::read_env( Query{} ) |
                               ecor::then( [r = result]( task_core_scheduler sch ) noexcept {
                                       *r = sch;
                               } );
                }
        };
}  // namespace async_arena_test

TEST_CASE_TEMPLATE(
    "async_arena - tells a cleanup which scheduler it runs on",
    Query,
    get_scheduler_t,
    get_start_scheduler_t,
    get_delegation_scheduler_t )
{
        using namespace async_arena_test;

        nd_mem                               mem;
        task_ctx                             ctx{ mem };
        std::optional< task_core_scheduler > result;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );
        arena.make< scheduler_obj< Query > >( &result ).reset();
        CHECK( !result );

        CHECK( ctx.core.run_once() );  // the cleanup starts and completes
        CHECK( result == ctx.core.sched() );

        CHECK( ctx.core.run_once() );  // the object is freed
        CHECK( mem.live == 0 );

        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        CHECK( ctx.core.run_once() );
        CHECK( done );
}

TEST_CASE( "async_arena - destroy as task<void>" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        std::vector< int > log;
        bool               destroy_started = false;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        auto p = arena.make< coro_obj >( 1, log, &destroy_started );
        p.reset();

        CHECK( !destroy_started );

        ctx.core.run_once();  // arena resume → start_destroy → task scheduled

        CHECK( !destroy_started );  // task not yet run

        ctx.core.run_once();  // task runs, co_return → set_value → arena rescheduled

        CHECK( destroy_started );

        ctx.core.run_once();  // arena resume → finish_cleanup → ~T()

        CHECK( log.size() == 1 );
        CHECK( log[0] == 1 );

        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        ctx.core.run_once();
        CHECK( done );
}

/// Helper coroutine for interleaving test.
static ecor::task< void >
interleave_coro( task_ctx&, ll_source< unit, set_value_t( int ) >& src, int& result )
{
        result = co_await src.schedule();
}

TEST_CASE( "async_arena - interleaving with normal tasks" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t() >      destroy_src;
        std::vector< int >                    log;
        ll_source< unit, set_value_t( int ) > task_src;
        int                                   task_result = -1;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        // Start a normal task
        auto h = interleave_coro( ctx, task_src, task_result ).connect( _dummy_receiver{} );
        h.start();

        ctx.core.run_once();  // task suspends waiting for broadcast

        auto p = arena.make< tracked_obj >( 1, log, destroy_src );
        p.reset();  // enqueue destroy

        // Now both the arena destroy and the broadcast task are pending
        ctx.core.run_once();  // arena: start_destroy

        int v = 42;
        broadcast( task_src, [&]( auto& e ) {
                e.set_value( v );
        } );  // fire broadcast — task gets rescheduled

        CHECK( task_result == -1 );  // not yet run

        ctx.core.run_once();  // task resumes with value 42
        CHECK( task_result == 42 );

        if ( auto* e = destroy_src.query_next() )
                e->set_value();
        ctx.core.run_once();  // arena: finish_cleanup

        CHECK( log.size() == 1 );
        CHECK( log[0] == 1 );

        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        ctx.core.run_once();
        CHECK( done );
}

TEST_CASE( "async_arena - reentrancy during cleanup" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t() > destroy_src_a;
        ll_source< unit, set_value_t() > destroy_src_b;
        std::vector< int >               log;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        // Object B whose last pointer will be dropped during A's destructor
        auto pb = arena.make< tracked_obj >( 2, log, destroy_src_b );

        /// A special object whose destructor drops the last pointer to B.
        struct reentrant_obj
        {
                int                                        id;
                std::vector< int >&                        log;
                ll_source< unit, set_value_t() >&          destroy_src;
                async_ptr< tracked_obj, task_ctx, nd_mem > other;

                auto async_destroy( task_ctx& )
                {
                        return destroy_src.schedule();
                }

                ~reentrant_obj()
                {
                        log.push_back( id );
                        other.reset();  // drops last ref to B → queues B's destroy
                }
        };

        auto pa = arena.make< reentrant_obj >( 1, log, destroy_src_a, std::move( pb ) );
        pa.reset();

        // run_once: arena picks up A's destroy
        ctx.core.run_once();
        if ( auto* e = destroy_src_a.query_next() )
                e->set_value();

        // run_once: arena calls finish_cleanup → ~A runs → drops B → B queued
        ctx.core.run_once();

        CHECK( log.size() == 1 );
        CHECK( log[0] == 1 );  // A destroyed

        // B's destroy now in queue — arena should process it
        ctx.core.run_once();  // start_destroy for B
        if ( auto* e = destroy_src_b.query_next() )
                e->set_value();
        ctx.core.run_once();  // finish_cleanup for B

        CHECK( log.size() == 2 );
        CHECK( log[1] == 2 );

        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        ctx.core.run_once();
        CHECK( done );
}

TEST_CASE( "async_arena - async_destroy() completes after all objects destroyed" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        ll_source< unit, set_value_t() > destroy_src_a;
        ll_source< unit, set_value_t() > destroy_src_b;
        std::vector< int >               log;

        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        auto pa = arena.make< tracked_obj >( 1, log, destroy_src_a );
        auto pb = arena.make< tracked_obj >( 2, log, destroy_src_b );

        // Call async_destroy() while objects are still alive
        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();

        CHECK( !done );

        pa.reset();

        ctx.core.run_once();  // start_destroy for A
        if ( auto* e = destroy_src_a.query_next() )
                e->set_value();
        ctx.core.run_once();  // finish_cleanup for A

        CHECK( !done );  // B still alive

        pb.reset();

        ctx.core.run_once();  // start_destroy for B
        if ( auto* e = destroy_src_b.query_next() )
                e->set_value();

        CHECK( !done );  // not yet — finish_cleanup hasn't run

        ctx.core.run_once();  // finish_cleanup for B, alive list empty → fires done

        CHECK( done );
}

TEST_CASE( "async_arena - an async_destroy() sender started after the shutdown completes" )
{
        using namespace async_arena_test;

        nd_mem                          mem;
        task_ctx                        ctx{ mem };
        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        bool first = false, late = false, again = false;
        auto late_op  = arena.async_destroy().connect( _done_receiver{ &late } );
        auto first_op = arena.async_destroy().connect( _done_receiver{ &first } );
        first_op.start();
        ctx.core.run_n( 4 );
        CHECK( first );
        CHECK( !late );

        late_op.start();
        ctx.core.run_n( 4 );
        CHECK( late );

        auto again_op = arena.async_destroy().connect( _done_receiver{ &again } );
        again_op.start();
        ctx.core.run_n( 4 );
        CHECK( again );
        CHECK( !ctx.core.run_once() );
}

namespace
{
        /// Counts how often its cleanup is asked for.
        struct counted_cleanup
        {
                int&                              cleanups;
                ll_source< unit, set_value_t() >& src;

                auto async_destroy( task_ctx& )
                {
                        ++cleanups;
                        return src.schedule();
                }
        };
}  // namespace

TEST_CASE( "async_arena - an async_destroy() sender started during a cleanup waits for it" )
{
        nd_mem                           mem;
        task_ctx                         ctx{ mem };
        ll_source< unit, set_value_t() > src;
        int                              cleanups = 0;
        async_arena< task_ctx, nd_mem >  arena( ctx, mem );

        arena.make< counted_cleanup >( cleanups, src ).reset();
        ctx.core.run_n( 4 );
        CHECK( cleanups == 1 );

        bool done = false;
        auto op   = arena.async_destroy().connect( async_arena_test::_done_receiver{ &done } );
        op.start();
        ctx.core.run_n( 4 );
        CHECK( !done );
        CHECK( cleanups == 1 );

        broadcast( src, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 4 );
        CHECK( done );
        CHECK( cleanups == 1 );
        CHECK( mem.live == 0 );
}

namespace
{
        /// Object cleaned up by stopping a holder that never ran.
        struct idle_holder_owner
        {
                task_holder< task_default_cfg, task_ctx, task< void > ( * )( task_ctx& ) > holder;

                explicit idle_holder_owner( task_ctx& ctx )
                  : holder( ctx, &th_stop_aware_task )
                {
                }

                auto async_destroy( task_ctx& )
                {
                        return holder.stop();
                }
        };
}  // namespace

TEST_CASE( "async_arena - a cleanup may stop a holder that was never started" )
{
        nd_mem                          mem;
        task_ctx                        ctx{ mem };
        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        arena.make< idle_holder_owner >( ctx ).reset();
        ctx.core.run_n( 8 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_arena - a receiver of async_destroy() may destroy the operation state" )
{
        nd_mem                          mem;
        task_ctx                        ctx{ mem };
        std::vector< std::string >      log;
        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        for ( int i = 0; i < 2; ++i ) {
                op_slot slot;
                slot.emplace_from( [&] {
                            return arena.async_destroy().connect(
                                self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                ctx.core.run_n( 4 );
                CHECK( slot.untouched() );
        }
        CHECK( log == std::vector< std::string >{ "value", "value" } );
}

TEST_CASE( "async_arena - task_holder lifecycle, freed after last ptr dropped" )
{
        using namespace async_arena_test;

        nd_mem   mem;
        task_ctx ctx{ mem };

        bool                            destroyed = false;
        async_arena< task_ctx, nd_mem > arena( ctx, mem );

        // Spawn a task into the arena.
        auto ptr = arena.make< arena_spawned_task >( ctx, arena_spawned_task::worker, destroyed );
        CHECK( ptr );

        ptr->holder.start();

        // Tick 1: holder.resume() — creates the task coroutine, starts it → task in queue.
        ctx.core.run_once();
        // Tick 2: task runs — suspends at wait_until_stopped, registers stop callback.
        ctx.core.run_once();

        CHECK( !destroyed );

        // Drop the last reference.  refcount → 0 → async_destroy enqueued → arena rescheduled.
        ptr.reset();

        CHECK( !destroyed );  // ~arena_spawned_task not yet called

        // Tick 3: arena.resume() → start_destroy() → holder.stop() called.
        //   request_stop() fires synchronously → stop callback wakes the task → task in queue.
        //   op-state for holder's _done_src.schedule() is stored in the context's memory.
        ctx.core.run_once();

        // Tick 4: task resumes from wait_until_stopped → co_return → set_value on _recv
        //   → holder rescheduled.
        ctx.core.run_once();

        // Tick 5: holder.resume() — task op cleared, stop requested → _done_src.set_value()
        //   → arena destroy-receiver fires → arena rescheduled.
        ctx.core.run_once();

        // Tick 6: arena.resume() → finish_cleanup() → ~arena_spawned_task() → memory freed.
        ctx.core.run_once();

        CHECK( destroyed );

        // Arena is now empty; its shutdown sender should fire on the next tick.
        bool done = false;
        auto op   = arena.async_destroy().connect( _done_receiver{ &done } );
        op.start();
        ctx.core.run_once();
        CHECK( done );
}

// -----------------------------------------------------------------------
// sender_from tests
// -----------------------------------------------------------------------

namespace
{

        // Concept correctness checks
        struct _sf_good_payload
        {
                using completion_signatures = ecor::completion_signatures< set_value_t( int ) >;
                void start( auto& op )
                {
                        op.receiver.set_value( 0 );
                }
        };

        struct _sf_no_sigs
        {
                void start( auto& )
                {
                }
        };

        static_assert( sender_from_payload< _sf_good_payload > );
        static_assert( !sender_from_payload< _sf_no_sigs > );
        static_assert( sender< sender_from< _sf_good_payload > > );

        // --- sync value ---
        struct _sf_sync_ctx
        {
                using completion_signatures = ecor::completion_signatures< set_value_t( int ) >;
                int  value;
                void start( auto& op )
                {
                        op.receiver.set_value( value );
                }
        };

        struct _sf_int_recv
        {
                using receiver_concept = receiver_t;
                int* result;
                void set_value( int v ) noexcept
                {
                        *result = v;
                }
                void set_error( auto&& ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
                empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        // --- sync error ---
        struct _sf_error_ctx
        {
                using completion_signatures =
                    ecor::completion_signatures< set_value_t(), set_error_t( int ) >;
                int  err_val;
                void start( auto& op )
                {
                        op.receiver.set_error( err_val );
                }
        };

        struct _sf_error_recv
        {
                using receiver_concept = receiver_t;
                int* error_result;
                void set_value() noexcept
                {
                }
                void set_error( int e ) noexcept
                {
                        *error_result = e;
                }
                void set_stopped() noexcept
                {
                }
                empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        // --- async value ---
        struct _sf_async_ctx
        {
                using completion_signatures = ecor::completion_signatures< set_value_t( int ) >;
                int                      value;
                std::function< void() >* fire;
                void                     start( auto& op )
                {
                        *fire = [&op, v = value] {
                                op.receiver.set_value( v );
                        };
                }
        };

        // --- stop token ---
        struct _sf_stop_ctx
        {
                using completion_signatures =
                    ecor::completion_signatures< set_value_t( int ), set_stopped_t() >;
                int  value;
                void start( auto& op )
                {
                        if ( get_stop_token( get_env( op.receiver ) ).stop_requested() )
                                op.receiver.set_stopped();
                        else
                                op.receiver.set_value( value );
                }
        };

        struct _sf_stop_recv
        {
                using receiver_concept = receiver_t;
                int*                 result;
                bool*                stopped;
                inplace_stop_source* src;
                void                 set_value( int v ) noexcept
                {
                        *result = v;
                }
                void set_error( auto&& ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                        *stopped = true;
                }
                struct _env
                {
                        inplace_stop_token token;
                        inplace_stop_token query( get_stop_token_t ) const noexcept
                        {
                                return token;
                        }
                };
                _env get_env() const noexcept
                {
                        return _env{ src->get_token() };
                }
        };

        // --- co_await inside task ---
        struct _sf_coro_ctx
        {
                using completion_signatures = ecor::completion_signatures< set_value_t( int ) >;
                int  value;
                void start( auto& op )
                {
                        op.receiver.set_value( value );
                }
        };

}  // anonymous namespace

static task< int > _sf_coro_task( task_ctx&, int& result )
{
        result = co_await sender_from{ _sf_coro_ctx{ 77 } };
        co_return result;
}

TEST_CASE( "sender_from - synchronous value delivery" )
{
        int  result = 0;
        auto op     = sender_from{ _sf_sync_ctx{ 42 } }.connect( _sf_int_recv{ &result } );
        op.start();
        CHECK( result == 42 );
}

TEST_CASE( "sender_from - synchronous error delivery" )
{
        int  error_result = 0;
        auto op = sender_from{ _sf_error_ctx{ 7 } }.connect( _sf_error_recv{ &error_result } );
        op.start();
        CHECK( error_result == 7 );
}

TEST_CASE( "sender_from - asynchronous value delivery" )
{
        int                     result = 0;
        std::function< void() > fire;
        auto op = sender_from{ _sf_async_ctx{ 99, &fire } }.connect( _sf_int_recv{ &result } );
        op.start();
        CHECK( result == 0 );  // not yet delivered
        fire();
        CHECK( result == 99 );
}

TEST_CASE( "sender_from - stop not requested: delivers value" )
{
        int                 result  = 0;
        bool                stopped = false;
        inplace_stop_source src;
        auto                op =
            sender_from{ _sf_stop_ctx{ 5 } }.connect( _sf_stop_recv{ &result, &stopped, &src } );
        op.start();
        CHECK( result == 5 );
        CHECK_FALSE( stopped );
}

TEST_CASE( "sender_from - stop requested before start: fires set_stopped" )
{
        int                 result  = 0;
        bool                stopped = false;
        inplace_stop_source src;
        src.request_stop();
        auto op =
            sender_from{ _sf_stop_ctx{ 5 } }.connect( _sf_stop_recv{ &result, &stopped, &src } );
        op.start();
        CHECK( result == 0 );
        CHECK( stopped );
}

TEST_CASE( "sender_from - co_await inside task delivers value" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      result = 0;
        auto     h      = _sf_coro_task( ctx, result ).connect( _dummy_receiver{} );
        h.start();
        ctx.core.run_once();  // task starts → sender_from fires → awaitable rescheduled
        ctx.core.run_once();  // task resumes → co_return
        CHECK( result == 77 );
}

TEST_CASE( "sender_from - CTAD deduces correct type" )
{
        static_assert( std::same_as<
                       decltype( sender_from{ _sf_sync_ctx{ 0 } } ),
                       sender_from< _sf_sync_ctx > > );
        CHECK( true );
}

// ---------------------------------------------------------------------------
// ecor::just tests

TEST_CASE( "just - static assertions" )
{
        static_assert( sender< _just_value<> > );
        static_assert( sender< _just_value< int > > );
        static_assert( sender< _just_value< int, float > > );

        static_assert( std::same_as<
                       typename _just_value<>::completion_signatures,
                       ecor::completion_signatures< set_value_t() > > );
        static_assert( std::same_as<
                       typename _just_value< int >::completion_signatures,
                       ecor::completion_signatures< set_value_t( int ) > > );
        static_assert( std::same_as<
                       typename _just_value< int, float >::completion_signatures,
                       ecor::completion_signatures< set_value_t( int, float ) > > );

        static_assert( std::same_as< decltype( just( 42 ) ), _just_value< int > > );
        static_assert( std::same_as< decltype( just( 42, 3.14f ) ), _just_value< int, float > > );

        static_assert( noexcept( just() ) );
        CHECK( true );
}

TEST_CASE( "just - zero arguments completes with set_value()" )
{
        bool called = false;
        struct recv
        {
                using receiver_concept = receiver_t;
                bool* called;
                void  set_value() noexcept
                {
                        *called = true;
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };
        auto op = just().connect( recv{ &called } );
        op.start();
        CHECK( called );
}

TEST_CASE( "just - single value delivered to set_value" )
{
        int result = 0;
        struct recv
        {
                using receiver_concept = receiver_t;
                int* result;
                void set_value( int v ) noexcept
                {
                        *result = v;
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };
        auto op = just( 42 ).connect( recv{ &result } );
        op.start();
        CHECK_EQ( result, 42 );
}

TEST_CASE( "just - multiple values delivered to set_value" )
{
        int   ri = 0;
        float rf = 0.f;
        struct recv
        {
                using receiver_concept = receiver_t;
                int*   ri;
                float* rf;
                void   set_value( int i, float f ) noexcept
                {
                        *ri = i;
                        *rf = f;
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };
        auto op = just( 7, 3.14f ).connect( recv{ &ri, &rf } );
        op.start();
        CHECK_EQ( ri, 7 );
        CHECK_EQ( doctest::Approx( 3.14f ), rf );
}

struct jc_recv
{
        using receiver_concept = receiver_t;
        std::vector< std::string >* log;
        void                        set_value( std::string s, int i ) noexcept
        {
                log->push_back( "value " + s + " " + std::to_string( i ) );
        }
        void set_error( std::string e ) noexcept
        {
                log->push_back( "error " + e );
        }
        void set_stopped() noexcept
        {
        }
};

TEST_CASE( "just - an lvalue sender connects again with copies of its values" )
{
        std::vector< std::string > log;
        auto const                 s  = ecor::just( std::string( "ab" ), 3 );
        auto                       o1 = s.connect( jc_recv{ &log } );
        auto                       o2 = ecor::connect( s, jc_recv{ &log } );
        o1.start();
        o2.start();
        CHECK_EQ( log, std::vector< std::string >{ "value ab 3", "value ab 3" } );
        CHECK_EQ( std::get< 0 >( s._vals ), "ab" );
}

TEST_CASE( "just_error - an lvalue sender connects again with a copy of its error" )
{
        std::vector< std::string > log;
        auto const                 s  = ecor::just_error( std::string( "e" ) );
        auto                       o1 = s.connect( jc_recv{ &log } );
        auto                       o2 = ecor::connect( s, jc_recv{ &log } );
        o1.start();
        o2.start();
        CHECK_EQ( log, std::vector< std::string >{ "error e", "error e" } );
        CHECK_EQ( s.err, "e" );
}

struct jc_ptr_recv
{
        using receiver_concept = receiver_t;
        void set_value( std::unique_ptr< int > ) noexcept
        {
        }
        void set_error( std::unique_ptr< int > ) noexcept
        {
        }
        void set_stopped() noexcept
        {
        }
};

TEST_CASE( "just - a move-only value connects only from an rvalue" )
{
        using vs = _just_value< std::unique_ptr< int > >;
        using es = _just_error< std::unique_ptr< int > >;
        static_assert( _connectable< vs, jc_ptr_recv > );
        static_assert( !_connectable< vs const&, jc_ptr_recv > );
        static_assert( _connectable< es, jc_ptr_recv > );
        static_assert( !_connectable< es const&, jc_ptr_recv > );
        static_assert( _connectable< _just_value< int > const&, wa_recv > );
}

static task< int > just_co_await_task( task_ctx& )
{
        co_return co_await just( 99 );
}

TEST_CASE( "just - co_await inside task delivers value" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        int      result = 0;
        struct recv
        {
                using receiver_concept = receiver_t;
                int* result;
                void set_value( int v ) noexcept
                {
                        *result = v;
                }
                void set_error( task_error ) noexcept
                {
                }
                void set_stopped() noexcept
                {
                }
        };
        auto h = just_co_await_task( ctx ).connect( recv{ &result } );
        h.start();
        ctx.core.run_once();  // task runs to co_await just(99), value stored, task rescheduled
        ctx.core.run_once();  // task resumes, co_return 99, receiver gets set_value(99)
        CHECK_EQ( result, 99 );
}

// ---------------------------------------------------------------------------
// _awaitable_expected<T> — construction/copy/move/destruction counting tests

namespace
{
        struct _cv_counts
        {
                int constructs = 0;
                int copies     = 0;
                int moves      = 0;
                int destructs  = 0;
        };

        struct _cv
        {
                _cv_counts* c;
                int         id;

                explicit _cv( int id, _cv_counts* c ) noexcept
                  : c( c )
                  , id( id )
                {
                        ++c->constructs;
                }

                _cv( _cv const& o ) noexcept
                  : c( o.c )
                  , id( o.id )
                {
                        ++c->constructs;
                        ++c->copies;
                }

                _cv( _cv&& o ) noexcept
                  : c( o.c )
                  , id( o.id )
                {
                        ++c->constructs;
                        ++c->moves;
                }

                ~_cv() noexcept
                {
                        ++c->destructs;
                }
        };
}  // namespace

TEST_CASE( "_awaitable_expected<T> - single set_value: one construct, one destruct" )
{
        _cv_counts cnt;
        {
                _awaitable_expected< _cv > exp;
                exp.set_value( 1, &cnt );
                CHECK( cnt.constructs == 1 );
                CHECK( cnt.copies == 0 );
                CHECK( cnt.moves == 0 );
                CHECK( cnt.destructs == 0 );
        }
        CHECK( cnt.constructs == 1 );
        CHECK( cnt.destructs == 1 );  // destructor cleaned up the single value
}

TEST_CASE(
    "_awaitable_expected<T> - set_value twice: first value is destroyed before overwrite, no leak" )
{
        _cv_counts cnt;
        {
                _awaitable_expected< _cv > exp;

                exp.set_value( 1, &cnt );
                CHECK( cnt.constructs == 1 );
                CHECK( cnt.destructs == 0 );

                exp.set_value( 2, &cnt );  // must destroy the first value before placement-new
                CHECK( cnt.constructs == 2 );
                CHECK( cnt.destructs == 1 );  // first value destroyed before overwrite
        }
        // second value destroyed by ~_awaitable_expected — no net leak
        CHECK( cnt.constructs == 2 );
        CHECK( cnt.destructs == 2 );
}


// ─── request_source ───────────────────────────────────────────────────────────

namespace
{
        using rq_log = std::vector< std::string >;
        using rq_source =
            request_source< int, set_value_t( int ), set_error_t( task_error ), set_stopped_t() >;
        using rq_request = rq_source::request_type;

        /// Receives the answer to a request.
        struct rq_answer_recv
        {
                using receiver_concept = receiver_t;

                rq_log* log;
                char    name;

                void set_value( int v )
                {
                        log->push_back( name + std::string( " value " ) + std::to_string( v ) );
                }

                void set_error( task_error )
                {
                        log->push_back( name + std::string( " error" ) );
                }

                void set_stopped()
                {
                        log->push_back( name + std::string( " stopped" ) );
                }
        };

        /// Receives a request and keeps it in `taken`.
        struct rq_next_recv
        {
                using receiver_concept = receiver_t;

                rq_log*                    log;
                std::vector< rq_request >* taken;
                char                       name;
                inplace_stop_token         token{};

                void set_value( rq_request r )
                {
                        log->push_back(
                            name + std::string( " got " ) + std::to_string( r.data() ) );
                        taken->push_back( std::move( r ) );
                }

                void set_stopped()
                {
                        log->push_back( name + std::string( " stopped" ) );
                }

                [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
                {
                        return { token };
                }
        };

        /// Receives the answer to the request in `held` and destroys that handle.
        struct rq_handle_destroying_recv
        {
                using receiver_concept = receiver_t;

                rq_log*                      log;
                std::optional< rq_request >* held;

                void set_value( int )
                {
                        log->push_back( "value" );
                        held->reset();
                }

                void set_error( task_error )
                {
                        log->push_back( "error" );
                        held->reset();
                }

                void set_stopped()
                {
                        log->push_back( "stopped" );
                        held->reset();
                }
        };

        /// Logs how the answering task ends, and leaves its operation alone.
        struct rq_end_recv
        {
                using receiver_concept = receiver_t;

                rq_log*            log;
                inplace_stop_token token;

                void set_value()
                {
                        log->push_back( "server value" );
                }

                void set_error( task_error )
                {
                        log->push_back( "server error" );
                }

                void set_stopped()
                {
                        log->push_back( "server stopped" );
                }

                [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
                {
                        return { token };
                }
        };

        /// Answers a request as soon as it gets it, with the completion `Tag`. Has no stop token.
        template < typename Tag >
        struct rq_echo_recv
        {
                using receiver_concept = receiver_t;

                void set_value( auto r )
                {
                        if constexpr ( std::same_as< Tag, set_value_t > )
                                r.set_value( r.data() );
                        else if constexpr ( std::same_as< Tag, set_error_t > )
                                r.set_error( task_error::task_unfinished );
                        else
                                r.set_stopped();
                }

                void set_stopped()
                {
                        FAIL( "next() stopped without a stop token" );
                }
        };

        struct rq_descriptor
        {
                using completion_signatures =
                    ecor::completion_signatures< set_value_t( int ), set_stopped_t() >;

                int data;
        };

        /// Answers with what the payload points to, and changes it.
        struct rq_deref_recv
        {
                using receiver_concept = receiver_t;

                void set_value( auto r )
                {
                        int const v = *r.data();
                        *r.data()   = 0;
                        r.set_value( v );
                }

                void set_stopped()
                {
                }
        };

        /// Answers a request carrying a reference, and changes the object it refers to.
        struct rq_reference_recv
        {
                using receiver_concept = receiver_t;

                void set_value( auto r )
                {
                        int const v = std::exchange( r.data(), 0 );
                        r.set_value( v );
                }

                void set_stopped()
                {
                }
        };

        struct rq_descriptor_recv
        {
                using receiver_concept = receiver_t;

                void set_value( auto r )
                {
                        r.set_value( r.data().data );
                }

                void set_stopped()
                {
                }
        };
}  // namespace

static_assert( !std::is_copy_constructible_v< rq_request > );
static_assert( std::is_nothrow_move_constructible_v< rq_request > );
static_assert( std::is_nothrow_move_assignable_v< rq_request > );
static_assert( sizeof( rq_request ) == sizeof( void* ) );

// The layout behind the published flash and RAM figures: measure them again when it changes.
static_assert( sizeof( rq_source ) == 3 * sizeof( void* ) );
static_assert(
    sizeof( connect_type< rq_source::next_sender_type, _dummy_receiver > ) == 9 * sizeof( void* ) );
static_assert(
    sizeof( connect_type< rq_source::sender_type, _dummy_receiver > ) ==
    sizeof( connect_type<
            ll_source< int, set_value_t( int ), set_error_t( task_error ), set_stopped_t() >::
                sender_type,
            _dummy_receiver > ) );

/// Sends 1 to `n` and logs the answers.
template < typename CFG >
static task< void, CFG > rq_client( task_ctx&, rq_source& src, rq_log& log, int n )
{
        for ( int i = 1; i <= n; ++i ) {
                int const v = co_await src.schedule( i );
                log.push_back( "answer " + std::to_string( v ) );
        }
}

/// Answers every request, one scheduler round later, with ten times its payload.
template < typename CFG >
static task< void, CFG > rq_server( task_ctx&, rq_source& src, rq_log& log )
{
        for ( ;; ) {
                auto req = co_await src.next();
                log.push_back( "request " + std::to_string( req.data() ) );
                co_await suspend;
                req.set_value( req.data() * 10 );
        }
}

/// Takes requests in pairs and answers both when the second arrives.
template < typename CFG >
static task< void, CFG > rq_pair_server( task_ctx&, rq_source& src, rq_log& log )
{
        for ( ;; ) {
                auto first = co_await src.next();
                log.push_back( "request " + std::to_string( first.data() ) );
                auto second = co_await src.next();
                first.set_value( 1 );
                second.set_value( 2 );
        }
}

using rq_timeout = ll_source< unit, set_value_t( unit ), set_stopped_t(), get_stopped_t() >;

/// Takes one request, or gives up when `timeout` fires.
static task< void >
rq_server_with_timeout( task_ctx&, rq_source& src, rq_timeout& timeout, rq_log& log )
{
        auto res = co_await ( when_any( src.next(), timeout.schedule() ) | as_variant );
        if ( auto* req = std::get_if< rq_request >( &res ) ) {
                log.push_back( "request" );
                req->set_value( req->data() );
        } else {
                log.push_back( "timeout" );
        }
}

TEST_CASE( "request_source - requests and next() are matched in the order they came" )
{
        rq_source src;
        rq_log    log;

        auto a = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );
        auto b = src.schedule( 2 ).connect( rq_answer_recv{ &log, 'b' } );
        auto c = src.schedule( 3 ).connect( rq_answer_recv{ &log, 'c' } );

        std::vector< rq_request > taken;

        auto x = src.next().connect( rq_next_recv{ &log, &taken, 'x' } );
        auto y = src.next().connect( rq_next_recv{ &log, &taken, 'y' } );
        auto z = src.next().connect( rq_next_recv{ &log, &taken, 'z' } );

        x.start();
        y.start();
        CHECK( log.empty() );
        a.start();
        CHECK( log == rq_log{ "x got 1" } );
        b.start();
        c.start();
        CHECK( log == rq_log{ "x got 1", "y got 2" } );
        z.start();
        CHECK( log == rq_log{ "x got 1", "y got 2", "z got 3" } );
}

TEST_CASE( "request_source - held requests are answered in any order, with any completion" )
{
        rq_source src;
        rq_log    log;

        auto a = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );
        auto b = src.schedule( 2 ).connect( rq_answer_recv{ &log, 'b' } );
        auto c = src.schedule( 3 ).connect( rq_answer_recv{ &log, 'c' } );

        std::vector< rq_request > taken;

        auto x = src.next().connect( rq_next_recv{ &log, &taken, 'x' } );
        auto y = src.next().connect( rq_next_recv{ &log, &taken, 'y' } );
        auto z = src.next().connect( rq_next_recv{ &log, &taken, 'z' } );
        a.start();
        b.start();
        c.start();
        x.start();
        y.start();
        z.start();
        REQUIRE( taken.size() == 3 );
        log.clear();

        taken[2].set_value( 30 );
        CHECK( log == rq_log{ "c value 30" } );
        taken[0].set_error( task_error::task_unfinished );
        CHECK( log == rq_log{ "c value 30", "a error" } );
        taken[1].set_stopped();
        CHECK( log == rq_log{ "c value 30", "a error", "b stopped" } );
}

TEST_CASE( "request_source - a stopped next() takes no request" )
{
        rq_source           src;
        rq_log              log;
        inplace_stop_source stop;

        auto a = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );

        std::vector< rq_request > taken;

        SUBCASE( "while it waits" )
        {
                auto x = src.next().connect( rq_next_recv{ &log, &taken, 'x', stop.get_token() } );
                auto y = src.next().connect( rq_next_recv{ &log, &taken, 'y' } );
                x.start();
                y.start();
                stop.request_stop();
                CHECK( log == rq_log{ "x stopped" } );
                a.start();
                CHECK( log == rq_log{ "x stopped", "y got 1" } );
        }
        SUBCASE( "before it starts, with a request waiting" )
        {
                auto x = src.next().connect( rq_next_recv{ &log, &taken, 'x', stop.get_token() } );
                auto y = src.next().connect( rq_next_recv{ &log, &taken, 'y' } );
                stop.request_stop();
                a.start();
                x.start();
                CHECK( log == rq_log{ "x stopped" } );
                y.start();
                CHECK( log == rq_log{ "x stopped", "y got 1" } );
        }
}

TEST_CASE( "request_source - a stop after next() took a request does nothing" )
{
        rq_source           src;
        rq_log              log;
        inplace_stop_source stop;

        auto a = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );

        std::vector< rq_request > taken;

        auto x = src.next().connect( rq_next_recv{ &log, &taken, 'x', stop.get_token() } );
        SUBCASE( "request first" )
        {
                a.start();
                x.start();
        }
        SUBCASE( "next() first" )
        {
                x.start();
                a.start();
        }
        stop.request_stop();
        CHECK( log == rq_log{ "x got 1" } );
        taken.front().set_value( 2 );
        CHECK( log == rq_log{ "x got 1", "a value 2" } );
}

TEST_CASE( "request_source - a receiver may destroy its next() operation when it completes" )
{
        rq_source           src;
        rq_log              log;
        rq_log              answers;
        inplace_stop_source stop;
        op_slot             slot;

        auto a    = src.schedule( 1 ).connect( rq_answer_recv{ &answers, 'a' } );
        auto next = [&] {
                return src.next().connect( self_destroying_recv{ &log, &slot, stop.get_token() } );
        };

        SUBCASE( "with a request that comes later" )
        {
                slot.emplace_from( next ).start();
                a.start();
                CHECK( log == rq_log{ "value" } );
                CHECK( answers == rq_log{ "a stopped" } );
        }
        SUBCASE( "with a request that waits" )
        {
                a.start();
                slot.emplace_from( next ).start();
                CHECK( log == rq_log{ "value" } );
                CHECK( answers == rq_log{ "a stopped" } );
        }
        SUBCASE( "stopped while it waits" )
        {
                slot.emplace_from( next ).start();
                stop.request_stop();
                CHECK( log == rq_log{ "stopped" } );
                CHECK( answers.empty() );
        }
        SUBCASE( "stopped before it starts" )
        {
                stop.request_stop();
                slot.emplace_from( next ).start();
                CHECK( log == rq_log{ "stopped" } );
                CHECK( answers.empty() );
        }
        CHECK( slot.untouched() );
}

TEST_CASE_TEMPLATE(
    "request_source - a receiver may destroy its request when it is answered",
    Tag,
    set_value_t,
    set_error_t,
    set_stopped_t )
{
        rq_source src;
        rq_log    log;
        op_slot   slot;

        auto  x = src.next().connect( rq_echo_recv< Tag >{} );
        auto& a = slot.emplace_from( [&] {
                return src.schedule( 1 ).connect( self_destroying_recv{ &log, &slot } );
        } );
        SUBCASE( "inside its own start()" )
        {
                x.start();
                a.start();
        }
        SUBCASE( "inside the start() of next()" )
        {
                a.start();
                x.start();
        }
        CHECK( log.size() == 1 );
        if constexpr ( std::same_as< Tag, set_value_t > )
                CHECK( log.front() == "value" );
        else if constexpr ( std::same_as< Tag, set_error_t > )
                CHECK( log.front() == "error" );
        else
                CHECK( log.front() == "stopped" );
        CHECK( slot.untouched() );
}

TEST_CASE( "request_source - an operation destroyed while it waits leaves the source" )
{
        rq_source src;
        rq_log    log;

        auto a = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );

        std::vector< rq_request > taken;
        {
                auto x = src.next().connect( rq_next_recv{ &log, &taken, 'x' } );
                x.start();
        }
        a.start();
        CHECK( log.empty() );
        auto y = src.next().connect( rq_next_recv{ &log, &taken, 'y' } );
        y.start();
        CHECK( log == rq_log{ "y got 1" } );

        {
                auto b = src.schedule( 2 ).connect( rq_answer_recv{ &log, 'b' } );
                b.start();
        }
        auto z = src.next().connect( rq_next_recv{ &log, &taken, 'z' } );
        z.start();
        CHECK( log == rq_log{ "y got 1" } );
}

TEST_CASE_TEMPLATE( "request_source - between two tasks", CFG, task_default_cfg, _owning_cfg )
{
        poison_mem mem;
        {
                task_ctx            ctx{ mem };
                rq_source           src;
                rq_log              log;
                rq_log              ended;
                inplace_stop_source stop;
                op_slot             server_slot;
                op_slot             client_slot;

                server_slot
                    .emplace_from( [&] {
                            return rq_server< CFG >( ctx, src, log )
                                .connect(
                                    self_destroying_recv{
                                        &ended, &server_slot, stop.get_token() } );
                    } )
                    .start();
                client_slot
                    .emplace_from( [&] {
                            return rq_client< CFG >( ctx, src, log, 2 )
                                .connect( self_destroying_recv{ &ended, &client_slot } );
                    } )
                    .start();

                CHECK( ctx.core.run_once() );  // server: next()
                CHECK( ctx.core.run_once() );  // client: sends 1
                CHECK( log.empty() );
                CHECK( ctx.core.run_once() );  // server: takes 1
                CHECK( log == rq_log{ "request 1" } );
                CHECK( ctx.core.run_once() );  // server: answers 1
                CHECK( log == rq_log{ "request 1" } );
                CHECK( ctx.core.run_once() );  // client: gets the answer, sends 2
                CHECK( log == rq_log{ "request 1", "answer 10" } );
                CHECK( ctx.core.run_once() );  // server: takes 2
                CHECK( log == rq_log{ "request 1", "answer 10", "request 2" } );
                CHECK( ctx.core.run_once() );  // server: answers 2
                CHECK( ended.empty() );
                CHECK( ctx.core.run_once() );  // client: gets the answer, ends
                CHECK( log == rq_log{ "request 1", "answer 10", "request 2", "answer 20" } );
                CHECK( ended == rq_log{ "value" } );
                CHECK( !ctx.core.run_once() );

                stop.request_stop();
                CHECK( ended == rq_log{ "value", "stopped" } );
                CHECK( !ctx.core.run_once() );
                CHECK( server_slot.untouched() );
                CHECK( client_slot.untouched() );
        }
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

TEST_CASE( "request_source - task_holder::stop() ends a task that waits in next()" )
{
        nd_mem      mem;
        task_ctx    ctx{ mem };
        rq_source   src;
        rq_log      log;
        bool        done = false;
        task_holder h{ ctx, [&]( task_ctx& c ) {
                              return rq_server< task_default_cfg >( c, src, log );
                      } };
        h.start();
        while ( ctx.core.run_once() ) {
        }

        auto op = h.stop().connect( th_done_recv{ &done } );
        op.start();
        CHECK( !done );
        CHECK( ctx.core.run_once() );
        CHECK( done );
        CHECK( !ctx.core.run_once() );
}

TEST_CASE( "request_source - a request dropped without an answer completes as stopped" )
{
        rq_source src;
        rq_log    log;

        auto a = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );
        auto b = src.schedule( 2 ).connect( rq_answer_recv{ &log, 'b' } );

        std::vector< rq_request > taken;

        auto x = src.next().connect( rq_next_recv{ &log, &taken, 'x' } );
        auto y = src.next().connect( rq_next_recv{ &log, &taken, 'y' } );
        a.start();
        b.start();
        x.start();
        y.start();
        log.clear();

        SUBCASE( "destroyed" )
        {
                taken.clear();
                CHECK( log.size() == 2 );
                CHECK( std::ranges::count( log, "a stopped" ) == 1 );
                CHECK( std::ranges::count( log, "b stopped" ) == 1 );
        }
        SUBCASE( "destroyed after a move" )
        {
                {
                        rq_request req = std::move( taken[0] );
                        CHECK( req.data() == 1 );
                        CHECK( log.empty() );
                }
                CHECK( log == rq_log{ "a stopped" } );
                taken.clear();
                CHECK( log == rq_log{ "a stopped", "b stopped" } );
        }
        SUBCASE( "replaced by another" )
        {
                taken[0] = std::move( taken[1] );
                CHECK( log == rq_log{ "a stopped" } );
                CHECK( taken[0].data() == 2 );
                taken[0].set_value( 20 );
                taken.clear();
                CHECK( log == rq_log{ "a stopped", "b value 20" } );
        }
        SUBCASE( "assigned to itself" )
        {
                auto& same = taken[0];
                taken[0]   = std::move( same );
                CHECK( log.empty() );
                CHECK( taken[0].data() == 1 );
        }
        SUBCASE( "answered before" )
        {
                taken[0].set_value( 10 );
                taken[1].set_error( task_error::task_unfinished );
                taken.clear();
                CHECK( log == rq_log{ "a value 10", "b error" } );
        }
}

TEST_CASE( "request_source - an answer may destroy the handle it is given through" )
{
        rq_source                   src;
        rq_log                      log;
        rq_log                      got;
        std::optional< rq_request > held;

        auto a = src.schedule( 1 ).connect( rq_handle_destroying_recv{ &log, &held } );

        std::vector< rq_request > taken;

        auto x = src.next().connect( rq_next_recv{ &got, &taken, 'x' } );
        a.start();
        x.start();
        held.emplace( std::move( taken.front() ) );

        SUBCASE( "with set_value()" )
        {
                held->set_value( 1 );
                CHECK( log == rq_log{ "value" } );
        }
        SUBCASE( "with set_error()" )
        {
                held->set_error( task_error::task_unfinished );
                CHECK( log == rq_log{ "error" } );
        }
        SUBCASE( "with set_stopped()" )
        {
                held->set_stopped();
                CHECK( log == rq_log{ "stopped" } );
        }
        CHECK( !held );
}

TEST_CASE( "request_source - a receiver may destroy a request that is dropped" )
{
        rq_source src;
        rq_log    log;
        op_slot   slot;

        auto& a = slot.emplace_from( [&] {
                return src.schedule( 1 ).connect( self_destroying_recv{ &log, &slot } );
        } );

        std::vector< rq_request > taken;
        rq_log                    got;

        auto x = src.next().connect( rq_next_recv{ &got, &taken, 'x' } );
        a.start();
        x.start();
        CHECK( log.empty() );
        taken.clear();
        CHECK( log == rq_log{ "stopped" } );
        CHECK( slot.untouched() );
}

TEST_CASE_TEMPLATE(
    "request_source - a task destroyed while it holds a request releases the sender",
    CFG,
    task_default_cfg,
    _owning_cfg )
{
        poison_mem mem;
        {
                task_ctx            ctx{ mem };
                rq_source           src;
                rq_log              log;
                rq_log              ended;
                inplace_stop_source stop;
                op_slot             server_slot;
                op_slot             client_slot;

                client_slot
                    .emplace_from( [&] {
                            return rq_client< CFG >( ctx, src, log, 2 )
                                .connect( self_destroying_recv{ &ended, &client_slot } );
                    } )
                    .start();
                server_slot
                    .emplace_from( [&] {
                            return rq_pair_server< CFG >( ctx, src, log )
                                .connect( rq_end_recv{ &ended, stop.get_token() } );
                    } )
                    .start();
                CHECK( ctx.core.run_once() );  // client: sends 1
                CHECK( ctx.core.run_once() );  // server: next() gets 1

                SUBCASE( "destroyed before it resumes with the request" )
                {
                        CHECK( log.empty() );
                }
                SUBCASE( "destroyed while it works on the request" )
                {
                        CHECK( ctx.core.run_once() );  // server: takes 1
                        CHECK( log == rq_log{ "request 1" } );
                }
                SUBCASE( "stopped while it works on the request" )
                {
                        CHECK( ctx.core.run_once() );  // server: takes 1
                        stop.request_stop();           // server: its second next() stops
                        CHECK( ended == rq_log{ "server stopped" } );
                        ended.clear();
                }
                server_slot.destroy();
                CHECK( std::ranges::count( ended, "stopped" ) == 1 );
                CHECK( client_slot.untouched() );
                CHECK( !ctx.core.run_once() );
        }
        CHECK( mem.all_freed() );
        CHECK( mem.freed_untouched() );
}

TEST_CASE( "request_source - task_holder::stop() releases the sender of a held request" )
{
        nd_mem      mem;
        task_ctx    ctx{ mem };
        rq_source   src;
        rq_log      log;
        bool        done = false;
        auto        a    = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );
        task_holder h{ ctx, [&]( task_ctx& c ) {
                              return rq_pair_server< task_default_cfg >( c, src, log );
                      } };
        a.start();
        h.start();
        while ( log.empty() )
                REQUIRE( ctx.core.run_once() );
        CHECK( log == rq_log{ "request 1" } );

        auto op = h.stop().connect( th_done_recv{ &done } );
        op.start();
        while ( ctx.core.run_once() ) {
        }
        CHECK( done );
        CHECK( log == rq_log{ "request 1", "a stopped" } );
}

TEST_CASE( "request_source - when_any drops a request that its receiver ignores" )
{
        rq_source  src;
        rq_timeout timeout;
        rq_log     log;
        rq_log     raced;
        op_slot    slot;

        auto a = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );
        slot.emplace_from( [&] {
                    return when_any( src.next(), timeout.schedule() )
                        .connect( self_destroying_recv{ &raced, &slot } );
            } )
            .start();
        a.start();
        CHECK( raced.empty() );
        CHECK( log.empty() );
        CHECK( timeout.drain_stopped() == 1 );
        CHECK( raced == rq_log{ "value" } );
        CHECK( log == rq_log{ "a stopped" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "request_source - next() raced against a timeout" )
{
        nd_mem     mem;
        task_ctx   ctx{ mem };
        rq_source  src;
        rq_timeout timeout;
        rq_log     log;

        auto run = [&] {
                while ( ctx.core.run_once() ) {
                }
        };

        auto first = rq_server_with_timeout( ctx, src, timeout, log ).connect( _dummy_receiver{} );
        first.start();
        run();
        CHECK( log.empty() );
        broadcast( timeout, []( auto& e ) {
                e.set_value( unit{} );
        } );
        run();
        CHECK( log == rq_log{ "timeout" } );

        // The request finds no `next()` left over from the race.
        auto a = src.schedule( 1 ).connect( rq_answer_recv{ &log, 'a' } );
        a.start();
        run();
        CHECK( log == rq_log{ "timeout" } );

        auto second = rq_server_with_timeout( ctx, src, timeout, log ).connect( _dummy_receiver{} );
        second.start();
        run();
        CHECK( log == rq_log{ "timeout" } );
        CHECK( timeout.drain_stopped() == 1 );
        run();
        CHECK( log == rq_log{ "timeout", "request", "a value 1" } );
}

TEST_CASE( "request_source - a stop request does not end schedule()" )
{
        rq_source           src;
        rq_log              log;
        inplace_stop_source stop;
        op_slot             slot;

        auto  x = src.next().connect( rq_echo_recv< set_value_t >{} );
        auto& a = slot.emplace_from( [&] {
                return src.schedule( 1 ).connect(
                    self_destroying_recv{ &log, &slot, stop.get_token() } );
        } );
        SUBCASE( "requested before it starts" )
        {
                stop.request_stop();
                a.start();
        }
        SUBCASE( "requested while it waits" )
        {
                a.start();
                stop.request_stop();
        }
        CHECK( log.empty() );
        x.start();
        CHECK( log == rq_log{ "value" } );
}

TEST_CASE( "request_source - schedule() without a payload sends a default one" )
{
        rq_source src;
        rq_log    log;

        auto x = src.next().connect( rq_echo_recv< set_value_t >{} );
        auto a = src.schedule().connect( rq_answer_recv{ &log, 'a' } );
        a.start();
        x.start();
        CHECK( log == rq_log{ "a value 0" } );
}

TEST_CASE( "request_source - a move-only payload" )
{
        request_source< std::unique_ptr< int >, set_value_t( int ), set_stopped_t() > src;
        std::vector< int >                                                            log;

        auto x = src.next().connect( rq_deref_recv{} );
        auto a = src.schedule( std::make_unique< int >( 4 ) ).connect( int_log_receiver{ &log } );
        x.start();
        a.start();
        CHECK( log == std::vector< int >{ 4 } );
}

TEST_CASE( "request_source - schedule copies a payload passed as an lvalue" )
{
        request_source< std::shared_ptr< int >, set_value_t( int ), set_stopped_t() > src;
        std::vector< int >                                                            log;
        auto const val = std::make_shared< int >( 4 );

        auto x = src.next().connect( rq_deref_recv{} );
        auto a = src.schedule( val ).connect( int_log_receiver{ &log } );
        CHECK( val.use_count() == 2 );
        x.start();
        a.start();
        CHECK( log == std::vector< int >{ 4 } );
}

TEST_CASE( "request_source - a reference payload refers to the caller's object" )
{
        request_source< int&, set_value_t( int ), set_stopped_t() > src;
        std::vector< int >                                          log;
        int                                                         val = 4;

        auto x = src.next().connect( rq_reference_recv{} );
        auto a = src.schedule( val ).connect( int_log_receiver{ &log } );
        val    = 5;
        x.start();
        a.start();
        CHECK( log == std::vector< int >{ 5 } );
        CHECK( val == 0 );
}

TEST_CASE( "request_source - a payload that declares the answers itself" )
{
        request_source< rq_descriptor > src;
        std::vector< int >              log;

        auto x = src.next().connect( rq_descriptor_recv{} );
        auto a = src.schedule( rq_descriptor{ 4 } ).connect( int_log_receiver{ &log } );
        a.start();
        x.start();
        CHECK( log == std::vector< int >{ 4 } );
}

}  // namespace ecor
