/// MIT License
///
/// Copyright (c) 2025-2026 koniarik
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

#include "./util.hpp"
#include "doctest.h"
#include "ecor/ecor.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <functional>
#include <memory>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

namespace ecor
{
namespace
{

        /// Payload with a distinct, larger footprint than `int`, used to check that nodes of very
        /// different sizes coexist in one queue.
        struct blob
        {
                uint8_t data[64]{};
                int     tag = 0;

                blob() = default;
                explicit blob( int t )
                  : tag( t )
                {
                }
        };

        /// Counts live instances so tests can assert that payloads are destroyed exactly once.
        struct tracked
        {
                static inline int alive = 0;

                int id = 0;

                explicit tracked( int i )
                  : id( i )
                {
                        ++alive;
                }
                tracked( tracked&& o ) noexcept
                  : id( o.id )
                {
                        ++alive;
                }
                tracked& operator=( tracked&& ) = delete;
                tracked( tracked const& )       = delete;
                ~tracked()
                {
                        --alive;
                }
        };

        /// Counts move-constructions, so a test can show that delivery itself performs none.
        struct counted
        {
                static inline int moves = 0;

                int id = 0;

                explicit counted( int i )
                  : id( i )
                {
                }
                counted( counted&& o ) noexcept
                  : id( o.id )
                {
                        ++moves;
                }
                counted& operator=( counted&& ) = delete;
                counted( counted const& )       = delete;
        };

        /// Neither movable nor copyable: it can only be constructed in place.
        struct pinned
        {
                int id = 0;

                explicit pinned( int i )
                  : id( i )
                {
                }
                pinned( pinned&& ) = delete;
        };

        /// An `inplace_variant` and an `async_queue` over the distinct types
        /// `std::integral_constant< std::size_t, I >...`.
        template < typename Seq >
        struct over_types;

        template < std::size_t... I >
        struct over_types< std::index_sequence< I... > >
        {
                using variant = inplace_variant< std::integral_constant< std::size_t, I >... >;

                template < typename CFG >
                using queue = async_queue< CFG, std::integral_constant< std::size_t, I >... >;
        };
        using over_255_types = over_types< std::make_index_sequence< 255 > >;

        /// Reads the delivered event without keeping it, which is all the borrowed reference
        /// allows.
        struct borrow_recv
        {
                using receiver_concept = receiver_t;

                int* seen;

                void set_value( counted& ev )
                {
                        *seen = ev.id;
                }

                void set_stopped()
                {
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// Receiver for `pop()`: records every completion as a string so ordering is easy to
        /// assert.
        struct pop_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;
                inplace_stop_token          token{};

                void set_value( int v )
                {
                        log->push_back( "int:" + std::to_string( v ) );
                }

                void set_value( std::string v )
                {
                        log->push_back( "str:" + v );
                }

                void set_stopped()
                {
                        log->push_back( "stopped" );
                }

                [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
                {
                        return { token };
                }
        };

        /// Same as `pop_recv`, but with no stop token in its environment — exercises the branch
        /// where no `inplace_stop_callback` is registered at all.
        struct plain_pop_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;

                void set_value( int v )
                {
                        log->push_back( "int:" + std::to_string( v ) );
                }

                void set_value( std::string v )
                {
                        log->push_back( "str:" + v );
                }

                void set_stopped()
                {
                        log->push_back( "stopped" );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// Receiver for `push()` and `close()`.
        struct sig_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;
                std::string                 name;
                inplace_stop_token          token{};

                void set_value()
                {
                        log->push_back( name + ":value" );
                }

                void set_stopped()
                {
                        log->push_back( name + ":stopped" );
                }

                [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
                {
                        return { token };
                }
        };

        /// Everything opted in — most tests exercise cancellation and shutdown, which the
        /// default configuration deliberately omits — and element types such as `std::string`
        /// admitted.
        struct nd_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr async_queue_api pop_api      = async_queue_api::cancellable;
                static constexpr async_queue_api push_api     = async_queue_api::cancellable;
                static constexpr bool            is_closeable = true;
                static constexpr bool            trivially_copyable_only = false;
        };

        struct cb_cfg : queue_default_cfg< circular_buffer_memory< uint16_t > >
        {
                static constexpr async_queue_api pop_api      = async_queue_api::cancellable;
                static constexpr async_queue_api push_api     = async_queue_api::cancellable;
                static constexpr bool            is_closeable = true;
        };

        /// Closeable, but neither waiter kind reacts to a stop token.
        /// Closeable and fully asynchronous, but neither direction reacts to a stop token.
        struct unstoppable_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr async_queue_api pop_api      = async_queue_api::parking;
                static constexpr async_queue_api push_api     = async_queue_api::parking;
                static constexpr bool            is_closeable = true;
        };

        template < typename Q >
        concept _has_core_member = requires( Q& q ) { q._core; };

        template < typename Q >
        concept _has_push_internal =
            requires( Q& q, _queue_node_desc const& d, void* p ) { q._push( d, p ); };

        template < typename Q >
        concept _has_pop = requires( Q& q ) { q.pop(); };

        template < typename Q >
        concept _has_try_pop = requires( Q& q ) { q.try_pop(); };

        template < typename Q >
        concept _has_push = requires( Q& q ) { q.push( 0 ); };

        template < typename Q >
        concept _has_close = requires( Q& q ) { q.close(); };

        template < typename Q >
        concept _has_closed = requires( Q& q ) { q.closed(); };

        /// The default configuration: nothing optional at all.
        using minimal_cfg = queue_default_cfg< nd_mem >;

        /// The default plus `pop()`, for tests that exercise the async dequeue with no
        /// cancellation or shutdown around it, admitting element types that count their moves.
        struct pop_only_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr async_queue_api pop_api                 = async_queue_api::parking;
                static constexpr bool            trivially_copyable_only = false;
        };

        /// The default, admitting element types that are not trivially copyable.
        struct typed_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr bool trivially_copyable_only = false;
        };

        /// Not trivially copyable, for its copy constructor, yet trivially destructible.
        struct copy_noted
        {
                int v = 0;

                copy_noted() = default;
                copy_noted( copy_noted const& o ) noexcept
                  : v( o.v )
                {
                }
                copy_noted( copy_noted&& ) noexcept = default;
        };

        /// Receiver with no `set_stopped()` at all — only connectable to a queue whose
        /// completion signatures omit it.
        struct value_only_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;

                void set_value( int v )
                {
                        log->push_back( "int:" + std::to_string( v ) );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// Consumers stay cancellable, producers do not.
        struct cb_no_producer_stop_cfg : queue_default_cfg< circular_buffer_memory< uint16_t > >
        {
                static constexpr async_queue_api pop_api      = async_queue_api::cancellable;
                static constexpr async_queue_api push_api     = async_queue_api::parking;
                static constexpr bool            is_closeable = true;
        };

        /// Consumers are cancellable and the queue cannot close: a parked consumer stops only
        /// through its receiver's token.
        struct cancellable_no_close_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr async_queue_api pop_api = async_queue_api::cancellable;
        };

        using q_t = async_queue< nd_cfg, int, std::string >;

}  // namespace

TEST_CASE( "inplace_variant - empty state" )
{
        inplace_variant< int, std::string > v;

        CHECK( !v );
        CHECK( v.index() == v.npos );
        CHECK( !v.holds< int >() );
        CHECK( v.get_if< int >() == nullptr );

        int visited = 0;
        CHECK( !v.visit( [&]( auto& ) {
                ++visited;
        } ) );
        CHECK( visited == 0 );
}

TEST_CASE( "inplace_variant - emplace, holds, get and visit" )
{
        q_t::value_type v;
        CHECK( v.emplace< int >( 42 ) == 42 );

        CHECK( v );
        CHECK( v.index() == 0 );
        CHECK( v.holds< int >() );
        CHECK( !v.holds< std::string >() );
        CHECK( v.get< int >() == 42 );
        REQUIRE( v.get_if< int >() != nullptr );
        CHECK( *v.get_if< int >() == 42 );
        CHECK( v.get_if< std::string >() == nullptr );

        int seen = 0;
        CHECK( v.visit( [&]( auto& x ) {
                if constexpr ( std::same_as< std::remove_reference_t< decltype( x ) >, int > )
                        seen = x;
        } ) );
        CHECK( seen == 42 );
}

TEST_CASE( "inplace_variant - storage fits the largest alternative" )
{
        using v_t = inplace_variant< uint8_t, blob >;
        static_assert( v_t::storage_size == sizeof( blob ) );
        static_assert( alignof( v_t ) >= alignof( blob ) );

        v_t v;
        v.emplace< blob >( 5 );
        CHECK( v.holds< blob >() );
        CHECK( v.get< blob >().tag == 5 );

        v.emplace< uint8_t >( 9 );
        CHECK( v.holds< uint8_t >() );
        CHECK( !v.holds< blob >() );
        CHECK( v.get< uint8_t >() == 9 );
}

TEST_CASE( "inplace_variant - the storage is the first base, the index the second" )
{
        inplace_variant< uint8_t, int, double > v;
        static_assert( decltype( v )::npos == 255 );
        static_assert( sizeof( inplace_variant< int > ) == 2 * sizeof( std::size_t ) );
        CHECK( !v );
        v.emplace< int >( 7 );
        CHECK( v.index() == 1 );
        CHECK( static_cast< void* >( &v ) == v._data() );
        CHECK( static_cast< void* >( &v.get< int >() ) == v._data() );
}

TEST_CASE( "inplace_variant - emplace_empty constructs without a preceding reset" )
{
        tracked::alive = 0;
        {
                inplace_variant< tracked, int > v;
                CHECK( v.emplace_empty< tracked >( 4 ).id == 4 );
                CHECK( v.holds< tracked >() );
                CHECK( v.index() == 0 );
                CHECK( tracked::alive == 1 );

                // Same result as emplace() on an empty variant.
                inplace_variant< tracked, int > w;
                w.emplace< tracked >( 4 );
                CHECK( w.index() == v.index() );
                CHECK( w.get< tracked >().id == v.get< tracked >().id );
        }
        CHECK( tracked::alive == 0 );
}

TEST_CASE( "inplace_variant - emplace_empty_from constructs an alternative that cannot move" )
{
        inplace_variant< int, pinned > v;

        auto& p = v.emplace_empty_from< pinned >( [] {
                return pinned{ 3 };
        } );
        CHECK( v.holds< pinned >() );
        CHECK( &p == &v.get< pinned >() );
        CHECK( p.id == 3 );
}

TEST_CASE( "inplace_variant - holds 255 alternatives, every index below npos" )
{
        using v_t  = over_255_types::variant;
        using last = std::integral_constant< std::size_t, 254 >;

        v_t v;
        v.emplace< last >();
        CHECK( v.holds< last >() );
        CHECK( v.index() == 254 );
        CHECK( v.index() < v_t::npos );
}

TEST_CASE( "inplace_variant - emplace over an existing value destroys it" )
{
        tracked::alive = 0;
        {
                inplace_variant< tracked, int > v;
                v.emplace< tracked >( 1 );
                CHECK( tracked::alive == 1 );

                v.emplace< tracked >( 2 );
                CHECK( tracked::alive == 1 );
                CHECK( v.get< tracked >().id == 2 );

                v.emplace< int >( 3 );
                CHECK( tracked::alive == 0 );
                CHECK( v.holds< int >() );
        }
        CHECK( tracked::alive == 0 );
}

TEST_CASE( "inplace_variant - move and reset destroy the payload once" )
{
        tracked::alive = 0;
        {
                inplace_variant< tracked > a;
                a.emplace< tracked >( 7 );
                CHECK( tracked::alive == 1 );

                inplace_variant< tracked > b{ std::move( a ) };
                CHECK( !a );
                CHECK( b );
                CHECK( b.get< tracked >().id == 7 );
                CHECK( tracked::alive == 1 );

                inplace_variant< tracked > c;
                c = std::move( b );
                CHECK( !b );
                CHECK( c.get< tracked >().id == 7 );
                CHECK( tracked::alive == 1 );

                c.reset();
                CHECK( !c );
                CHECK( tracked::alive == 0 );
        }
        CHECK( tracked::alive == 0 );
}

TEST_CASE( "inplace_variant - destructor releases the payload" )
{
        tracked::alive = 0;
        {
                inplace_variant< tracked > v;
                v.emplace< tracked >( 1 );
                CHECK( tracked::alive == 1 );
        }
        CHECK( tracked::alive == 0 );
}

TEST_CASE( "async_queue - synchronous push and pop keep one FIFO across types" )
{
        nd_mem mem;
        q_t    q{ mem };

        CHECK( q.empty() );
        CHECK( q.size() == 0 );
        CHECK( !q.closed() );

        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( std::string{ "a" } ) );
        CHECK( q.try_push( 2 ) );

        CHECK( q.size() == 3 );
        CHECK( !q.empty() );

        auto h1 = q.try_pop();
        REQUIRE( h1 );
        CHECK( h1.holds< int >() );
        CHECK( h1.get< int >() == 1 );

        auto h2 = q.try_pop();
        REQUIRE( h2 );
        CHECK( h2.holds< std::string >() );
        CHECK( h2.get< std::string >() == "a" );

        auto h3 = q.try_pop();
        REQUIRE( h3 );
        CHECK( h3.holds< int >() );
        CHECK( h3.get< int >() == 2 );

        CHECK( q.empty() );
        CHECK( !q.try_pop() );
}

TEST_CASE( "async_queue - elements of very different sizes coexist" )
{
        nd_mem                               mem;
        async_queue< nd_cfg, uint8_t, blob > q{ mem };

        CHECK( q.try_push( uint8_t{ 3 } ) );
        CHECK( q.try_push( blob{ 9 } ) );

        auto a = q.try_pop();
        REQUIRE( a );
        CHECK( a.holds< uint8_t >() );
        CHECK( a.get< uint8_t >() == 3 );

        auto b = q.try_pop();
        REQUIRE( b );
        CHECK( b.holds< blob >() );
        CHECK( b.get< blob >().tag == 9 );
}

TEST_CASE( "async_queue - takes 255 element types" )
{
        using q_255 = over_255_types::queue< minimal_cfg >;
        using last  = std::integral_constant< std::size_t, 254 >;

        nd_mem mem;
        q_255  q{ mem };
        CHECK( q.try_push( last{} ) );
        auto v = q.try_pop();
        REQUIRE( v );
        CHECK( v.holds< last >() );
        CHECK( v.index() == 254 );
}

TEST_CASE( "async_queue - only trivially copyable element types are admitted by default" )
{
        static_assert( queue_default_cfg< nd_mem >::trivially_copyable_only );
        static_assert( _queue_admits< minimal_cfg, int, uint64_t, blob > );
        static_assert( !_queue_admits< minimal_cfg, int, std::string > );
        static_assert( !_queue_admits< minimal_cfg, counted > );

        // A configuration that turns the check off admits the rest.
        static_assert( !nd_cfg::trivially_copyable_only );
        static_assert( _queue_admits< nd_cfg, int, std::string > );
}

TEST_CASE( "async_queue - the node descriptor's payload offset is where the payload is" )
{
        struct alignas( 16 ) wide
        {
                char c;
        };
        struct nothing
        {
        };

        auto check = []< typename T >( T val ) {
                auto const&         d = _queue_node_desc_of< T, 0 >;
                _queue_node_of< T > n{ d, val };
                auto const          off = reinterpret_cast< unsigned char const* >( &n._val ) -
                                          reinterpret_cast< unsigned char const* >( &n );
                CHECK( d.payload == ( std::is_empty_v< T > ? 0 : sizeof( T ) ) );
                if ( d.payload )
                        CHECK( std::size_t( off ) == d.offset );
        };
        check( uint8_t{ 1 } );
        check( uint64_t{ 2 } );
        check( wide{ 'x' } );
        check( blob{ 3 } );
        check( nothing{} );
}

TEST_CASE( "async_queue - trivially copyable types need no vtable" )
{
        // Every element type trivially copyable: no vtables at all, and every take byte-wise.
        using plain_q = async_queue< minimal_cfg, uint8_t, uint64_t, blob >;
        static_assert( plain_q::_traits::plain );
        static_assert( plain_q::_traits::desc_of< blob >.vt == nullptr );

        nd_mem  mem;
        plain_q q{ mem };
        CHECK( q.try_push( uint8_t{ 7 } ) );
        CHECK( q.try_push( uint64_t{ 0x0123456789abcdefULL } ) );
        CHECK( q.try_push( blob{ 5 } ) );
        auto a = q.try_pop();
        REQUIRE( a );
        CHECK( a.get< uint8_t >() == 7 );
        auto b = q.try_pop();
        REQUIRE( b );
        CHECK( b.get< uint64_t >() == 0x0123456789abcdefULL );
        auto c = q.try_pop();
        REQUIRE( c );
        CHECK( c.get< blob >().tag == 5 );
        CHECK( !q.try_pop() );

        // The decision is per element type: next to a `std::string`, which needs a vtable, an
        // `int` has none, and taking tells the two apart.
        using mixed_q = async_queue< typed_cfg, int, std::string >;
        static_assert( !mixed_q::_traits::plain && !mixed_q::_traits::all_vtables );
        static_assert( mixed_q::_traits::desc_of< int >.vt == nullptr );

        mixed_q m{ mem };
        CHECK( m.try_push( 1 ) );
        CHECK( m.try_push( std::string( 40, 's' ) ) );
        CHECK( m.try_push( 2 ) );
        auto x = m.try_pop();
        REQUIRE( x );
        CHECK( x.get< int >() == 1 );
        auto y = m.try_pop();
        REQUIRE( y );
        CHECK( y.get< std::string >() == std::string( 40, 's' ) );
        auto z = m.try_pop();
        REQUIRE( z );
        CHECK( z.get< int >() == 2 );
        CHECK( !m.try_pop() );

        // pop() delivers by the descriptor's index, so it needs no vtable either.
        using pop_q = async_queue< pop_only_cfg, int >;
        static_assert( pop_q::_traits::plain );
        static_assert( pop_q::_traits::desc_of< int >.vt == nullptr );

        // Runtime CHECKs: the vtables are weak symbols, and GCC under -fsanitize=undefined
        // declines to fold `&weak != nullptr` into a constant expression. A vtable's destroy is
        // never null: a trivially destructible payload shares one empty function.
        using noted_q = async_queue< typed_cfg, copy_noted >;
        CHECK( mixed_q::_traits::desc_of< std::string >.vt != nullptr );
        CHECK( mixed_q::_traits::desc_of< std::string >.vt->destroy != &_queue_node_no_destroy );
        CHECK( noted_q::_traits::desc_of< copy_noted >.vt->destroy == &_queue_node_no_destroy );
}

namespace
{
        using bundle_q_t = async_queue< minimal_cfg, uint8_t, uint64_t, blob >;

        int wrapped_pushes = 0;

        /// Stands in for a firmware's thread-safe wrapper: it does its own work around every push
        /// and is not a template, yet callers pass elements of any type to it.
        bool wrapped_push( bundle_q_t& q, bundle_q_t::push_bundle const& b )
        {
                ++wrapped_pushes;
                return q.try_push( b );
        }
}  // namespace

TEST_CASE( "async_queue - a non-template wrapper pushes any element through push_bundle" )
{
        nd_mem     mem;
        bundle_q_t q{ mem };

        CHECK( wrapped_push( q, uint8_t{ 7 } ) );
        CHECK( wrapped_push( q, uint64_t{ 0x0123456789abcdefULL } ) );
        CHECK( wrapped_push( q, blob{ 5 } ) );
        CHECK( wrapped_pushes == 3 );

        auto a = q.try_pop();
        REQUIRE( a );
        CHECK( a.get< uint8_t >() == 7 );
        auto b = q.try_pop();
        REQUIRE( b );
        CHECK( b.get< uint64_t >() == 0x0123456789abcdefULL );
        auto c = q.try_pop();
        REQUIRE( c );
        CHECK( c.get< blob >().tag == 5 );
        CHECK( !q.try_pop() );
}

TEST_CASE( "async_queue - push_bundle takes an rvalue of any element type" )
{
        using q_t2 = async_queue< nd_cfg, int, std::string >;
        using b_t  = q_t2::push_bundle;
        static_assert( std::is_constructible_v< b_t, int&& > );
        static_assert( !std::is_constructible_v< b_t, int& > );
        static_assert( !std::is_constructible_v< b_t, int const& > );
        static_assert( std::is_constructible_v< b_t, std::string&& > );
        static_assert( !std::is_constructible_v< b_t, std::string& > );
        static_assert( !std::is_constructible_v< b_t, std::string const& > );
        static_assert( !std::is_constructible_v< b_t, long&& > );

        nd_mem      mem;
        q_t2        q{ mem };
        std::string s( 40, 's' );
        CHECK( q.try_push( b_t{ 1 } ) );
        CHECK( q.try_push( b_t{ std::move( s ) } ) );

        // A closed queue refuses the push and leaves the element alone.
        std::ignore = q.close();
        std::string t( 40, 't' );
        CHECK( !q.try_push( b_t{ std::move( t ) } ) );
        CHECK( t == std::string( 40, 't' ) );

        auto h = q.try_pop();
        REQUIRE( h );
        CHECK( h.get< int >() == 1 );
        auto g = q.try_pop();
        REQUIRE( g );
        CHECK( g.get< std::string >() == std::string( 40, 's' ) );
        CHECK( !q.try_pop() );
}

namespace
{
        using typed_bundle_q_t = async_queue< typed_cfg, int, std::string >;

        /// As `wrapped_push`, over element types that are not all trivially copyable.
        bool wrapped_typed_push( typed_bundle_q_t& q, typed_bundle_q_t::push_bundle const& b )
        {
                return q.try_push( b );
        }
}  // namespace

TEST_CASE( "async_queue - a non-template wrapper moves elements that are not trivially copyable" )
{
        nd_mem           mem;
        typed_bundle_q_t q{ mem };
        std::string      s( 40, 'w' );
        CHECK( wrapped_typed_push( q, 7 ) );
        CHECK( wrapped_typed_push( q, std::move( s ) ) );
        CHECK( wrapped_typed_push( q, std::string( "temp" ) ) );

        auto a = q.try_pop();
        REQUIRE( a );
        CHECK( a.get< int >() == 7 );
        auto b = q.try_pop();
        REQUIRE( b );
        CHECK( b.get< std::string >() == std::string( 40, 'w' ) );
        auto c = q.try_pop();
        REQUIRE( c );
        CHECK( c.get< std::string >() == "temp" );
        CHECK( !q.try_pop() );
}

TEST_CASE( "async_queue - destructor destroys items left in the queue" )
{
        tracked::alive = 0;
        {
                nd_mem                         mem;
                async_queue< nd_cfg, tracked > q{ mem };

                CHECK( q.try_push( tracked{ 1 } ) );
                CHECK( q.try_push( tracked{ 2 } ) );
                CHECK( tracked::alive == 2 );
        }
        CHECK( tracked::alive == 0 );
}

TEST_CASE( "async_queue - pop completes immediately when an item is waiting" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;

        CHECK( q.try_push( 5 ) );

        auto op = q.pop().connect( pop_recv{ &log } );
        op.start();

        CHECK( log == std::vector< std::string >{ "int:5" } );
        CHECK( q.empty() );
}

TEST_CASE( "async_queue - pop parks and is completed by a later push" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;

        auto op = q.pop().connect( pop_recv{ &log } );
        op.start();
        CHECK( log.empty() );

        CHECK( q.try_push( std::string{ "hi" } ) );

        CHECK( log == std::vector< std::string >{ "str:hi" } );
        CHECK( q.empty() );
}

TEST_CASE( "async_queue - pop works without a stop token in the environment" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;

        auto op = q.pop().connect( plain_pop_recv{ &log } );
        op.start();
        CHECK( log.empty() );

        CHECK( q.try_push( 11 ) );
        CHECK( log == std::vector< std::string >{ "int:11" } );
}

TEST_CASE( "async_queue - parked consumers are served in FIFO order" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > a_log;
        std::vector< std::string > b_log;

        auto op_a = q.pop().connect( pop_recv{ &a_log } );
        auto op_b = q.pop().connect( pop_recv{ &b_log } );
        op_a.start();
        op_b.start();

        CHECK( q.try_push( 1 ) );
        CHECK( a_log == std::vector< std::string >{ "int:1" } );
        CHECK( b_log.empty() );

        CHECK( q.try_push( 2 ) );
        CHECK( b_log == std::vector< std::string >{ "int:2" } );
}

TEST_CASE( "async_queue - a destroyed parked consumer unlinks itself" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;

        {
                auto op = q.pop().connect( pop_recv{ &log } );
                op.start();
        }

        CHECK( q.try_push( 1 ) );
        CHECK( log.empty() );
        CHECK( q.size() == 1 );
}

TEST_CASE( "async_queue - cancelling a parked consumer completes it eagerly" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;
        inplace_stop_source        src;

        auto op = q.pop().connect( pop_recv{ &log, src.get_token() } );
        op.start();
        CHECK( log.empty() );

        src.request_stop();
        CHECK( log == std::vector< std::string >{ "stopped" } );

        // The waiter must be gone: a later push stays queued.
        CHECK( q.try_push( 1 ) );
        CHECK( q.size() == 1 );
        CHECK( log == std::vector< std::string >{ "stopped" } );
}

TEST_CASE( "async_queue - a consumer started under an already-requested stop is stopped" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;
        inplace_stop_source        src;

        src.request_stop();

        auto op = q.pop().connect( pop_recv{ &log, src.get_token() } );
        op.start();

        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK( q.try_push( 1 ) );
        CHECK( q.size() == 1 );
}

TEST_CASE( "async_queue - a pop() receiver stopped in start() may destroy the operation state" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;
        inplace_stop_source        src;
        op_slot                    slot;
        src.request_stop();

        auto& op = slot.emplace_from( [&] {
                return q.pop().connect( self_destroying_recv{ &log, &slot, src.get_token() } );
        } );
        op.start();

        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "async_queue - a pop() receiver may destroy the operation state when given an item" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;
        op_slot                    slot;

        auto& op = slot.emplace_from( [&] {
                return q.pop().connect( self_destroying_recv{ &log, &slot } );
        } );
        op.start();
        CHECK( q.try_push( 5 ) );

        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
        CHECK( q.empty() );
}

TEST_CASE( "async_queue - push sender completes immediately when there is room" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;

        auto op = q.push( 4 ).connect( sig_recv{ &log, "p" } );
        op.start();

        CHECK( log == std::vector< std::string >{ "p:value" } );
        CHECK( q.size() == 1 );
}

TEST_CASE( "async_queue - a full memory resource parks the producer until a pop frees room" )
{
        uint8_t                            buffer[128]{};
        circular_buffer_memory< uint16_t > mem{ buffer };
        async_queue< cb_cfg, int >         q{ mem };
        std::vector< std::string >         log;

        std::size_t accepted = 0;
        while ( q.try_push( static_cast< int >( accepted ) ) )
                ++accepted;

        REQUIRE( accepted > 0 );
        CHECK( q.size() == accepted );

        // The resource is exhausted, so the producer parks.
        auto op = q.push( 999 ).connect( sig_recv{ &log, "p" } );
        op.start();
        CHECK( log.empty() );
        CHECK( q.size() == accepted );

        // Freeing one node lets the parked producer through.
        auto h = q.try_pop();
        REQUIRE( h );
        CHECK( h.get< int >() == 0 );
        CHECK( log == std::vector< std::string >{ "p:value" } );
        CHECK( q.size() == accepted );
}

namespace
{
        /// A bounded resource, parking, and element types that are not trivially copyable.
        struct cb_typed_cfg : queue_default_cfg< circular_buffer_memory< uint16_t > >
        {
                static constexpr async_queue_api push_api                = async_queue_api::parking;
                static constexpr bool            trivially_copyable_only = false;
        };
}  // namespace

TEST_CASE( "async_queue - a parked producer pushes the value it was given" )
{
        uint8_t                                  buffer[256]{};
        circular_buffer_memory< uint16_t >       mem{ buffer };
        async_queue< cb_typed_cfg, std::string > q{ mem };
        std::vector< std::string >               log;

        std::size_t accepted = 0;
        while ( q.try_push( std::string( "x" ) ) )
                ++accepted;
        REQUIRE( accepted > 0 );

        // Long enough to live on the heap, so a moved-from copy would be visibly empty.
        std::string const payload( 40, 'p' );
        auto              op = q.push( payload ).connect( sig_recv{ &log, "p" } );
        op.start();
        CHECK( log.empty() );

        for ( std::size_t i = 0; i < accepted; ++i ) {
                auto h = q.try_pop();
                REQUIRE( h );
                CHECK( h.get< std::string >() == "x" );
        }
        CHECK( log == std::vector< std::string >{ "p:value" } );
        auto last = q.try_pop();
        REQUIRE( last );
        CHECK( last.get< std::string >() == payload );
}

TEST_CASE( "async_queue - a push that finds no room leaves its element untouched" )
{
        using q_t2 = async_queue< cb_typed_cfg, std::string >;

        uint8_t                            buffer[256]{};
        circular_buffer_memory< uint16_t > mem{ buffer };
        q_t2                               q{ mem };
        while ( q.try_push( std::string( "x" ) ) )
                ;

        std::string s( 40, 'k' );
        CHECK( !q.try_push( q_t2::push_bundle( std::move( s ) ) ) );
        CHECK( s == std::string( 40, 'k' ) );
}

TEST_CASE( "async_queue - cancelling a parked producer completes it eagerly" )
{
        uint8_t                            buffer[128]{};
        circular_buffer_memory< uint16_t > mem{ buffer };
        async_queue< cb_cfg, int >         q{ mem };
        std::vector< std::string >         log;
        inplace_stop_source                src;

        while ( q.try_push( 0 ) )
                ;

        auto op = q.push( 1 ).connect( sig_recv{ &log, "p", src.get_token() } );
        op.start();
        CHECK( log.empty() );

        src.request_stop();
        CHECK( log == std::vector< std::string >{ "p:stopped" } );

        // The producer must be unlinked: freeing room does not complete it a second time.
        auto h = q.try_pop();
        REQUIRE( h );
        CHECK( log == std::vector< std::string >{ "p:stopped" } );
}

TEST_CASE( "async_queue - a push() receiver stopped in start() may destroy the operation state" )
{
        uint8_t                            buffer[128]{};
        circular_buffer_memory< uint16_t > mem{ buffer };
        async_queue< cb_cfg, int >         q{ mem };
        std::vector< std::string >         log;
        inplace_stop_source                src;
        op_slot                            slot;
        src.request_stop();

        while ( q.try_push( 0 ) )
                ;

        auto& op = slot.emplace_from( [&] {
                return q.push( 1 ).connect( self_destroying_recv{ &log, &slot, src.get_token() } );
        } );
        op.start();

        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "async_queue - close stops producers, drains items, then stops consumers" )
{
        uint8_t                            buffer[128]{};
        circular_buffer_memory< uint16_t > mem{ buffer };
        async_queue< cb_cfg, int >         q{ mem };
        std::vector< std::string >         prod_log;
        std::vector< std::string >         cons_log;
        std::vector< std::string >         close_log;

        while ( q.try_push( 7 ) )
                ;
        auto const queued = q.size();
        REQUIRE( queued > 0 );

        auto prod = q.push( 8 ).connect( sig_recv{ &prod_log, "p" } );
        prod.start();
        CHECK( prod_log.empty() );

        auto close_op = q.close().connect( sig_recv{ &close_log, "c" } );

        CHECK( q.closed() );
        CHECK( prod_log == std::vector< std::string >{ "p:stopped" } );

        close_op.start();
        CHECK( close_log.empty() );

        // Items accepted before the close are still delivered.
        for ( std::size_t i = 0; i < queued - 1; ++i )
                CHECK( q.try_pop() );
        CHECK( close_log.empty() );

        CHECK( q.try_pop() );
        CHECK( q.empty() );
        CHECK( close_log == std::vector< std::string >{ "c:value" } );

        // A consumer arriving after the close is stopped at once.
        auto op = q.pop().connect( pop_recv{ &cons_log } );
        op.start();
        CHECK( cons_log == std::vector< std::string >{ "stopped" } );

        CHECK( !q.try_push( 1 ) );
}

TEST_CASE( "async_queue - close stops parked consumers and completes at once when empty" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > cons_log;
        std::vector< std::string > close_log;

        auto op = q.pop().connect( pop_recv{ &cons_log } );
        op.start();

        auto close_op = q.close().connect( sig_recv{ &close_log, "c" } );
        CHECK( cons_log == std::vector< std::string >{ "stopped" } );

        close_op.start();
        CHECK( close_log == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "async_queue - push sender is stopped when the queue is already closed" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;

        auto close_op = q.close().connect( sig_recv{ &log, "c" } );
        close_op.start();
        CHECK( log == std::vector< std::string >{ "c:value" } );

        auto op = q.push( 1 ).connect( sig_recv{ &log, "p" } );
        op.start();
        CHECK( log == std::vector< std::string >{ "c:value", "p:stopped" } );
}

TEST_CASE( "async_queue - pop_api=parking ignores the receiver's stop token" )
{
        nd_mem                              mem;
        async_queue< unstoppable_cfg, int > q{ mem };
        std::vector< std::string >          log;
        inplace_stop_source                 src;

        auto op = q.pop().connect( pop_recv{ &log, src.get_token() } );
        op.start();
        CHECK( log.empty() );

        // No stop callback was registered, so the parked consumer stays parked.
        src.request_stop();
        CHECK( log.empty() );

        // It is still a live waiter and is served by the next push.
        CHECK( q.try_push( 1 ) );
        CHECK( log == std::vector< std::string >{ "int:1" } );

        static_assert(
            !_queue_consumer_stoppable< async_queue< unstoppable_cfg, int >, pop_recv >,
            "cancellation must not be instantiated below queue_api::cancellable" );

        // The stop callback lives in a base that is empty for an unstoppable waiter, so the
        // operation state is measurably smaller.
        static_assert(
            sizeof( decltype( q.pop().connect( pop_recv{ &log } ) ) ) <
                sizeof( decltype( std::declval< async_queue< nd_cfg, int >& >().pop().connect(
                    pop_recv{ &log } ) ) ),
            "an unstoppable consumer must not carry the stop callback" );
        static_assert(
            !_queue_consumer_stoppable< async_queue< queue_default_cfg< nd_mem >, int >, pop_recv >,
            "the default configuration must not be cancellable" );
        static_assert(
            !_has_close< async_queue< queue_default_cfg< nd_mem >, int > >,
            "the default configuration must not be closeable" );
}

TEST_CASE( "async_queue - push_api=parking ignores the receiver's stop token" )
{
        uint8_t                                     buffer[128]{};
        circular_buffer_memory< uint16_t >          mem{ buffer };
        async_queue< cb_no_producer_stop_cfg, int > q{ mem };
        std::vector< std::string >                  log;
        inplace_stop_source                         src;

        while ( q.try_push( 0 ) )
                ;

        auto op = q.push( 1 ).connect( sig_recv{ &log, "p", src.get_token() } );
        op.start();
        CHECK( log.empty() );

        src.request_stop();
        CHECK( log.empty() );

        // Still parked, so freeing room completes it normally.
        CHECK( q.try_pop() );
        CHECK( log == std::vector< std::string >{ "p:value" } );

        // Consumers keep their cancellation in this configuration.
        static_assert(
            _queue_consumer_stoppable< async_queue< cb_no_producer_stop_cfg, int >, pop_recv >,
            "consumer cancellation must survive when only the producer side is lower" );
        static_assert(
            !_queue_producer_stoppable< async_queue< cb_no_producer_stop_cfg, int >, sig_recv >,
            "producer cancellation must be gone" );
}

TEST_CASE( "async_queue - a parked pop() of a queue that cannot close stops through its token" )
{
        using q_nc = async_queue< cancellable_no_close_cfg, int >;
        static_assert( _queue_consumer_stoppable< q_nc, pop_recv > );
        static_assert( !_queue_consumer_stoppable< q_nc, plain_pop_recv > );
        static_assert( !_has_close< q_nc > );

        nd_mem                     mem;
        q_nc                       q{ mem };
        std::vector< std::string > log;
        inplace_stop_source        src;

        auto op = q.pop().connect( pop_recv{ &log, src.get_token() } );
        op.start();
        CHECK( log.empty() );

        src.request_stop();
        CHECK( log == std::vector< std::string >{ "stopped" } );

        // A consumer without a token on the same queue has no stopped row and is served normally.
        std::vector< std::string > plain_log;
        auto                       plain = q.pop().connect( plain_pop_recv{ &plain_log } );
        plain.start();
        CHECK( q.try_push( 3 ) );
        CHECK( plain_log == std::vector< std::string >{ "int:3" } );
        CHECK( q.empty() );
}

TEST_CASE(
    "async_queue - a parked pop_value() of a queue that cannot close stops through its token" )
{
        nd_mem                                       mem;
        async_queue< cancellable_no_close_cfg, int > q{ mem };
        std::vector< std::string >                   log;
        inplace_stop_source                          src;

        auto op = q.pop_value().connect( pop_recv{ &log, src.get_token() } );
        op.start();
        CHECK( log.empty() );

        src.request_stop();
        CHECK( log == std::vector< std::string >{ "stopped" } );

        std::vector< std::string > plain_log;
        auto                       plain = q.pop_value().connect( plain_pop_recv{ &plain_log } );
        plain.start();
        CHECK( q.try_push( 4 ) );
        CHECK( plain_log == std::vector< std::string >{ "int:4" } );
}

TEST_CASE( "async_queue - is_closeable=false removes the shutdown protocol" )
{
        using min_q = async_queue< pop_only_cfg, int >;

        static_assert( !_has_close< min_q >, "close() must not exist on a non-closeable queue" );
        static_assert( !_has_closed< min_q >, "closed() must not exist on a non-closeable queue" );
        static_assert(
            _has_close< async_queue< nd_cfg, int > >, "close() must exist on a closeable queue" );

        // With neither cancellation nor close able to stop a waiter, set_stopped_t() is not in
        // the signatures, so a receiver without set_stopped() connects.
        static_assert(
            std::same_as<
                min_q::_traits::pop_completions_t,
                completion_signatures< set_value_t( int& ) > >,
            "pop() must not promise set_stopped() it can never deliver" );
        static_assert(
            std::same_as<
                min_q::_traits::push_completions_t,
                completion_signatures< set_value_t() > >,
            "push() must not promise set_stopped() it can never deliver" );

        // A closeable queue keeps the signature even with cancellation off.
        static_assert(
            std::same_as<
                async_queue< unstoppable_cfg, int >::_traits::pop_completions_t,
                completion_signatures< set_value_t( int& ), set_stopped_t() > >,
            "close() can still stop a parked consumer, so the signature must remain" );

        nd_mem                     mem;
        min_q                      q{ mem };
        std::vector< std::string > log;

        auto op = q.pop().connect( value_only_recv{ &log } );
        op.start();
        CHECK( log.empty() );

        CHECK( q.try_push( 8 ) );
        CHECK( log == std::vector< std::string >{ "int:8" } );

        CHECK( q.try_push( 9 ) );
        auto h = q.try_pop();
        REQUIRE( h );
        CHECK( h.get< int >() == 9 );
        CHECK( q.empty() );
}

TEST_CASE( "async_queue - layout is pinned, so the README size table cannot drift silently" )
{
        // A tripwire, not a measurement. The table under "Flash cost of each combination" in
        // README.md is .text + .rodata for an ARM target and cannot be checked from a host
        // test. What *can* be checked is the layout underneath it, and in practice the flash
        // figures only move when this layout does.
        //
        // IF ANY ASSERTION BELOW FIRES: the queue's structure changed. Re-measure the README
        // table before editing these numbers — see .claude/skills/code-size for the harness.
        //
        // Sizes are in pointer-sized units so they hold on both the 64-bit host and a 32-bit
        // target.
        constexpr std::size_t ptr = sizeof( void* );

        // The descriptor head is four bytes of narrowed scalars; an allocated node's descriptor
        // adds four more, the node's size, alignment and payload offset, and the pointer to the
        // vtable. The vtable is two function pointers.
        static_assert( sizeof( _queue_desc_head ) == 4 );
        static_assert( sizeof( _queue_node_desc ) == 8 + ptr );
        static_assert( sizeof( _queue_node_vtable ) == 2 * ptr );

        // One shared link node for the whole queue: just the zll header.
        static_assert( sizeof( _queue_link ) == 2 * ptr );

        // A queued item adds its descriptor pointer; a waiter adds the pointer to its waiter
        // type's operations and nothing else.
        static_assert( sizeof( _queue_node ) == 3 * ptr );
        static_assert( sizeof( _queue_waiter ) == 3 * ptr );

        // The core differs between configurations by exactly the `_done` list that
        // `is_closeable` removes, and by nothing else.
        static_assert( sizeof( _queue_core< nd_mem, true > ) == 11 * ptr );
        static_assert( sizeof( _queue_core< nd_mem, false > ) == 9 * ptr );
        static_assert(
            sizeof( _queue_core< nd_mem, true > ) - sizeof( _queue_core< nd_mem, false > ) ==
            2 * ptr );

        // The queue is a thin facade over its core — it adds no state of its own.
        static_assert( sizeof( async_queue< nd_cfg, int, char > ) == 11 * ptr );
        static_assert( sizeof( async_queue< minimal_cfg, int, char > ) == 9 * ptr );

        // The stoppable flags change emitted code, not layout: cancellation state lives in the
        // operation states, not in the queue. Only `is_closeable` moves the object size.
        static_assert(
            sizeof( async_queue< unstoppable_cfg, int, char > ) ==
            sizeof( async_queue< nd_cfg, int, char > ) );
}

TEST_CASE( "async_queue - every queue node reaches _queue_link once" )
{
        // The downcast in _queue_list is sound only for an unambiguous base.
        static_assert( std::derived_from< _queue_node, _queue_link > );
        static_assert( std::derived_from< _queue_waiter, _queue_link > );
}

TEST_CASE( "async_queue - mutable internals are not reachable from outside" )
{
        // The operation states are friends and reach the core directly; nothing else should.
        // Type aliases stay public so the senders and these tests can name them.
        static_assert( !_has_core_member< q_t >, "_core must be private" );
        static_assert( !_has_push_internal< q_t >, "_push must be private" );

        static_assert( requires { typename q_t::_traits::core_t; } );
        static_assert( requires { typename q_t::value_type; } );
}

TEST_CASE( "async_queue - async_queue_api::try_only removes the sender and its per-type dispatch" )
{
        static_assert(
            !_has_pop< async_queue< minimal_cfg, int > > &&
                !_has_push< async_queue< minimal_cfg, int > >,
            "neither sender exists at async_queue_api::try_only" );
        static_assert(
            _has_pop< async_queue< pop_only_cfg, int > >,
            "pop() must exist above async_queue_api::try_only" );
        static_assert(
            !_has_push< async_queue< pop_only_cfg, int > >,
            "the two directions are configured independently" );

        // Cancellation is a state of the sender, not a separate axis: it cannot be asked for
        // without the sender, because `plain` and `stoppable` are values of one enum.
        static_assert( async_queue_api::try_only < async_queue_api::parking );
        static_assert( async_queue_api::parking < async_queue_api::cancellable );

        // Delivery reads the descriptor's index, so a node needs nothing per element type for
        // pop(): a trivially copyable element type has no vtable with pop() or without it.
        static_assert( async_queue< pop_only_cfg, int >::_traits::desc_of< int >.vt == nullptr );

        // try_push/try_pop keep working without the senders.
        nd_mem                          mem;
        async_queue< minimal_cfg, int > q{ mem };
        CHECK( q.try_push( 4 ) );
        auto v = q.try_pop();
        REQUIRE( v );
        CHECK( v.get< int >() == 4 );
}

TEST_CASE( "async_queue - push() shares one operation base across element types and queues" )
{
        using a_t    = async_queue< nd_cfg, int, std::string >;
        using b_t    = async_queue< nd_cfg, blob, std::string >;
        using base_t = _queue_push_op_base_of< a_t, sig_recv >;

        static_assert( std::same_as< base_t, _queue_push_op_base_of< b_t, sig_recv > > );
        static_assert( std::derived_from< _queue_push_op< a_t, int, sig_recv >, base_t > );
        static_assert( std::derived_from< _queue_push_op< a_t, std::string, sig_recv >, base_t > );
        static_assert( std::derived_from< _queue_push_op< b_t, blob, sig_recv >, base_t > );
}

TEST_CASE( "async_queue - queues over one memory resource share their core instantiation" )
{
        using a_t = async_queue< nd_cfg, int, std::string >;
        using b_t = async_queue< nd_cfg, blob, uint8_t, int >;

        static_assert(
            std::same_as< a_t::_traits::core_t, b_t::_traits::core_t >,
            "queue cores must not be instantiated per element-type pack" );
        static_assert(
            std::same_as< a_t::_traits::core_t, _queue_core< nd_mem, true > >,
            "the core must depend only on the memory resource and is_closeable" );
}

/// Coroutine bodies for the task tests below.
///
/// These are free functions rather than coroutine lambdas: the promise allocates the frame
/// through `operator new( size, ctx, args... )`, and for a lambda GCC passes the closure as
/// that first argument while the closure type is still incomplete, which is a hard error
/// rather than a substitution failure. A free function taking `task_ctx&` first avoids it.
static task< void > qu_pop_variant_task( task_ctx&, q_t& q, std::vector< std::string >& log )
{
        for ( int i = 0; i < 2; ++i ) {
                auto v = co_await ( q.pop() | as_variant );
                std::visit(
                    [&]( auto const& x ) {
                            if constexpr (
                                std::same_as< std::remove_cvref_t< decltype( x ) >, int > )
                                    log.push_back( "int:" + std::to_string( x ) );
                            else
                                    log.push_back( "str:" + x );
                    },
                    v );
        }
}

static task< void > qu_push_task( task_ctx&, q_t& q, int& pushed )
{
        co_await q.push( 42 );
        ++pushed;
}

TEST_CASE( "async_queue - a task awaits pop through as_variant" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;

        task_holder h{ ctx, [&]( task_ctx& c ) {
                              return qu_pop_variant_task( c, q, log );
                      } };
        h.start();
        ctx.core.run_n( 4 );
        CHECK( log.empty() );

        CHECK( q.try_push( 3 ) );
        ctx.core.run_n( 4 );
        CHECK( log == std::vector< std::string >{ "int:3" } );

        CHECK( q.try_push( std::string{ "x" } ) );
        ctx.core.run_n( 4 );
        CHECK( log == std::vector< std::string >{ "int:3", "str:x" } );

        auto stop_op = h.stop().connect( _dummy_receiver{} );
        stop_op.start();
        ctx.core.run_n( 8 );
}

namespace
{
        /// Counts live instances and move-constructions.
        struct life_counted
        {
                static inline int alive = 0;
                static inline int moves = 0;

                int id = 0;

                explicit life_counted( int i )
                  : id( i )
                {
                        ++alive;
                }
                life_counted( life_counted&& o ) noexcept
                  : id( o.id )
                {
                        ++alive;
                        ++moves;
                }
                life_counted& operator=( life_counted&& ) = delete;
                life_counted( life_counted const& )       = delete;
                ~life_counted()
                {
                        --alive;
                }
        };

        template < typename T >
        struct keep_recv
        {
                using receiver_concept = receiver_t;

                std::optional< T >* got;

                void set_value( T&& v )
                {
                        got->emplace( std::move( v ) );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        using int_pop_q    = async_queue< pop_only_cfg, int >;
        using unique_pop_q = async_queue< pop_only_cfg, std::unique_ptr< int > >;
        using life_pop_q   = async_queue< pop_only_cfg, life_counted >;
}  // namespace

static task< void > qu_pop_value_int( task_ctx&, int_pop_q& q, std::vector< int >& got )
{
        int v = co_await q.pop_value();
        got.push_back( v );
}

static task< void > qu_pop_value_unique( task_ctx&, unique_pop_q& q, std::vector< int >& got )
{
        auto p = co_await q.pop_value();
        got.push_back( *p );
}

static task< void > qu_pop_value_variant( task_ctx&, q_t& q, std::vector< std::string >& log )
{
        for ( int i = 0; i < 2; ++i ) {
                auto v = co_await ( q.pop_value() | as_variant );
                std::visit(
                    [&]( auto const& x ) {
                            if constexpr (
                                std::same_as< std::remove_cvref_t< decltype( x ) >, int > )
                                    log.push_back( "int:" + std::to_string( x ) );
                            else
                                    log.push_back( "str:" + x );
                    },
                    v );
        }
}

TEST_CASE( "async_queue - a task awaits pop_value() of a single-type queue" )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        int_pop_q          q{ mem };
        std::vector< int > got;

        auto op = qu_pop_value_int( ctx, q, got ).connect( _dummy_receiver{} );
        op.start();
        ctx.core.run_once();
        CHECK( got.empty() );

        CHECK( q.try_push( 5 ) );
        CHECK( got.empty() );

        ctx.core.run_once();
        CHECK( got == std::vector< int >{ 5 } );
        CHECK( q.empty() );
}

TEST_CASE( "async_queue - pop_value() hands a move-only element to a task" )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        unique_pop_q       q{ mem };
        std::vector< int > got;

        CHECK( q.try_push( std::make_unique< int >( 7 ) ) );

        auto op = qu_pop_value_unique( ctx, q, got ).connect( _dummy_receiver{} );
        op.start();
        ctx.core.run_once();
        ctx.core.run_once();
        CHECK( got == std::vector< int >{ 7 } );
        CHECK( q.empty() );
}

TEST_CASE( "async_queue - pop_value() moves the element into its receiver once" )
{
        life_counted::alive = 0;
        life_counted::moves = 0;
        {
                nd_mem                        mem;
                life_pop_q                    q{ mem };
                std::optional< life_counted > got;

                CHECK( q.try_push( life_counted{ 1 } ) );
                CHECK( life_counted::alive == 1 );
                CHECK( life_counted::moves == 1 );

                auto op = q.pop_value().connect( keep_recv< life_counted >{ &got } );
                op.start();
                REQUIRE( got.has_value() );
                CHECK( got->id == 1 );
                CHECK( life_counted::moves == 2 );
                CHECK( life_counted::alive == 1 );
                CHECK( q.empty() );

                got.reset();
                CHECK( life_counted::alive == 0 );
        }
        CHECK( life_counted::alive == 0 );
}

TEST_CASE( "async_queue - a task awaits pop_value() of a multi-type queue through as_variant" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;

        auto op = qu_pop_value_variant( ctx, q, log ).connect( _dummy_receiver{} );
        op.start();
        ctx.core.run_once();
        CHECK( log.empty() );

        CHECK( q.try_push( 3 ) );
        ctx.core.run_once();
        CHECK( log == std::vector< std::string >{ "int:3" } );

        CHECK( q.try_push( std::string{ "x" } ) );
        ctx.core.run_once();
        CHECK( log == std::vector< std::string >{ "int:3", "str:x" } );
}

TEST_CASE( "async_queue - pop_value() and pop() consumers are served in one FIFO" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > a_log, b_log, c_log;

        auto op_a = q.pop_value().connect( pop_recv{ &a_log } );
        auto op_b = q.pop().connect( pop_recv{ &b_log } );
        auto op_c = q.pop_value().connect( pop_recv{ &c_log } );
        op_a.start();
        op_b.start();
        op_c.start();

        CHECK( q.try_push( 1 ) );
        CHECK( a_log == std::vector< std::string >{ "int:1" } );
        CHECK( b_log.empty() );
        CHECK( c_log.empty() );

        CHECK( q.try_push( std::string{ "s" } ) );
        CHECK( b_log == std::vector< std::string >{ "str:s" } );
        CHECK( c_log.empty() );

        CHECK( q.try_push( 3 ) );
        CHECK( c_log == std::vector< std::string >{ "int:3" } );
}

TEST_CASE( "async_queue - pop_value() takes the items queued before close(), then stops" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > cons_log, close_log;

        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( std::string{ "two" } ) );

        auto close_op = q.close().connect( sig_recv{ &close_log, "c" } );
        close_op.start();
        CHECK( close_log.empty() );

        auto first = q.pop_value().connect( pop_recv{ &cons_log } );
        first.start();
        CHECK( cons_log == std::vector< std::string >{ "int:1" } );
        CHECK( close_log.empty() );

        auto second = q.pop_value().connect( pop_recv{ &cons_log } );
        second.start();
        CHECK( cons_log == std::vector< std::string >{ "int:1", "str:two" } );
        CHECK( close_log == std::vector< std::string >{ "c:value" } );

        auto late = q.pop_value().connect( pop_recv{ &cons_log } );
        late.start();
        CHECK( cons_log == std::vector< std::string >{ "int:1", "str:two", "stopped" } );
}

TEST_CASE( "async_queue - close() stops a parked pop_value()" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > cons_log, close_log;

        auto op = q.pop_value().connect( pop_recv{ &cons_log } );
        op.start();
        CHECK( cons_log.empty() );

        auto close_op = q.close().connect( sig_recv{ &close_log, "c" } );
        CHECK( cons_log == std::vector< std::string >{ "stopped" } );

        close_op.start();
        CHECK( close_log == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "async_queue - cancelling a parked pop_value() completes it stopped" )
{
        nd_mem                     mem;
        q_t                        q{ mem };
        std::vector< std::string > log;
        inplace_stop_source        src;

        auto op = q.pop_value().connect( pop_recv{ &log, src.get_token() } );
        op.start();
        CHECK( log.empty() );

        src.request_stop();
        CHECK( log == std::vector< std::string >{ "stopped" } );

        CHECK( q.try_push( 1 ) );
        CHECK( q.size() == 1 );
        CHECK( log == std::vector< std::string >{ "stopped" } );
}

TEST_CASE( "async_queue - a task awaits push" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        q_t      q{ mem };
        int      pushed = 0;

        task_holder h{ ctx, [&]( task_ctx& c ) {
                              return qu_push_task( c, q, pushed );
                      } };
        h.start();
        ctx.core.run_n( 4 );

        CHECK( pushed >= 1 );
        CHECK( q.size() >= 1 );

        auto stop_op = h.stop().connect( _dummy_receiver{} );
        stop_op.start();
        ctx.core.run_n( 8 );
}

namespace
{

        /// Handler with one overload per event type, all returning the same sender type as
        /// `pump_config::sender_type` requires.
        ///
        /// The overloads are ADL free functions rather than members: a member `handle` cannot
        /// itself be a coroutine returning `task`, since a task's promise reads its context from
        /// the first argument and for a member that is `this`.
        struct rec_handler
        {
                std::vector< std::string >* log;
                int                         errors  = 0;
                int                         stopped = 0;

                void on_error( task_error )
                {
                        ++errors;
                }

                void on_stopped()
                {
                        ++stopped;
                }
        };

        task< void > handle( task_ctx& ctx, rec_handler& h, int& ev )
        {
                h.log->push_back( "int:" + std::to_string( ev ) );
                co_await ecor::suspend;
                h.log->push_back( "int-done:" + std::to_string( ev ) );
                std::ignore = ctx;
        }

        task< void > handle( task_ctx& ctx, rec_handler& h, std::string& ev )
        {
                h.log->push_back( "str:" + ev );
                std::ignore = ctx;
                co_return;
        }

        struct pump_cfg : pump_default_cfg< task_ctx, task< void > >
        {
                static constexpr bool is_stoppable = true;
        };
        using pump_t = event_pump< pump_cfg, q_t, rec_handler& >;

        /// A plain queue: trivially copyable elements and no `pop()`.
        using plain_pump_q = async_queue< minimal_cfg, int, blob >;

        struct plain_handler
        {
                std::vector< std::string >* log;
        };

        task< void > handle( task_ctx& ctx, plain_handler& h, int& ev )
        {
                h.log->push_back( "int:" + std::to_string( ev ) );
                std::ignore = ctx;
                co_return;
        }

        task< void > handle( task_ctx& ctx, plain_handler& h, blob& ev )
        {
                h.log->push_back( "blob:" + std::to_string( ev.tag ) );
                std::ignore = ctx;
                co_return;
        }

        using plain_pump_t = event_pump< pump_cfg, plain_pump_q, plain_handler >;

}  // namespace

TEST_CASE( "event_pump - drains events one handler at a time" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;
        rec_handler                h{ &log };

        pump_t p{ ctx, q, h };
        p.start();

        // Idle until something is pushed.
        ctx.core.run_n( 8 );
        CHECK( log.empty() );

        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 16 );
        CHECK( log == std::vector< std::string >{ "int:1", "int-done:1" } );
        CHECK( q.empty() );

        // A burst is handled in order, and never two at once: the suspending int handler must
        // finish before the string handler starts.
        log.clear();
        CHECK( q.try_push( 2 ) );
        CHECK( q.try_push( std::string{ "a" } ) );
        ctx.core.run_n( 32 );
        CHECK( log == std::vector< std::string >{ "int:2", "int-done:2", "str:a" } );
        CHECK( q.empty() );

        auto stop_op = p.stop().connect( _dummy_receiver{} );
        stop_op.start();
        ctx.core.run_n( 16 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - drains a plain queue" )
{
        static_assert( plain_pump_q::_traits::plain );

        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        plain_pump_q               q{ mem };
        std::vector< std::string > log;
        plain_handler              h{ &log };

        plain_pump_t p{ ctx, q, h };
        p.start();
        CHECK( q.try_push( 3 ) );
        CHECK( q.try_push( blob{ 4 } ) );
        ctx.core.run_n( 32 );
        CHECK( log == std::vector< std::string >{ "int:3", "blob:4" } );
        CHECK( q.empty() );

        auto stop_op = p.stop().connect( _dummy_receiver{} );
        stop_op.start();
        ctx.core.run_n( 16 );
}

namespace
{
        struct store_scheduler
        {
                std::optional< task_core_scheduler >* result;

                void operator()( task_core_scheduler sch ) const noexcept
                {
                        *result = sch;
                }
        };

        /// Its sender stores the scheduler that `Query` finds in the pump's environment.
        template < typename Query >
        struct scheduler_handler
        {
                std::optional< task_core_scheduler >* result;

                auto handle( task_ctx& /*ctx*/, int& /*ev*/ ) const
                {
                        return ecor::read_env( Query{} ) | ecor::then( store_scheduler{ result } );
                }
        };

        template < typename Query, bool Stoppable >
        struct scheduler_pump_cfg
          : pump_default_cfg<
                task_ctx,
                decltype( ecor::read_env( Query{} ) | ecor::then( store_scheduler{} ) ) >
        {
                static constexpr bool is_stoppable = Stoppable;
        };

        template < typename Query, bool Stoppable >
        void check_pump_scheduler()
        {
                nd_mem                               mem;
                task_ctx                             ctx{ mem };
                async_queue< minimal_cfg, int >      q{ mem };
                std::optional< task_core_scheduler > result;

                event_pump<
                    scheduler_pump_cfg< Query, Stoppable >,
                    async_queue< minimal_cfg, int >,
                    scheduler_handler< Query > >
                    p{ ctx, q, scheduler_handler< Query >{ &result } };
                p.start();
                CHECK( ctx.core.run_once() );  // the pump parks on the queue
                CHECK( q.try_push( 1 ) );
                CHECK( !result );

                CHECK( ctx.core.run_once() );  // the handler runs
                CHECK( result == ctx.core.sched() );

                CHECK( ctx.core.run_once() );  // the pump parks again
                CHECK( !ctx.core.run_once() );
        }
}  // namespace

TEST_CASE_TEMPLATE(
    "event_pump - tells its handler's sender which scheduler it runs on",
    Query,
    get_scheduler_t,
    get_start_scheduler_t,
    get_delegation_scheduler_t )
{
        check_pump_scheduler< Query, false >();
        check_pump_scheduler< Query, true >();
}

TEST_CASE( "event_pump - stop completes and leaves queued events alone" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;
        rec_handler                h{ &log };

        pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 8 );

        std::vector< std::string > done;
        auto                       stop_op = p.stop().connect( sig_recv{ &done, "stop" } );
        stop_op.start();
        ctx.core.run_n( 16 );
        CHECK( done == std::vector< std::string >{ "stop:value" } );

        // Events pushed after the pump stopped stay in the queue.
        CHECK( q.try_push( 7 ) );
        ctx.core.run_n( 16 );
        CHECK( log.empty() );
        CHECK( q.size() == 1 );
}


TEST_CASE( "event_pump - a stop() sender started after the pump stopped completes" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log, done;
        rec_handler                h{ &log };

        pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 4 );

        auto late  = p.stop().connect( sig_recv{ &done, "late" } );
        auto first = p.stop().connect( sig_recv{ &done, "first" } );
        first.start();
        ctx.core.run_n( 4 );
        CHECK( done == std::vector< std::string >{ "first:value" } );

        late.start();
        ctx.core.run_n( 4 );
        CHECK( done == std::vector< std::string >{ "first:value", "late:value" } );

        auto again = p.stop().connect( sig_recv{ &done, "again" } );
        again.start();
        ctx.core.run_n( 4 );
        CHECK( done.size() == 3 );
        CHECK( !ctx.core.run_once() );
}

namespace
{
        /// Calls `stop` before it makes the task, which waits for `gate`.
        struct stopping_handler
        {
                std::function< void() >*          stop;
                ll_source< unit, set_value_t() >* gate;
                std::vector< std::string >*       log;
        };

        task< void > wait_at_gate( task_ctx& ctx, stopping_handler& h )
        {
                std::ignore = ctx;
                co_await h.gate->schedule();
                h.log->push_back( "handled" );
        }

        task< void > handle( task_ctx& ctx, stopping_handler& h, int& )
        {
                ( *h.stop )();
                return wait_at_gate( ctx, h );
        }
}  // namespace

TEST_CASE( "event_pump - stop() stops a parked pump also when its sender is never started" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;
        rec_handler                h{ &log };

        pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 4 );

        std::ignore = p.stop();
        CHECK( q.try_push( 7 ) );
        ctx.core.run_n( 8 );
        CHECK( log.empty() );
        CHECK( q.size() == 1 );
}

TEST_CASE( "event_pump - stop() from inside handle() waits for the handler it makes" )
{
        using queue = async_queue< minimal_cfg, int >;

        nd_mem                           mem;
        task_ctx                         ctx{ mem };
        queue                            q{ mem };
        std::vector< std::string >       log;
        ll_source< unit, set_value_t() > gate;
        std::function< void() >          stop;
        op_slot                          slot;

        event_pump< pump_cfg, queue, stopping_handler > p{
            ctx, q, stopping_handler{ &stop, &gate, &log } };
        stop = [&] {
                slot.emplace_from( [&] {
                            return p.stop().connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
        };
        p.start();
        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 8 );
        CHECK( log.empty() );
        CHECK( !gate.empty() );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "handled", "value" } );
        CHECK( slot.untouched() );
}

TEST_CASE( "async_queue - pop() lends a reference into the node, copying nothing" )
{
        nd_mem                               mem;
        async_queue< pop_only_cfg, counted > q{ mem };

        CHECK( q.try_push( counted{ 7 } ) );

        // Delivery itself must not move the payload: the receiver is handed a reference to it
        // where it already sits in the node.
        counted::moves = 0;
        int  seen      = -1;
        auto op        = q.pop().connect( borrow_recv{ &seen } );
        op.start();
        CHECK( seen == 7 );
        CHECK( counted::moves == 0 );
}

TEST_CASE( "async_queue - a receiver may take the event during the call" )
{
        nd_mem                               mem;
        async_queue< pop_only_cfg, counted > q{ mem };

        // Moving out of the borrowed reference is the supported way to keep the event; the
        // node is destroyed immediately afterwards, so the moved-from payload is what dies.
        struct taking_recv
        {
                using receiver_concept = receiver_t;

                std::optional< counted >* out;

                void set_value( counted& ev )
                {
                        out->emplace( std::move( ev ) );
                }

                void set_stopped()
                {
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        CHECK( q.try_push( counted{ 3 } ) );

        counted::moves = 0;
        std::optional< counted > kept;
        auto                     op = q.pop().connect( taking_recv{ &kept } );
        op.start();

        REQUIRE( kept.has_value() );
        CHECK( kept->id == 3 );
        CHECK( counted::moves == 1 );  // exactly the one the receiver asked for
        CHECK( q.empty() );
}


TEST_CASE( "event_pump - stop() while a handler is mid-flight" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;
        rec_handler                h{ &log };

        pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 8 );

        // Get a handler genuinely in flight: the int handler suspends once.
        CHECK( q.try_push( 5 ) );
        ctx.core.run_n( 2 );
        REQUIRE( log == std::vector< std::string >{ "int:5" } );  // started, not finished

        // Stopping now must not destroy the operation state the suspended handler is still
        // using; the handler has to be allowed to finish.
        std::vector< std::string > done;
        auto                       stop_op = p.stop().connect( sig_recv{ &done, "stop" } );
        stop_op.start();
        ctx.core.run_n( 16 );

        CHECK( log == std::vector< std::string >{ "int:5", "int-done:5" } );
        CHECK( done == std::vector< std::string >{ "stop:value" } );
        CHECK( mem.live == 0 );
}


namespace
{
        /// Handler whose work blocks on a source that the test controls, so the handler is
        /// genuinely in flight — not merely queued behind a `suspend`.
        struct blocking_handler
        {
                ll_source< unit, set_value_t(), set_stopped_t() >* gate;
                int*                                               finished;
        };

        task< void > handle( task_ctx& ctx, blocking_handler& h, int& )
        {
                co_await h.gate->schedule();
                ++*h.finished;
                std::ignore = ctx;
        }

        task< void > handle( task_ctx& ctx, blocking_handler& h, std::string& )
        {
                co_await h.gate->schedule();
                ++*h.finished;
                std::ignore = ctx;
        }

        using blocking_pump_t = event_pump< pump_cfg, q_t, blocking_handler& >;
}  // namespace

TEST_CASE( "event_pump - stop() must not destroy a handler that is still blocked" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };
        q_t      q{ mem };

        ll_source< unit, set_value_t(), set_stopped_t() > gate;
        int                                               finished = 0;
        blocking_handler                                  h{ &gate, &finished };

        blocking_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 8 );

        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 8 );
        REQUIRE( !gate.empty() );  // the handler is parked on the gate, mid-flight

        std::vector< std::string > done;
        auto                       stop_op = p.stop().connect( sig_recv{ &done, "stop" } );
        stop_op.start();
        ctx.core.run_n( 8 );

        // The handler is still out there holding the gate. Releasing it must reach live
        // storage, and the pump must not have reported itself idle before that happened.
        REQUIRE( !gate.empty() );
        if ( auto* e = gate.query_next() )
                e->set_value();
        ctx.core.run_n( 8 );
        CHECK( finished == 1 );
        CHECK( done == std::vector< std::string >{ "stop:value" } );
}

TEST_CASE( "event_pump - an item taken before stop() is handled under the stop request" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log, slog;
        rec_handler                h{ &log };

        pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        CHECK( q.try_push( 7 ) );  // taken by the pump; the handler has not started
        CHECK( q.empty() );

        auto st = p.stop().connect( sig_recv{ &slog, "stop" } );
        st.start();
        ctx.core.run_n( 8 );

        // A taken event is never dropped: its handler runs and sees the stop at its first
        // suspension.
        CHECK( log == std::vector< std::string >{ "int:7" } );
        CHECK( h.stopped == 1 );
        CHECK( slog == std::vector< std::string >{ "stop:value" } );
        CHECK( mem.live == 0 );
}

namespace
{
        /// Handler whose coroutine fails, counted by its `on_error()` hook.
        struct error_hook_handler
        {
                std::vector< std::string >* log;
                int                         errors = 0;

                void on_error( task_error )
                {
                        ++errors;
                }
        };

        task< void > handle( task_ctx& ctx, error_hook_handler& h, int& ev )
        {
                h.log->push_back( "fail:" + std::to_string( ev ) );
                std::ignore = ctx;
                co_yield with_error( task_error::task_unfinished );
        }

        /// Handler without hooks, whose sender type is the one `error_hook_handler` returns.
        struct hookless_handler
        {
                std::vector< std::string >* log;
        };

        task< void > handle( task_ctx& ctx, hookless_handler& h, int& ev )
        {
                h.log->push_back( "plain:" + std::to_string( ev ) );
                std::ignore = ctx;
                co_return;
        }

        using hook_q = async_queue< minimal_cfg, int >;
        using error_hook_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, hook_q, error_hook_handler& >;
        using hookless_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, hook_q, hookless_handler >;

        struct counting_handler
        {
                int seen = 0;
        };

        task< void > handle( task_ctx& ctx, counting_handler& h, int& ev )
        {
                h.seen += ev;
                std::ignore = ctx;
                co_return;
        }

        struct empty_handler
        {
        };

        template < typename Handler >
        using hook_q_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, hook_q, Handler >;
}  // namespace

namespace
{
        using finish_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, q_t, rec_handler& >;

        /// Handler that calls `finish` before it suspends.
        struct finishing_handler
        {
                std::function< void() > finish;
                int                     handled = 0;
        };

        task< void > handle( task_ctx& ctx, finishing_handler& h, int& )
        {
                h.finish();
                co_await ecor::suspend;
                ++h.handled;
                std::ignore = ctx;
        }

        using self_finishing_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, hook_q, finishing_handler& >;
}  // namespace

TEST_CASE( "event_pump - finish() of a waiting pump leaves later events in the queue" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;
        rec_handler                h{ &log };

        finish_pump_t p{ ctx, q, h };
        CHECK( p.idle() );
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks
        CHECK( p.idle() );

        p.finish();
        CHECK( p.idle() );
        CHECK( q.try_push( 1 ) );
        CHECK( p.idle() );
        CHECK( !ctx.core.run_once() );
        CHECK( q.size() == 1 );
        CHECK( log.empty() );
}

TEST_CASE( "event_pump - finish() lets the running handler end and takes no further event" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;
        rec_handler                h{ &log };

        finish_pump_t p{ ctx, q, h };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks
        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( 2 ) );
        CHECK( ctx.core.run_once() );  // pump: starts the handler of 1
        CHECK( ctx.core.run_once() );  // handler: suspends
        CHECK( log == std::vector< std::string >{ "int:1" } );

        p.finish();
        CHECK( !p.idle() );
        CHECK( ctx.core.run_once() );  // handler: ends
        CHECK( log == std::vector< std::string >{ "int:1", "int-done:1" } );
        CHECK( !p.idle() );
        CHECK( ctx.core.run_once() );  // pump: releases the event
        CHECK( p.idle() );
        CHECK( !ctx.core.run_once() );
        CHECK( log == std::vector< std::string >{ "int:1", "int-done:1" } );
        CHECK( q.size() == 1 );
        CHECK( mem.live == 1 );
}

TEST_CASE( "event_pump - an event taken before finish() is still handled" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;
        rec_handler                h{ &log };

        // Stoppable, so that the handler would see a stop request.
        pump_t p{ ctx, q, h };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks
        CHECK( q.try_push( 7 ) );
        CHECK( q.empty() );
        CHECK( q.try_push( 8 ) );

        p.finish();
        CHECK( !p.idle() );
        CHECK( ctx.core.run_once() );  // pump: starts the handler
        CHECK( ctx.core.run_once() );  // handler: suspends
        CHECK( ctx.core.run_once() );  // handler: ends
        CHECK( ctx.core.run_once() );  // pump: releases the event
        CHECK( p.idle() );
        CHECK( log == std::vector< std::string >{ "int:7", "int-done:7" } );
        CHECK( !ctx.core.run_once() );
        CHECK( h.stopped == 0 );
        CHECK( q.size() == 1 );
}

TEST_CASE( "event_pump - a handler may call finish() on its own pump" )
{
        nd_mem            mem;
        task_ctx          ctx{ mem };
        hook_q            q{ mem };
        finishing_handler h;

        self_finishing_pump_t p{ ctx, q, h };
        h.finish = [&] {
                p.finish();
        };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks
        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( 2 ) );
        CHECK( ctx.core.run_once() );  // pump: starts the handler of 1
        CHECK( ctx.core.run_once() );  // handler: finishes the pump, suspends
        CHECK( ctx.core.run_once() );  // handler: ends
        CHECK( h.handled == 1 );
        CHECK( ctx.core.run_once() );  // pump: releases the event
        CHECK( p.idle() );
        CHECK( !ctx.core.run_once() );
        CHECK( h.handled == 1 );
        CHECK( q.size() == 1 );
}

TEST_CASE( "event_pump - finish() before the first tick takes nothing" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;
        rec_handler                h{ &log };

        CHECK( q.try_push( 1 ) );
        finish_pump_t p{ ctx, q, h };
        p.start();
        p.finish();
        CHECK( ctx.core.run_once() );  // pump
        CHECK( !ctx.core.run_once() );
        CHECK( p.idle() );
        CHECK( q.size() == 1 );
        CHECK( log.empty() );
}

TEST_CASE( "event_pump - after finish() the other pump of a queue takes every event" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log1, log2;
        rec_handler                h1{ &log1 }, h2{ &log2 };

        finish_pump_t p1{ ctx, q, h1 };
        finish_pump_t p2{ ctx, q, h2 };
        p1.start();
        p2.start();
        CHECK( ctx.core.run_once() );  // p1: parks
        CHECK( ctx.core.run_once() );  // p2: parks

        p1.finish();
        CHECK( q.try_push( std::string{ "a" } ) );
        CHECK( q.try_push( std::string{ "b" } ) );
        CHECK( ctx.core.run_once() );  // p2: starts the handler of a
        CHECK( ctx.core.run_once() );  // handler
        CHECK( ctx.core.run_once() );  // p2: releases a, takes b
        CHECK( ctx.core.run_once() );  // p2: starts the handler of b
        CHECK( ctx.core.run_once() );  // handler
        CHECK( ctx.core.run_once() );  // p2: releases b, parks
        CHECK( !ctx.core.run_once() );
        CHECK( log1.empty() );
        CHECK( log2 == std::vector< std::string >{ "str:a", "str:b" } );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - finish() after stop() keeps the stop() sender completing" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log, slog;
        rec_handler                h{ &log };

        pump_t p{ ctx, q, h };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks
        auto st = p.stop().connect( sig_recv{ &slog, "stop" } );
        st.start();
        p.finish();
        CHECK( slog.empty() );
        CHECK( ctx.core.run_once() );  // pump
        CHECK( !ctx.core.run_once() );
        CHECK( p.idle() );
        CHECK( slog == std::vector< std::string >{ "stop:value" } );
        CHECK( log.empty() );
}

TEST_CASE( "event_pump - stop() after finish() reaches the handler of an event already taken" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log, slog;
        rec_handler                h{ &log };

        pump_t p{ ctx, q, h };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks
        CHECK( q.try_push( 7 ) );

        p.finish();
        auto st = p.stop().connect( sig_recv{ &slog, "stop" } );
        st.start();
        CHECK( ctx.core.run_once() );  // pump: starts the handler
        CHECK( ctx.core.run_once() );  // handler: sees the stop
        CHECK( slog.empty() );
        CHECK( ctx.core.run_once() );  // pump: releases the event
        CHECK( log == std::vector< std::string >{ "int:7" } );
        CHECK( h.stopped == 1 );
        CHECK( slog == std::vector< std::string >{ "stop:value" } );
        CHECK( p.idle() );
        CHECK( !ctx.core.run_once() );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - close() does not wait for a finished pump" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log, close_log;
        rec_handler                h{ &log };

        finish_pump_t p{ ctx, q, h };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks
        p.finish();
        CHECK( q.try_push( 1 ) );

        auto close_op = q.close().connect( sig_recv{ &close_log, "c" } );
        close_op.start();
        CHECK( close_log.empty() );
        CHECK( q.try_pop() );
        CHECK( close_log == std::vector< std::string >{ "c:value" } );
        CHECK( !ctx.core.run_once() );
        CHECK( p.idle() );
        CHECK( log.empty() );
}

TEST_CASE( "event_pump - keeps its own handler, or refers to one given as a reference type" )
{
        static_assert(
            sizeof( hook_q_pump_t< empty_handler > ) < sizeof( hook_q_pump_t< empty_handler& > ) );

        nd_mem           mem;
        task_ctx         ctx{ mem };
        hook_q           q{ mem };
        counting_handler h;

        SUBCASE( "by value" )
        {
                hook_q_pump_t< counting_handler > p{ ctx, q, h };
                p.start();
                CHECK( q.try_push( 3 ) );
                ctx.core.run_n( 16 );
                CHECK( q.empty() );
                CHECK( h.seen == 0 );
        }
        SUBCASE( "by reference" )
        {
                hook_q_pump_t< counting_handler& > p{ ctx, q, h };
                p.start();
                CHECK( q.try_push( 3 ) );
                ctx.core.run_n( 16 );
                CHECK( q.empty() );
                CHECK( h.seen == 3 );
        }
}

namespace
{
        /// Has both forms of `handle()`, with a sender type each.
        struct both_forms_handler
        {
                decltype( just() ) handle( task_ctx&, int& )
                {
                        return just();
                }
        };

        [[maybe_unused]] decltype( just_stopped() ) handle( task_ctx&, both_forms_handler&, int& )
        {
                return just_stopped();
        }
}  // namespace

TEST_CASE( "handle - prefers the member" )
{
        static_assert( std::same_as<
                       decltype( ecor::handle(
                           std::declval< task_ctx& >(),
                           std::declval< both_forms_handler& >(),
                           std::declval< int& >() ) ),
                       decltype( just() ) > );
}

TEST_CASE( "event_pump - an on_error() hook runs next to a hook-less pump with the same sender" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        hook_q                     qa{ mem }, qb{ mem };
        std::vector< std::string > log;
        error_hook_handler         ha{ &log };
        hookless_handler           hb{ &log };

        error_hook_pump_t pa{ ctx, qa, ha };
        hookless_pump_t   pb{ ctx, qb, hb };
        pa.start();
        pb.start();
        ctx.core.run_n( 4 );

        CHECK( qa.try_push( 1 ) );
        CHECK( qb.try_push( 2 ) );
        CHECK( qa.try_push( 3 ) );
        ctx.core.run_n( 32 );

        CHECK( log == std::vector< std::string >{ "fail:1", "plain:2", "fail:3" } );
        CHECK( ha.errors == 2 );
        CHECK( mem.live == 0 );
}

// ---------------------------------------------------------------------------------------------
// push_and_wait()

namespace
{
        /// A call's element. A handler fills `reply` in place.
        struct req
        {
                int id    = 0;
                int reply = 0;
        };

        /// Calls complete with "done", can be cancelled, and the queue can be closed; `pop()`
        /// exists so that release-based consumers can be exercised.
        struct call_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr async_queue_api pop_api      = async_queue_api::parking;
                static constexpr bool            is_closeable = true;
                using push_and_wait_signatures                = completion_signatures<
                    set_value_t(),
                    set_error_t( task_error ),
                    set_stopped_t() >;
        };
        using call_q = async_queue< call_cfg, int, req >;

        /// Calls carry an `int` reply.
        struct reply_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr async_queue_api pop_api = async_queue_api::parking;
                using push_and_wait_signatures           = completion_signatures<
                    set_value_t( int ),
                    set_error_t( task_error ),
                    set_stopped_t() >;
        };
        using reply_q = async_queue< reply_cfg, req >;

        /// The smallest set: calls can only complete done.
        struct done_cfg : queue_default_cfg< nd_mem >
        {
                using push_and_wait_signatures = completion_signatures< set_value_t() >;
        };
        using done_q = async_queue< done_cfg, int >;

        /// Calls on an element type that is not trivially copyable.
        struct typed_call_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr bool trivially_copyable_only = false;
                using push_and_wait_signatures                = completion_signatures<
                    set_value_t(),
                    set_error_t( task_error ),
                    set_stopped_t() >;
        };
        using typed_call_q = async_queue< typed_call_cfg, counted >;

        /// Receiver for a call on `call_q` or `typed_call_q`.
        struct call_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;
                std::string                 name;
                inplace_stop_token          token{};

                void set_value()
                {
                        log->push_back( name + ":value" );
                }

                void set_error( task_error )
                {
                        log->push_back( name + ":error" );
                }

                void set_stopped()
                {
                        log->push_back( name + ":stopped" );
                }

                [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
                {
                        return { token };
                }
        };

        /// Receiver for a call on `reply_q`.
        struct reply_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;
                inplace_stop_token          token{};

                void set_value( int v )
                {
                        log->push_back( "value:" + std::to_string( v ) );
                }

                void set_error( task_error )
                {
                        log->push_back( "error" );
                }

                void set_stopped()
                {
                        log->push_back( "stopped" );
                }

                [[nodiscard]] stop_token_env< inplace_stop_token > get_env() const noexcept
                {
                        return { token };
                }
        };

        /// Receiver for a call on `done_q`: the set has no other row.
        struct done_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;

                void set_value()
                {
                        log->push_back( "done" );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// `pop()` receiver for `call_q`, recording the delivered value and where it lives.
        struct call_pop_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;
                void const**                seen_at = nullptr;

                void set_value( int& v )
                {
                        log->push_back( "int:" + std::to_string( v ) );
                        if ( seen_at )
                                *seen_at = &v;
                }

                void set_value( req& r )
                {
                        log->push_back( "req:" + std::to_string( r.id ) );
                        if ( seen_at )
                                *seen_at = &r;
                }

                void set_stopped()
                {
                        log->push_back( "stopped" );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// Pump handler over `call_q`: each handler suspends once, so a call is genuinely in
        /// flight across a tick, and the `req` handler answers in place.
        struct call_handler
        {
                std::vector< std::string >* log;
        };

        task< void > handle( task_ctx& ctx, call_handler& h, int& ev )
        {
                h.log->push_back( "int:" + std::to_string( ev ) + " start" );
                co_await ecor::suspend;
                h.log->push_back( "int:" + std::to_string( ev ) + " done" );
                std::ignore = ctx;
        }

        task< void > handle( task_ctx& ctx, call_handler& h, req& ev )
        {
                h.log->push_back( "req:" + std::to_string( ev.id ) + " start" );
                co_await ecor::suspend;
                ev.reply = ev.id * 2;
                h.log->push_back( "req:" + std::to_string( ev.id ) + " done" );
                std::ignore = ctx;
        }

        using call_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, call_q, call_handler >;
        using stoppable_call_pump_t = event_pump< pump_cfg, call_q, call_handler >;

        /// Pump handler over `typed_call_q`.
        struct typed_call_handler
        {
                int seen = 0;
        };

        task< void > handle( task_ctx& ctx, typed_call_handler& h, counted& ev )
        {
                h.seen = ev.id;
                co_await ecor::suspend;
                std::ignore = ctx;
        }

        using typed_call_pump_t = event_pump<
            pump_default_cfg< task_ctx, task< void > >,
            typed_call_q,
            typed_call_handler& >;

        /// Pump handler over `reply_q` returning the reply through its task.
        struct reply_handler
        {
        };

        task< int > handle( task_ctx& ctx, reply_handler&, req& ev )
        {
                ev.reply    = ev.id + 1;
                std::ignore = ctx;
                co_return ev.id + 1;
        }

        using reply_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< int > >, reply_q, reply_handler >;

        /// Handler sender completing at once with the outcome its handler chose.
        struct outcome_sender
        {
                using sender_concept        = sender_t;
                using completion_signatures = ecor::completion_signatures<
                    set_value_t( int ),
                    set_error_t( task_error ),
                    set_stopped_t() >;

                enum class kind : uint8_t
                {
                        value,
                        error,
                        stopped
                };

                kind k;
                int  v;

                template < receiver R >
                struct op
                {
                        using operation_state_concept = operation_state_t;

                        R    r;
                        kind k;
                        int  v;

                        void start()
                        {
                                if ( k == kind::value )
                                        r.set_value( v );
                                else if ( k == kind::error )
                                        r.set_error( task_error::task_unfinished );
                                else
                                        r.set_stopped();
                        }
                };

                template < receiver R >
                op< R > connect( R r )
                {
                        return { std::move( r ), k, v };
                }
        };

        struct outcome_handler
        {
                outcome_sender::kind k;

                outcome_sender handle( task_ctx&, req& ev )
                {
                        return { k, ev.id + 1 };
                }
        };

        using outcome_pump_t =
            event_pump< pump_default_cfg< task_ctx, outcome_sender >, reply_q, outcome_handler >;

        template < typename Q >
        concept _has_push_and_wait = requires( Q& q, int& v ) { q.push_and_wait( v ); };

        template < typename Q >
        concept _accepts_const_call = requires( Q& q, int const& v ) { q.push_and_wait( v ); };

        template < typename Q >
        concept _accepts_rvalue_call = requires( Q& q ) { q.push_and_wait( int{ 1 } ); };

}  // namespace

static task< void > pw_reply_task( task_ctx&, reply_q& q, req& r, int& out )
{
        out = co_await q.push_and_wait( r );
}

static task< void > pw_done_task( task_ctx&, call_q& q, req& r, int& done )
{
        co_await q.push_and_wait( r );
        ++done;
}

struct _call_queue_watcher
{
        call_q q;
        bool*  queued_at_destruction;

        ~_call_queue_watcher()
        {
                *queued_at_destruction = !q.empty();
        }
};

template < typename CFG >
static task< void, CFG > push_into_own_queue( task_ctx&, nd_mem& mem, bool& queued_at_destruction )
{
        _call_queue_watcher watcher{ call_q{ mem }, &queued_at_destruction };
        req                 r{ .id = 1 };
        co_await watcher.q.push_and_wait( r );
}

TEST_CASE_TEMPLATE(
    "push_and_wait - a destroyed task withdraws its call before destroying its locals",
    CFG,
    task_default_cfg,
    _owning_cfg,
    _debug_parent_cfg,
    _owning_debug_parent_cfg )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        bool                       queued_at_destruction = true;
        std::vector< std::string > log;
        {
                auto t = push_into_own_queue< CFG >( ctx, mem, queued_at_destruction )
                             .connect( call_recv{ &log, "t" } );
                t.start();
                ctx.core.run_once();
        }
        CHECK( !queued_at_destruction );
        CHECK( log.empty() );
}

TEST_CASE( "_sigs_front - moves a signature to the front and keeps the others in order" )
{
        using stop = set_stopped_t();
        using err  = set_error_t( task_error );
        using val  = set_value_t( int );

        static_assert( std::same_as<
                       _sigs_front_t< stop, completion_signatures<> >,
                       completion_signatures<> > );
        // Without the signature, and with it already in front, the set is unchanged.
        static_assert( std::same_as<
                       _sigs_front_t< stop, completion_signatures< val, err > >,
                       completion_signatures< val, err > > );
        static_assert( std::same_as<
                       _sigs_front_t< stop, completion_signatures< stop, val, err > >,
                       completion_signatures< stop, val, err > > );
        static_assert( std::same_as<
                       _sigs_front_t< stop, completion_signatures< stop > >,
                       completion_signatures< stop > > );
        // From the back and from the middle, the others keep their order.
        static_assert( std::same_as<
                       _sigs_front_t< stop, completion_signatures< val, err, stop > >,
                       completion_signatures< stop, val, err > > );
        static_assert(
            std::same_as<
                _sigs_front_t< stop, completion_signatures< val, stop, err, set_value_t() > >,
                completion_signatures< stop, val, err, set_value_t() > > );
        // Every occurrence moves, and any signature can be the key.
        static_assert( std::same_as<
                       _sigs_front_t< stop, completion_signatures< val, stop, err, stop > >,
                       completion_signatures< stop, stop, val, err > > );
        static_assert( std::same_as<
                       _sigs_front_t< err, completion_signatures< val, stop, err > >,
                       completion_signatures< err, val, stop > > );
}

TEST_CASE( "_queue_call_vtable_t - sorts set_stopped_t() first and answers every row" )
{
        using mid_sigs =
            completion_signatures< set_value_t(), set_stopped_t(), set_error_t( task_error ) >;
        using mid_vt = _queue_call_vtable_t< mid_sigs >;
        static_assert( std::derived_from< mid_vt, _queue_call_vtable< set_stopped_t() > > );
        static_assert( _vtable_can_call_value< mid_vt > );
        static_assert( _vtable_can_call_error< mid_vt, task_error > );
        static_assert( _vtable_can_call_stopped< mid_vt > );

        using reply_vt = _queue_call_vtable_t< reply_cfg::push_and_wait_signatures >;
        static_assert( std::derived_from< reply_vt, _queue_call_vtable< set_stopped_t() > > );
        static_assert( _vtable_can_call_value< reply_vt, int > );
        static_assert( !_vtable_can_call_value< reply_vt > );

        using done_vt = _queue_call_vtable_t< done_cfg::push_and_wait_signatures >;
        static_assert( !std::derived_from< done_vt, _queue_call_vtable< set_stopped_t() > > );
        static_assert( _vtable_can_call_value< done_vt > );
        static_assert( !_vtable_can_call_stopped< done_vt > );

        // The operation state reaches the stopped row through the single-signature base, from
        // the node's base pointer; a consumer reaches every row through the full type.
        std::vector< std::string >     log;
        call_recv                      r{ &log, "c" };
        _queue_call_vtable_base const* vt = &_queue_call_vtable_of< call_recv, mid_sigs >;
        static_cast< _queue_call_vtable< set_stopped_t() > const* >( vt )->invoke(
            set_stopped_t{}, &r );
        static_cast< mid_vt const* >( vt )->invoke(
            set_error_t{}, &r, task_error::task_unfinished );
        static_cast< mid_vt const* >( vt )->invoke( set_value_t{}, &r );
        CHECK( log == std::vector< std::string >{ "c:stopped", "c:error", "c:value" } );
}

TEST_CASE( "push_and_wait - exists exactly when the signature set is not empty" )
{
        static_assert( !_has_push_and_wait< async_queue< minimal_cfg, int > > );
        static_assert( !_has_push_and_wait< q_t > );
        static_assert( _has_push_and_wait< done_q > );
        static_assert( _has_push_and_wait< call_q > );

        // The element is an lvalue of an element type: neither a temporary nor an `int const`,
        // which is not one.
        static_assert( !_accepts_rvalue_call< done_q > );
        static_assert( !_accepts_const_call< done_q > );

        // The sender completes with exactly the configured set.
        using call_sender_t =
            decltype( std::declval< reply_q& >().push_and_wait( std::declval< req& >() ) );
        static_assert( std::same_as<
                       call_sender_t::completion_signatures,
                       reply_cfg::push_and_wait_signatures > );

        // What the queue checks the set for.
        static_assert( _queue_call_sigs< done_cfg::push_and_wait_signatures >::values == 1 );
        static_assert( _queue_call_sigs< done_cfg::push_and_wait_signatures >::nullary );
        static_assert( !_queue_call_sigs< reply_cfg::push_and_wait_signatures >::nullary );
        static_assert(
            _queue_call_sigs<
                completion_signatures< set_value_t(), set_value_t( int ) > >::values == 2 );
        static_assert( !_queue_call_sigs<
                       completion_signatures< set_value_t( int, int ) > >::at_most_one_argument );
        static_assert(
            _queue_call_sigs<
                completion_signatures< set_value_t(), set_error_t( int ) > >::stopped == 0 );
        static_assert(
            _queue_call_sigs< completion_signatures< set_value_t(), set_stopped_t() > >::stopped ==
            1 );
        static_assert(
            _queue_call_sigs<
                completion_signatures< set_stopped_t(), set_stopped_t() > >::stopped == 2 );
        static_assert( !_queue_call_sigs< completion_signatures< get_stopped_t() > >::basic );
}

TEST_CASE( "push_and_wait - layout is pinned alongside the rest of the queue" )
{
        constexpr std::size_t ptr = sizeof( void* );

        // The call node is the item node plus the element's address, the receiver's address and
        // the vtable pointer; its descriptor is the head alone.
        static_assert( sizeof( _queue_call_node ) == 6 * ptr );
        static_assert( sizeof( _queue_call_desc_of< int, 0 > ) == sizeof( _queue_desc_head ) );

        // The operation state adds the core reference and the receiver, nothing else, when the
        // set has no stopped row.
        static_assert( sizeof( _queue_call_op_of< done_q, done_recv > ) == 8 * ptr );

        // A call descriptor shares its index with the item descriptor of the same type.
        static_assert( call_q::_traits::call_desc_of< req >.kind == _queue_node_kind::call );
        static_assert( call_q::_traits::desc_of< req >.kind == _queue_node_kind::item );
        static_assert(
            call_q::_traits::call_desc_of< req >.index == call_q::_traits::desc_of< req >.index );
        static_assert(
            typed_call_q::_traits::call_desc_of< counted >.index ==
            typed_call_q::_traits::desc_of< counted >.index );

        // A set with a stopped signature has it sorted to the front of its vtable, whose
        // single-signature instantiation is then a base of the vtable: the call's operation
        // state completes a call stopped through that base, without the set.
        static_assert( std::same_as<
                       _sigs_front_t< set_stopped_t(), call_cfg::push_and_wait_signatures >,
                       completion_signatures<
                           set_stopped_t(),
                           set_value_t(),
                           set_error_t( task_error ) > > );
        static_assert( std::derived_from<
                       _queue_call_vtable_t< call_cfg::push_and_wait_signatures >,
                       _queue_call_vtable< set_stopped_t() > > );
        static_assert( !std::derived_from<
                       _queue_call_vtable_t< done_cfg::push_and_wait_signatures >,
                       _queue_call_vtable< set_stopped_t() > > );

        // Queues with and without calls share one core: the code that tells a call from an
        // allocated node lives in the queue, which knows the call's signatures.
        static_assert( std::same_as< call_q::_traits::core_t, q_t::_traits::core_t > );
}

TEST_CASE( "push_and_wait - a typed reply leaves the queue without pop() and try_pop()" )
{
        static_assert( _has_try_pop< call_q > );
        static_assert( !_has_try_pop< reply_q > );
        static_assert( !_has_pop< reply_q > );
}

TEST_CASE( "push_and_wait - one operation state per core, receiver and signature set" )
{
        using a_t = async_queue< call_cfg, int, req >;
        using b_t = async_queue< call_cfg, req >;
        static_assert( std::same_as<
                       _queue_call_op_of< a_t, call_recv >,
                       _queue_call_op_of< b_t, call_recv > > );
}

TEST_CASE( "push_and_wait - a parked pop() consumer completes the call within start()" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > plog, clog;

        auto pop = q.pop().connect( call_pop_recv{ &plog } );
        pop.start();

        int  seven = 7;
        auto op    = q.push_and_wait( seven ).connect( call_recv{ &clog, "c" } );
        op.start();

        CHECK( plog == std::vector< std::string >{ "int:7" } );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
        CHECK( q.empty() );
        CHECK( q.size() == 0 );
}

TEST_CASE( "push_and_wait - pop() borrows the caller's object" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > plog, clog;

        void const* seen = nullptr;
        auto        pop  = q.pop().connect( call_pop_recv{ &plog, &seen } );
        pop.start();

        req  r{ .id = 4 };
        auto op = q.push_and_wait( r ).connect( call_recv{ &clog, "c" } );
        op.start();

        CHECK( plog == std::vector< std::string >{ "req:4" } );
        CHECK( seen == &r );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "push_and_wait - try_pop() completes a queued call" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > clog;

        int  seven = 7;
        auto op    = q.push_and_wait( seven ).connect( call_recv{ &clog, "c" } );
        op.start();
        CHECK( q.size() == 1 );
        CHECK( clog.empty() );

        auto v = q.try_pop();
        REQUIRE( v );
        CHECK( v.get< int >() == 7 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
        CHECK( q.size() == 0 );
}

TEST_CASE( "push_and_wait - a call keeps its place in the FIFO among pushed items" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > clog;

        CHECK( q.try_push( 1 ) );
        int  two = 2;
        auto op  = q.push_and_wait( two ).connect( call_recv{ &clog, "c" } );
        op.start();
        CHECK( q.try_push( 3 ) );
        CHECK( q.size() == 3 );

        auto a = q.try_pop();
        REQUIRE( a );
        CHECK( a.get< int >() == 1 );
        CHECK( clog.empty() );

        auto b = q.try_pop();
        REQUIRE( b );
        CHECK( b.get< int >() == 2 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );

        auto c = q.try_pop();
        REQUIRE( c );
        CHECK( c.get< int >() == 3 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
        CHECK( q.empty() );
}

TEST_CASE( "push_and_wait - try_pop() moves a typed element out of the caller's object" )
{
        nd_mem                     mem;
        typed_call_q               q{ mem };
        std::vector< std::string > clog;

        counted c{ 9 };
        counted::moves = 0;
        auto op        = q.push_and_wait( c ).connect( call_recv{ &clog, "c" } );
        op.start();
        CHECK( counted::moves == 0 );

        auto v = q.try_pop();
        REQUIRE( v );
        CHECK( v.get< counted >().id == 9 );
        CHECK( counted::moves == 1 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "event_pump - completes a call when its handler finishes, in place" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog, clog;
        call_handler               h{ &hlog };

        call_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();  // the pump parks on the queue

        req  r{ .id = 5 };
        auto op = q.push_and_wait( r ).connect( call_recv{ &clog, "c" } );
        op.start();  // delivered to the parked pump, which holds it and schedules itself
        CHECK( q.empty() );
        CHECK( clog.empty() );

        ctx.core.run_once();  // the pump starts the handler
        ctx.core.run_once();  // the handler runs to its suspension
        CHECK( hlog == std::vector< std::string >{ "req:5 start" } );
        CHECK( clog.empty() );
        CHECK( r.reply == 0 );

        ctx.core.run_once();  // the handler finishes: the reply is in the caller's object
        CHECK( r.reply == 10 );
        CHECK( hlog == std::vector< std::string >{ "req:5 start", "req:5 done" } );
        CHECK( clog == std::vector< std::string >{ "c:value" } );

        ctx.core.run_once();  // the pump parks again
        CHECK( !ctx.core.run_once() );
}

TEST_CASE( "event_pump - handles a call's typed element without moving it" )
{
        nd_mem             mem;
        task_ctx           ctx{ mem };
        typed_call_q       q{ mem };
        typed_call_handler h;

        typed_call_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        std::vector< std::string > clog;
        counted                    c{ 3 };
        counted::moves = 0;
        auto op        = q.push_and_wait( c ).connect( call_recv{ &clog, "c" } );
        op.start();
        ctx.core.run_n( 8 );

        CHECK( h.seen == 3 );
        CHECK( counted::moves == 0 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "push_and_wait - a task receives the typed reply" )
{
        nd_mem        mem;
        task_ctx      ctx{ mem };
        reply_q       q{ mem };
        reply_handler h;

        reply_pump_t p{ ctx, q, h };
        p.start();

        req  r{ .id = 41 };
        int  out = -1;
        auto t   = pw_reply_task( ctx, q, r, out ).connect( _dummy_receiver{} );
        t.start();
        ctx.core.run_n( 16 );

        CHECK( out == 42 );
        CHECK( r.reply == 42 );  // the handler wrote into the caller's object as well
        CHECK( q.empty() );
}

TEST_CASE( "push_and_wait - a task awaits a call that completes done" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog;
        call_handler               h{ &hlog };

        call_pump_t p{ ctx, q, h };
        p.start();

        req  r{ .id = 6 };
        int  done = 0;
        auto t    = pw_done_task( ctx, q, r, done ).connect( _dummy_receiver{} );
        t.start();
        ctx.core.run_n( 16 );

        CHECK( done == 1 );
        CHECK( r.reply == 12 );
        CHECK( hlog == std::vector< std::string >{ "req:6 start", "req:6 done" } );
}

TEST_CASE( "event_pump - forwards the handler's completion to the call row by row" )
{
        nd_mem   mem;
        task_ctx ctx{ mem };

        using kind = outcome_sender::kind;
        for ( auto k : { kind::value, kind::error, kind::stopped } ) {
                reply_q         q{ mem };
                outcome_handler h{ k };
                outcome_pump_t  p{ ctx, q, h };
                p.start();
                ctx.core.run_once();

                std::vector< std::string > rlog;
                req                        r{ .id = 10 };
                auto                       op = q.push_and_wait( r ).connect( reply_recv{ &rlog } );
                op.start();
                CHECK( rlog.empty() );

                ctx.core.run_once();  // the pump starts the handler, which completes at once
                std::string const expected = k == kind::value ? "value:11" :
                                             k == kind::error ? "error" :
                                                                "stopped";
                CHECK( rlog == std::vector< std::string >{ expected } );
                ctx.core.run_n( 4 );
        }
}

TEST_CASE(
    "event_pump - a handler whose completion has no call signature is rejected at compile time" )
{
        using vt_t         = _queue_call_vtable_t< reply_cfg::push_and_wait_signatures >;
        using nullary_vt_t = _queue_call_vtable_t< done_cfg::push_and_wait_signatures >;

        static_assert(
            _queue_call_accepts< vt_t, outcome_sender::completion_signatures, false >::value );
        // A value converts into the row.
        static_assert(
            _queue_call_accepts< vt_t, completion_signatures< set_value_t( long ) >, false >::
                value );
        // An error type without a row, a stop without the stopped row, and no value for a row
        // that carries one are all rejected.
        static_assert(
            !_queue_call_accepts< vt_t, completion_signatures< set_error_t( int ) >, false >::
                value );
        static_assert(
            !_queue_call_accepts< nullary_vt_t, completion_signatures< set_stopped_t() >, true >::
                value );
        static_assert(
            !_queue_call_accepts< vt_t, completion_signatures< set_value_t() >, false >::value );
        // A nullary row drops whatever value the handler produced.
        static_assert(
            _queue_call_accepts< nullary_vt_t, completion_signatures< set_value_t( int ) >, true >::
                value );

        // What the pump asserts for its queue, which also admits any handler on a queue without
        // calls.
        static_assert( !_pump_answers_calls< reply_q, completion_signatures< set_value_t() > > );
        static_assert( _pump_answers_calls< call_q, completion_signatures< set_value_t( int ) > > );
        static_assert( !_pump_answers_calls<
                       done_q,
                       completion_signatures< set_value_t(), set_stopped_t() > > );
        static_assert( _pump_answers_calls< q_t, completion_signatures< set_error_t( int ) > > );
}

TEST_CASE( "push_and_wait - cancelling a queued call removes it and completes it stopped" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > clog;
        inplace_stop_source        src;

        int  one = 1;
        auto op  = q.push_and_wait( one ).connect( call_recv{ &clog, "c", src.get_token() } );
        op.start();
        CHECK( q.size() == 1 );

        src.request_stop();
        CHECK( clog == std::vector< std::string >{ "c:stopped" } );
        CHECK( q.size() == 0 );
        CHECK( q.empty() );
        CHECK( !q.try_pop() );
}

TEST_CASE( "push_and_wait - a stop requested while in flight waits for the handler" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog, clog;
        call_handler               h{ &hlog };
        inplace_stop_source        src;

        call_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        int  two = 2;
        auto op  = q.push_and_wait( two ).connect( call_recv{ &clog, "c", src.get_token() } );
        op.start();
        ctx.core.run_once();  // handler started
        ctx.core.run_once();  // handler suspended mid-flight
        REQUIRE( hlog == std::vector< std::string >{ "int:2 start" } );

        src.request_stop();
        CHECK( clog.empty() );

        ctx.core.run_once();  // the handler finishes
        CHECK( clog == std::vector< std::string >{ "c:value" } );
        ctx.core.run_n( 4 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "push_and_wait - a call started under a requested stop completes stopped at once" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > clog;
        inplace_stop_source        src;
        src.request_stop();

        int  one = 1;
        auto op  = q.push_and_wait( one ).connect( call_recv{ &clog, "c", src.get_token() } );
        op.start();
        CHECK( clog == std::vector< std::string >{ "c:stopped" } );
        CHECK( q.size() == 0 );
}

TEST_CASE( "push_and_wait - a receiver stopped in start() may destroy the operation state" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > log;
        inplace_stop_source        src;
        op_slot                    slot;
        src.request_stop();

        int   one = 1;
        auto& op  = slot.emplace_from( [&] {
                return q.push_and_wait( one ).connect(
                    self_destroying_recv{ &log, &slot, src.get_token() } );
        } );
        op.start();

        CHECK( log == std::vector< std::string >{ "stopped" } );
        CHECK( slot.untouched() );
        CHECK( q.empty() );
}

TEST_CASE( "push_and_wait - close() delivers queued calls and rejects later ones" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > log;

        int  one = 1;
        auto op  = q.push_and_wait( one ).connect( call_recv{ &log, "c" } );
        op.start();

        auto cl = q.close().connect( sig_recv{ &log, "close" } );
        cl.start();
        CHECK( log.empty() );

        auto v = q.try_pop();
        REQUIRE( v );
        CHECK( log == std::vector< std::string >{ "c:value", "close:value" } );

        int  two = 2;
        auto op2 = q.push_and_wait( two ).connect( call_recv{ &log, "c2" } );
        op2.start();
        CHECK( log == std::vector< std::string >{ "c:value", "close:value", "c2:stopped" } );
        CHECK( q.size() == 0 );
}

TEST_CASE( "push_and_wait - cancelling the last queued call lets a pending close() complete" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > log;
        inplace_stop_source        src;

        int  one = 1;
        auto op  = q.push_and_wait( one ).connect( call_recv{ &log, "c", src.get_token() } );
        op.start();
        auto cl = q.close().connect( sig_recv{ &log, "close" } );
        cl.start();
        CHECK( log.empty() );

        src.request_stop();
        CHECK( log == std::vector< std::string >{ "c:stopped", "close:value" } );
}

TEST_CASE( "push_and_wait - destroying a queued call takes it out of the queue" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > clog;

        {
                int  one = 1;
                auto op  = q.push_and_wait( one ).connect( call_recv{ &clog, "c" } );
                op.start();
                CHECK( q.size() == 1 );
        }
        CHECK( q.size() == 0 );
        CHECK( q.empty() );
        CHECK( !q.try_pop() );
        CHECK( clog.empty() );
}

TEST_CASE( "push_and_wait - destroying the last queued call lets a pending close() complete" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > log;
        op_slot                    slot;

        int   one = 1;
        auto& op  = slot.emplace_from( [&] {
                return q.push_and_wait( one ).connect( call_recv{ &log, "c" } );
        } );
        op.start();
        auto cl = q.close().connect( sig_recv{ &log, "close" } );
        cl.start();
        CHECK( log.empty() );

        slot.destroy();
        CHECK( log == std::vector< std::string >{ "close:value" } );
}

TEST_CASE( "event_pump - interleaves calls and items in queue order" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > log;
        call_handler               h{ &log };

        call_pump_t p{ ctx, q, h };
        p.start();

        CHECK( q.try_push( 1 ) );
        int  two = 2;
        auto op  = q.push_and_wait( two ).connect( call_recv{ &log, "c" } );
        op.start();
        CHECK( q.try_push( 3 ) );
        CHECK( q.size() == 3 );

        ctx.core.run_n( 64 );
        CHECK(
            log == std::vector< std::string >{
                       "int:1 start",
                       "int:1 done",
                       "int:2 start",
                       "int:2 done",
                       "c:value",
                       "int:3 start",
                       "int:3 done" } );
        CHECK( q.empty() );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - a call taken before stop() is handled under the stop request" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog, clog, slog;
        call_handler               h{ &hlog };

        stoppable_call_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        int  two = 2;
        auto op  = q.push_and_wait( two ).connect( call_recv{ &clog, "c" } );
        op.start();  // held by the pump, whose handler has not started yet

        auto st = p.stop().connect( sig_recv{ &slog, "stop" } );
        st.start();
        ctx.core.run_once();  // the pump starts the handler regardless
        ctx.core.run_once();  // the handler sees the stop at its first suspension
        CHECK( hlog == std::vector< std::string >{ "int:2 start" } );
        CHECK( clog == std::vector< std::string >{ "c:stopped" } );

        ctx.core.run_n( 4 );
        CHECK( slog == std::vector< std::string >{ "stop:value" } );
        CHECK( q.empty() );
}

// ---------------------------------------------------------------------------------------------
// push_and_wait(): paths the cases above leave out

namespace
{
        /// Receiver for `call_q` with no stop token: the set has a stopped row, the receiver
        /// cannot be cancelled, so the operation state carries no stop callback.
        struct nostop_call_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;

                void set_value()
                {
                        log->push_back( "n:value" );
                }

                void set_error( task_error )
                {
                        log->push_back( "n:error" );
                }

                void set_stopped()
                {
                        log->push_back( "n:stopped" );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// A queue mixing a trivially copyable and a move-only element type, so the payload is
        /// found at run time.
        using mixed_call_q = async_queue< typed_call_cfg, int, counted >;

        /// An empty element type: a payload of zero bytes.
        struct ping
        {
        };
        using ping_call_q = async_queue< call_cfg, ping, int >;

        struct ping_pop_recv
        {
                using receiver_concept = receiver_t;

                void const** seen_at;

                void set_value( ping& p )
                {
                        *seen_at = &p;
                }

                void set_value( int& v )
                {
                        *seen_at = &v;
                }

                void set_stopped()
                {
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// `pop()` receiver for `reply_q`: it cannot answer a call.
        struct req_pop_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;

                void set_value( req& r )
                {
                        log->push_back( "req:" + std::to_string( r.id ) );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// Calls carry a `uint16_t` reply; the handler's `int` converts into it.
        struct reply16_cfg : queue_default_cfg< nd_mem >
        {
                using push_and_wait_signatures = completion_signatures<
                    set_value_t( uint16_t ),
                    set_error_t( task_error ),
                    set_stopped_t() >;
        };
        using reply16_q = async_queue< reply16_cfg, req >;
        using reply16_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< int > >, reply16_q, reply_handler >;

        struct reply16_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;

                void set_value( uint16_t v )
                {
                        log->push_back( "value:" + std::to_string( v ) );
                }

                void set_error( task_error )
                {
                        log->push_back( "error" );
                }

                void set_stopped()
                {
                        log->push_back( "stopped" );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// Handler over `call_q` whose tasks return a value the nullary row drops.
        struct drop_handler
        {
        };

        task< int > handle( task_ctx& ctx, drop_handler&, int& ev )
        {
                std::ignore = ctx;
                co_return ev + 1;
        }

        task< int > handle( task_ctx& ctx, drop_handler&, req& ev )
        {
                std::ignore = ctx;
                co_return ev.id + 1;
        }

        using drop_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< int > >, call_q, drop_handler >;

        /// Handler over `reply_q` whose coroutine fails.
        struct failing_handler
        {
        };

        task< int > handle( task_ctx& ctx, failing_handler&, req& )
        {
                std::ignore = ctx;
                co_yield with_error( task_error::task_unfinished );
                co_return 0;
        }

        using failing_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< int > >, reply_q, failing_handler >;

        /// `pop()` over a move-only element type, for the borrowed delivery of a call.
        struct typed_pop_call_cfg : queue_default_cfg< nd_mem >
        {
                static constexpr async_queue_api pop_api                 = async_queue_api::parking;
                static constexpr bool            trivially_copyable_only = false;
                using push_and_wait_signatures                           = completion_signatures<
                    set_value_t(),
                    set_error_t( task_error ),
                    set_stopped_t() >;
        };
        using typed_pop_call_q = async_queue< typed_pop_call_cfg, counted >;

        struct counted_pop_recv
        {
                using receiver_concept = receiver_t;

                void const** seen_at;

                void set_value( counted& c )
                {
                        *seen_at = &c;
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };
}  // namespace

TEST_CASE( "push_and_wait - a receiver without a stop token carries no cancellation" )
{
        constexpr std::size_t ptr = sizeof( void* );
        static_assert( !_queue_call_stoppable< call_q, nostop_call_recv > );
        static_assert( _queue_call_stoppable< call_q, call_recv > );
        static_assert( sizeof( _queue_call_op_of< call_q, nostop_call_recv > ) == 8 * ptr );
        static_assert( sizeof( _queue_call_op_of< call_q, call_recv > ) > 8 * ptr );

        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > log;

        int  one = 1;
        auto op  = q.push_and_wait( one ).connect( nostop_call_recv{ &log } );
        op.start();
        CHECK( q.size() == 1 );

        auto v = q.try_pop();
        REQUIRE( v );
        CHECK( v.get< int >() == 1 );
        CHECK( log == std::vector< std::string >{ "n:value" } );
}

TEST_CASE(
    "push_and_wait - a stop after a pump took the call, before its handler starts, is ignored" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog, clog;
        call_handler               h{ &hlog };
        inplace_stop_source        src;

        call_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        int  two = 2;
        auto op  = q.push_and_wait( two ).connect( call_recv{ &clog, "c", src.get_token() } );
        op.start();  // held by the pump; the handler has not started
        CHECK( q.empty() );

        src.request_stop();
        CHECK( clog.empty() );

        ctx.core.run_n( 4 );
        CHECK( hlog == std::vector< std::string >{ "int:2 start", "int:2 done" } );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "push_and_wait - a stop requested after completion does nothing" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > clog;
        inplace_stop_source        src;

        {
                int  one = 1;
                auto op =
                    q.push_and_wait( one ).connect( call_recv{ &clog, "c", src.get_token() } );
                op.start();

                auto v = q.try_pop();
                REQUIRE( v );
                CHECK( clog == std::vector< std::string >{ "c:value" } );

                // The stop callback is still registered: the request must find a completed call
                // and leave it alone.
                src.request_stop();
                CHECK( clog == std::vector< std::string >{ "c:value" } );
        }
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "push_and_wait - cancelling a queued call awaited by a task stops the task" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > tlog;
        inplace_stop_source        src;

        req  r{ .id = 1 };
        int  done = 0;
        auto t =
            pw_done_task( ctx, q, r, done ).connect( call_recv{ &tlog, "t", src.get_token() } );
        t.start();
        ctx.core.run_once();  // the task runs to its call, which queues
        CHECK( q.size() == 1 );

        src.request_stop();
        CHECK( q.size() == 0 );
        CHECK( done == 0 );
        CHECK( tlog == std::vector< std::string >{ "t:stopped" } );
        CHECK( !ctx.core.run_once() );
}

TEST_CASE( "push_and_wait - a connected call that never starts leaves no trace" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > clog;
        inplace_stop_source        src;

        {
                int  one = 1;
                auto op =
                    q.push_and_wait( one ).connect( call_recv{ &clog, "c", src.get_token() } );
                std::ignore = op;
        }
        CHECK( q.size() == 0 );
        CHECK( clog.empty() );
        src.request_stop();
        CHECK( clog.empty() );
}

TEST_CASE( "push_and_wait - destroying a queued call unregisters its stop callback" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > clog;
        inplace_stop_source        src;

        {
                int  one = 1;
                auto op =
                    q.push_and_wait( one ).connect( call_recv{ &clog, "c", src.get_token() } );
                op.start();
                CHECK( q.size() == 1 );
        }
        CHECK( q.size() == 0 );
        src.request_stop();
        CHECK( clog.empty() );
}

TEST_CASE( "push_and_wait - try_pop() completes calls of both element kinds on a mixed queue" )
{
        static_assert( !mixed_call_q::_traits::plain && !mixed_call_q::_traits::all_vtables );

        nd_mem                     mem;
        mixed_call_q               q{ mem };
        std::vector< std::string > log;

        int     four = 4;
        counted five{ 5 };
        counted::moves = 0;
        auto a         = q.push_and_wait( four ).connect( call_recv{ &log, "a" } );
        a.start();
        auto b = q.push_and_wait( five ).connect( call_recv{ &log, "b" } );
        b.start();
        CHECK( q.size() == 2 );

        auto v1 = q.try_pop();
        REQUIRE( v1 );
        CHECK( v1.get< int >() == 4 );
        CHECK( log == std::vector< std::string >{ "a:value" } );

        auto v2 = q.try_pop();
        REQUIRE( v2 );
        CHECK( v2.get< counted >().id == 5 );
        CHECK( counted::moves == 1 );
        CHECK( log == std::vector< std::string >{ "a:value", "b:value" } );
}

TEST_CASE( "push_and_wait - an empty element type is called like any other" )
{
        static_assert( ping_call_q::_traits::call_desc_of< ping >.payload == 0 );

        nd_mem                     mem;
        ping_call_q                q{ mem };
        std::vector< std::string > log;

        ping pg{};
        auto op = q.push_and_wait( pg ).connect( call_recv{ &log, "p" } );
        op.start();
        auto v = q.try_pop();
        REQUIRE( v );
        CHECK( v.holds< ping >() );
        CHECK( log == std::vector< std::string >{ "p:value" } );

        void const* seen = nullptr;
        auto        pop  = q.pop().connect( ping_pop_recv{ &seen } );
        pop.start();
        auto op2 = q.push_and_wait( pg ).connect( call_recv{ &log, "p2" } );
        op2.start();
        CHECK( seen == &pg );
        CHECK( log == std::vector< std::string >{ "p:value", "p2:value" } );
}

TEST_CASE( "event_pump - the handler's value converts into the call's reply" )
{
        nd_mem        mem;
        task_ctx      ctx{ mem };
        reply16_q     q{ mem };
        reply_handler h;

        reply16_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        std::vector< std::string > rlog;
        req                        r{ .id = 300 };
        auto                       op = q.push_and_wait( r ).connect( reply16_recv{ &rlog } );
        op.start();
        ctx.core.run_n( 8 );
        CHECK( rlog == std::vector< std::string >{ "value:301" } );
        CHECK( r.reply == 301 );
}

TEST_CASE( "event_pump - a call without a reply drops the handler's value" )
{
        nd_mem       mem;
        task_ctx     ctx{ mem };
        call_q       q{ mem };
        drop_handler h;

        drop_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        std::vector< std::string > clog;
        int                        one = 1;
        auto                       op  = q.push_and_wait( one ).connect( call_recv{ &clog, "c" } );
        op.start();
        ctx.core.run_n( 8 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "event_pump - a failing handler coroutine completes the call with its error" )
{
        nd_mem          mem;
        task_ctx        ctx{ mem };
        reply_q         q{ mem };
        failing_handler h;

        failing_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        std::vector< std::string > rlog;
        req                        r{ .id = 1 };
        auto                       op = q.push_and_wait( r ).connect( reply_recv{ &rlog } );
        op.start();
        ctx.core.run_n( 8 );
        CHECK( rlog == std::vector< std::string >{ "error" } );
        CHECK( !ctx.core.run_once() );
}

TEST_CASE( "event_pump - stopping while a call's handler runs lets it finish" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog, clog, slog;
        call_handler               h{ &hlog };

        stoppable_call_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        int  two = 2;
        auto op  = q.push_and_wait( two ).connect( call_recv{ &clog, "c" } );
        op.start();
        ctx.core.run_once();  // handler started
        ctx.core.run_once();  // handler suspended mid-flight
        REQUIRE( hlog == std::vector< std::string >{ "int:2 start" } );

        auto st = p.stop().connect( sig_recv{ &slog, "stop" } );
        st.start();
        CHECK( clog.empty() );

        ctx.core.run_once();  // the handler resumes and finishes
        CHECK( hlog == std::vector< std::string >{ "int:2 start", "int:2 done" } );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
        ctx.core.run_n( 4 );
        CHECK( slog == std::vector< std::string >{ "stop:value" } );
}

TEST_CASE(
    "event_pump - close() while the pump holds a call completes at once; the pump then ends" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog, log;
        call_handler               h{ &hlog };

        call_pump_t p{ ctx, q, h };
        p.start();
        ctx.core.run_once();

        int  three = 3;
        auto op    = q.push_and_wait( three ).connect( call_recv{ &log, "c" } );
        op.start();  // held by the pump: nothing is queued any more

        auto cl = q.close().connect( sig_recv{ &log, "close" } );
        cl.start();
        CHECK( log == std::vector< std::string >{ "close:value" } );

        ctx.core.run_n( 8 );
        CHECK( hlog == std::vector< std::string >{ "int:3 start", "int:3 done" } );
        CHECK( log == std::vector< std::string >{ "close:value", "c:value" } );
        CHECK( !ctx.core.run_once() );  // the pump found the queue closed and stays idle
}

TEST_CASE( "event_pump - finish() answers the running call and leaves the next one queued" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog1, hlog2, clog;
        call_handler               h1{ &hlog1 }, h2{ &hlog2 };

        call_pump_t p1{ ctx, q, h1 };
        p1.start();
        CHECK( ctx.core.run_once() );  // p1: parks

        int  one = 1, two = 2;
        auto a = q.push_and_wait( one ).connect( call_recv{ &clog, "a" } );
        a.start();
        auto b = q.push_and_wait( two ).connect( call_recv{ &clog, "b" } );
        b.start();
        CHECK( ctx.core.run_once() );  // p1: starts the handler of a
        CHECK( ctx.core.run_once() );  // handler: suspends
        p1.finish();
        CHECK( ctx.core.run_once() );  // handler: ends
        CHECK( clog == std::vector< std::string >{ "a:value" } );
        CHECK( !p1.idle() );
        CHECK( ctx.core.run_once() );  // p1
        CHECK( p1.idle() );
        CHECK( !ctx.core.run_once() );
        CHECK( q.size() == 1 );

        call_pump_t p2{ ctx, q, h2 };
        p2.start();
        ctx.core.run_n( 8 );
        CHECK( clog == std::vector< std::string >{ "a:value", "b:value" } );
        CHECK( hlog1 == std::vector< std::string >{ "int:1 start", "int:1 done" } );
        CHECK( hlog2 == std::vector< std::string >{ "int:2 start", "int:2 done" } );
}

TEST_CASE( "event_pump - two pumps share a queue with calls" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > hlog1, hlog2, clog;
        call_handler               h1{ &hlog1 }, h2{ &hlog2 };

        call_pump_t p1{ ctx, q, h1 };
        call_pump_t p2{ ctx, q, h2 };
        p1.start();
        p2.start();
        ctx.core.run_n( 2 );  // both parked, p1 first

        int  one = 1, two = 2;
        auto a = q.push_and_wait( one ).connect( call_recv{ &clog, "a" } );
        a.start();
        auto b = q.push_and_wait( two ).connect( call_recv{ &clog, "b" } );
        b.start();
        CHECK( q.empty() );

        ctx.core.run_n( 16 );
        CHECK( hlog1 == std::vector< std::string >{ "int:1 start", "int:1 done" } );
        CHECK( hlog2 == std::vector< std::string >{ "int:2 start", "int:2 done" } );
        CHECK( clog == std::vector< std::string >{ "a:value", "b:value" } );
}

TEST_CASE( "push_and_wait - several queued calls complete in order" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > log;

        int  a = 1, b = 2, c = 3;
        auto oa = q.push_and_wait( a ).connect( call_recv{ &log, "c1" } );
        oa.start();
        auto ob = q.push_and_wait( b ).connect( call_recv{ &log, "c2" } );
        ob.start();
        auto oc = q.push_and_wait( c ).connect( call_recv{ &log, "c3" } );
        oc.start();
        CHECK( q.size() == 3 );

        for ( int expected = 1; expected <= 3; ++expected ) {
                auto v = q.try_pop();
                REQUIRE( v );
                CHECK( v.get< int >() == expected );
        }
        CHECK( log == std::vector< std::string >{ "c1:value", "c2:value", "c3:value" } );
        CHECK( q.empty() );
}

TEST_CASE( "push_and_wait - a task and a plain receiver await calls on one queue" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > clog;

        req  r{ .id = 6 };
        int  done = 0;
        auto t    = pw_done_task( ctx, q, r, done ).connect( _dummy_receiver{} );
        t.start();
        ctx.core.run_once();  // the task's call is queued first

        int  one = 1;
        auto op  = q.push_and_wait( one ).connect( call_recv{ &clog, "c" } );
        op.start();
        CHECK( q.size() == 2 );

        auto v1 = q.try_pop();
        REQUIRE( v1 );
        CHECK( v1.get< req >().id == 6 );
        CHECK( clog.empty() );
        CHECK( done == 0 );

        auto v2 = q.try_pop();
        REQUIRE( v2 );
        CHECK( v2.get< int >() == 1 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );

        ctx.core.run_n( 4 );
        CHECK( done == 1 );
}

TEST_CASE( "push_and_wait - pop() borrows a move-only element in place" )
{
        nd_mem                     mem;
        typed_pop_call_q           q{ mem };
        std::vector< std::string > clog;

        void const* seen = nullptr;
        auto        pop  = q.pop().connect( counted_pop_recv{ &seen } );
        pop.start();

        counted c{ 9 };
        counted::moves = 0;
        auto op        = q.push_and_wait( c ).connect( call_recv{ &clog, "c" } );
        op.start();
        CHECK( seen == &c );
        CHECK( counted::moves == 0 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

namespace
{
        struct call_pop_value_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;

                void set_value( int v )
                {
                        log->push_back( "int:" + std::to_string( v ) );
                }

                void set_value( req r )
                {
                        log->push_back( "req:" + std::to_string( r.id ) );
                }

                void set_stopped()
                {
                        log->push_back( "stopped" );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        template < typename Q >
        concept _has_pop_value = requires( Q& q ) { q.pop_value(); };
}  // namespace

TEST_CASE( "push_and_wait - a call taken by pop_value() completes once the receiver returns" )
{
        nd_mem                     mem;
        call_q                     q{ mem };
        std::vector< std::string > log;

        auto pop = q.pop_value().connect( call_pop_value_recv{ &log } );
        pop.start();

        int  seven = 7;
        auto op    = q.push_and_wait( seven ).connect( call_recv{ &log, "c" } );
        op.start();

        CHECK( log == std::vector< std::string >{ "int:7", "c:value" } );
        CHECK( q.empty() );
}

TEST_CASE( "push_and_wait - pop_value() moves the caller's element into its receiver once" )
{
        nd_mem                     mem;
        typed_pop_call_q           q{ mem };
        std::vector< std::string > clog;
        std::optional< counted >   got;

        auto pop = q.pop_value().connect( keep_recv< counted >{ &got } );
        pop.start();

        counted c{ 9 };
        counted::moves = 0;
        auto op        = q.push_and_wait( c ).connect( call_recv{ &clog, "c" } );
        op.start();
        REQUIRE( got.has_value() );
        CHECK( got->id == 9 );
        CHECK( counted::moves == 1 );
        CHECK( clog == std::vector< std::string >{ "c:value" } );
}

TEST_CASE( "async_queue - pop_value() completes by value and exists exactly where pop() does" )
{
        using q_sigs = decltype( std::declval< q_t& >().pop_value() )::completion_signatures;
        static_assert( std::same_as<
                       q_sigs,
                       completion_signatures<
                           set_value_t( int ),
                           set_value_t( std::string ),
                           set_stopped_t() > > );

        using parking_sigs =
            decltype( std::declval< int_pop_q& >().pop_value() )::completion_signatures;
        static_assert( std::same_as< parking_sigs, completion_signatures< set_value_t( int ) > > );

        static_assert( !_has_pop_value< async_queue< minimal_cfg, int > > );
        static_assert( _has_pop_value< int_pop_q > );
        static_assert( !_has_pop_value< reply_q > );
        static_assert( !_has_pop< async_queue< minimal_cfg, int > > );
        static_assert( _has_pop< int_pop_q > );
        static_assert( !_has_pop< reply_q > );
}

TEST_CASE( "async_queue - pop operations of queues over one core share their base" )
{
        using one_type_pop =
            decltype( std::declval< int_pop_q& >().pop().connect( std::declval< pop_recv >() ) );
        using two_types_pop_value =
            decltype( std::declval< async_queue< pop_only_cfg, int, std::string >& >()
                          .pop_value()
                          .connect( std::declval< pop_recv >() ) );
        static_assert( std::same_as< one_type_pop::_base, two_types_pop_value::_base > );
}

namespace
{
        /// Counts the nodes it has handed out and not taken back, and refuses beyond `limit`.
        struct de_mem
        {
                int live  = 0;
                int limit = 100;

                void* allocate( std::size_t bytes, std::size_t align )
                {
                        if ( live == limit )
                                return nullptr;
                        ++live;
                        return ::operator new( bytes, std::align_val_t( align ) );
                }

                void deallocate( void* p, std::size_t /*bytes*/, std::size_t align )
                {
                        --live;
                        ::operator delete( p, std::align_val_t( align ) );
                }
        };

        struct de_cfg : queue_default_cfg< de_mem >
        {
                static constexpr async_queue_api pop_api                 = async_queue_api::parking;
                static constexpr async_queue_api push_api                = async_queue_api::parking;
                static constexpr bool            trivially_copyable_only = false;
                static constexpr bool            derived_elements        = true;
        };

        /// Its destructor is not virtual: the queue destroys a derived object as what it is.
        struct de_base
        {
                de_base() = default;
                explicit de_base( int xx ) noexcept
                  : x( xx )
                {
                }
                de_base( de_base&& ) noexcept = default;
                ~de_base()                    = default;

                [[nodiscard]] virtual int id() const noexcept
                {
                        return 0;
                }

                int x = 0;
        };

        /// Counts its destructions, but not those of moved-from objects.
        struct de_derived : de_base
        {
                de_derived( int* destroyed, int xx, int yy ) noexcept
                  : de_base( xx )
                  , destroyed( destroyed )
                  , y( yy )
                {
                }
                de_derived( de_derived&& o ) noexcept
                  : de_base( std::move( o ) )
                  , destroyed( std::exchange( o.destroyed, nullptr ) )
                  , y( o.y )
                {
                }
                ~de_derived()
                {
                        if ( destroyed )
                                ++*destroyed;
                }

                [[nodiscard]] int id() const noexcept override
                {
                        return 1;
                }

                int* destroyed;
                int  y;
        };

        struct de_other
        {
        };

        struct de_both : de_base, de_other
        {
        };

        struct de_unrelated
        {
        };

        struct de_traced_base
        {
                virtual void trace()
                {
                }
        };

        /// Its `de_base` part does not lie at its start.
        struct de_misplaced : de_traced_base, de_base
        {
        };

        struct de_throwing_move : de_base
        {
                de_throwing_move() = default;
                de_throwing_move( de_throwing_move&& o )
                  : de_base( std::move( o ) )
                {
                }
        };

        using de_q = async_queue< de_cfg, de_base, int >;

        std::string de_describe( de_base& b )
        {
                if ( b.id() == 1 )
                        return "derived:" + std::to_string( b.x ) + ":" +
                               std::to_string( static_cast< de_derived& >( b ).y );
                return "base:" + std::to_string( b.x );
        }

        struct de_pop_recv
        {
                using receiver_concept = receiver_t;

                std::vector< std::string >* log;

                void set_value( de_base& b )
                {
                        log->push_back( de_describe( b ) );
                }

                void set_value( int& v )
                {
                        log->push_back( "int:" + std::to_string( v ) );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        struct de_push_recv
        {
                using receiver_concept = receiver_t;

                int* done;

                void set_value() noexcept
                {
                        ++*done;
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        struct de_handler
        {
                ll_source< unit, set_value_t() >* gate;
                std::vector< std::string >*       log;
        };

        task< void > handle( task_ctx& ctx, de_handler& h, de_base& ev )
        {
                h.log->push_back( "start:" + de_describe( ev ) );
                co_await h.gate->schedule();
                h.log->push_back( "done:" + de_describe( ev ) );
                std::ignore = ctx;
        }

        task< void > handle( task_ctx& ctx, de_handler& h, int& ev )
        {
                h.log->push_back( "int:" + std::to_string( ev ) );
                std::ignore = ctx;
                co_return;
        }

        using de_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, de_q, de_handler& >;

        struct de_call_cfg : de_cfg
        {
                using push_and_wait_signatures = completion_signatures<
                    set_value_t(),
                    set_error_t( task_error ),
                    set_stopped_t() >;
        };

        using de_call_q = async_queue< de_call_cfg, de_base >;

        using de_call_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, de_call_q, de_handler& >;

        template < typename Q, typename U >
        concept _can_try_push = requires( Q& q, U u ) { q.try_push( std::move( u ) ); };

        template < typename Q, typename U >
        concept _can_push = requires( Q& q, U u ) { q.push( std::move( u ) ); };

        template < typename Q >
        concept _has_value_type = requires { typename Q::value_type; };

        template < typename P >
        concept _has_event_type = requires { typename P::event_type; };

        struct de_cfg_plain : de_cfg
        {
                static constexpr bool derived_elements = false;
        };

        void de_open( std::vector< std::string >& log, de_q& q )
        {
                auto op = q.pop().connect( de_pop_recv{ &log } );
                op.start();
        }
}  // namespace

namespace
{
        struct de_command
        {
                [[nodiscard]] virtual int run() const noexcept = 0;
        };

        struct de_blink : de_command
        {
                explicit de_blink( int t ) noexcept
                  : times( t )
                {
                }

                [[nodiscard]] int run() const noexcept override
                {
                        return times;
                }

                int times;
        };

        using de_command_q = async_queue< de_cfg, de_command >;

        struct de_command_recv
        {
                using receiver_concept = receiver_t;

                int* out;

                void set_value( de_command& c )
                {
                        *out = c.run();
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        struct de_runner
        {
                int* out;
        };

        task< void > handle( task_ctx& ctx, de_runner& r, de_command& c )
        {
                *r.out      = c.run();
                std::ignore = ctx;
                co_return;
        }

        using de_command_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, de_command_q, de_runner >;
}  // namespace

TEST_CASE( "async_queue - derived_elements takes an abstract element type" )
{
        nd_mem       tmem;
        task_ctx     ctx{ tmem };
        de_mem       mem;
        de_command_q q{ mem };
        int          out = 0;

        CHECK( q.try_push( de_blink{ 3 } ) );
        auto op = q.pop().connect( de_command_recv{ &out } );
        op.start();
        CHECK( out == 3 );

        de_command_pump_t p{ ctx, q, de_runner{ &out } };
        p.start();
        ctx.core.run_n( 4 );
        CHECK( q.try_push( de_blink{ 5 } ) );
        ctx.core.run_n( 8 );
        CHECK( out == 5 );
        CHECK( mem.live == 0 );
}

static task< void > de_call_task( task_ctx&, de_call_q& q, de_derived& d, int& done )
{
        co_await q.push_and_wait( d );
        ++done;
}

TEST_CASE( "async_queue - derived_elements admits a type derived from exactly one element type" )
{
        using two_bases_q = async_queue< de_cfg, de_base, de_other >;
        static_assert( _can_try_push< de_q, de_derived > );
        static_assert( _can_push< de_q, de_derived > );
        static_assert( _can_try_push< de_q, de_base > );
        static_assert( _can_try_push< de_q, int > );
        static_assert( !_can_try_push< de_q, de_unrelated > );
        static_assert( !_can_try_push< two_bases_q, de_both > );
        static_assert( _can_try_push< two_bases_q, de_base > );
        static_assert( _has_pop< de_q > );
        static_assert( !_has_try_pop< de_q > );
        static_assert( !_has_pop_value< de_q > );
        static_assert( !_can_try_push< async_queue< pop_only_cfg, de_base >, de_derived > );
        static_assert( !_can_try_push< de_q, de_misplaced > );
        static_assert( !_can_push< de_q, de_misplaced > );
        static_assert( !_can_try_push< de_q, de_throwing_move > );
        static_assert( !std::constructible_from< de_q::push_bundle, de_misplaced&& > );
        static_assert( !_has_value_type< de_q > );
        static_assert( _has_value_type< async_queue< de_cfg_plain, de_base > > );
        static_assert( !_has_event_type< de_pump_t > );
}

TEST_CASE( "async_queue - derived_elements delivers the derived object and destroys it as such" )
{
        de_mem                     mem;
        std::vector< std::string > log;
        int                        destroyed = 0;
        {
                de_q q{ mem };
                CHECK( q.try_push( de_derived{ &destroyed, 3, 7 } ) );
                CHECK( mem.live == 1 );
                de_open( log, q );
                CHECK( log == std::vector< std::string >{ "derived:3:7" } );
                CHECK( destroyed == 1 );
                CHECK( mem.live == 0 );

                CHECK( q.try_push( de_derived{ &destroyed, 1, 1 } ) );
                CHECK( q.try_push( de_derived{ &destroyed, 2, 2 } ) );
                CHECK( destroyed == 1 );
        }
        CHECK( destroyed == 3 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_queue - derived_elements keeps FIFO order across derived, base and other types" )
{
        de_mem                     mem;
        de_q                       q{ mem };
        std::vector< std::string > log;
        int                        destroyed = 0;

        CHECK( q.try_push( de_derived{ &destroyed, 1, 5 } ) );
        CHECK( q.try_push( 7 ) );
        CHECK( q.try_push( de_base{ 2 } ) );
        de_open( log, q );
        de_open( log, q );
        de_open( log, q );
        CHECK( log == std::vector< std::string >{ "derived:1:5", "int:7", "base:2" } );
        CHECK( destroyed == 1 );
        CHECK( mem.live == 0 );
}

TEST_CASE(
    "event_pump - with derived_elements an item stays in its node until its handler finishes" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        de_q                             q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        int                              destroyed = 0;
        de_handler                       h{ &gate, &log };
        de_pump_t                        p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( de_derived{ &destroyed, 3, 7 } ) );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:derived:3:7" } );
        CHECK( destroyed == 0 );
        CHECK( mem.live == 1 );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:derived:3:7", "done:derived:3:7" } );
        CHECK( destroyed == 1 );
        CHECK( mem.live == 0 );

        CHECK( q.try_push( 5 ) );
        ctx.core.run_n( 8 );
        CHECK( log.back() == "int:5" );
        CHECK( mem.live == 0 );
}

TEST_CASE(
    "event_pump - with derived_elements releasing a kept node serves a producer waiting for memory" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        de_q                             q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        int                              destroyed = 0, pushed = 0;
        de_handler                       h{ &gate, &log };
        de_pump_t                        p{ ctx, q, h };
        mem.limit = 1;
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( de_derived{ &destroyed, 1, 1 } ) );
        ctx.core.run_n( 8 );
        auto op = q.push( de_derived{ &destroyed, 2, 2 } ).connect( de_push_recv{ &pushed } );
        op.start();
        CHECK( pushed == 0 );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( pushed == 1 );
        CHECK( destroyed == 1 );
        CHECK(
            log == std::vector< std::string >{
                       "start:derived:1:1", "done:derived:1:1", "start:derived:2:2" } );
        CHECK( mem.live == 1 );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( destroyed == 2 );
        CHECK( mem.live == 0 );
}

TEST_CASE(
    "event_pump - with derived_elements push_and_wait() hands the caller's derived object over" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        de_call_q                        q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        int                              destroyed = 0, done = 0;
        de_handler                       h{ &gate, &log };
        de_call_pump_t                   p{ ctx, q, h };
        de_derived                       d{ &destroyed, 3, 7 };
        p.start();
        ctx.core.run_n( 4 );

        auto t = de_call_task( ctx, q, d, done ).connect( _dummy_receiver{} );
        t.start();
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:derived:3:7" } );
        CHECK( done == 0 );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:derived:3:7", "done:derived:3:7" } );
        CHECK( done == 1 );
        CHECK( destroyed == 0 );
        CHECK( mem.live == 0 );
}


namespace
{
        struct de_grand : de_derived
        {
                using de_derived::de_derived;
        };

        template < typename Q >
        concept _accepts_const_derived_call =
            requires( Q& q, de_derived const& v ) { q.push_and_wait( v ); };

        /// Its unary `operator&` must not be what the queue takes the address of.
        struct de_amp
        {
                de_amp* operator&() noexcept
                {
                        return nullptr;
                }

                int v;
        };

        using de_command_call_q = async_queue< de_call_cfg, de_command >;

        using de_command_call_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, de_command_call_q, de_runner >;

        struct de_close_cfg : de_cfg
        {
                static constexpr bool is_closeable = true;
        };

        using de_close_q = async_queue< de_close_cfg, de_base >;

        struct de_stop_pump_cfg : pump_default_cfg< task_ctx, task< void > >
        {
                static constexpr bool is_stoppable = true;
        };

        using de_close_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, de_close_q, de_handler& >;

        using de_stop_pump_t = event_pump< de_stop_pump_cfg, de_q, de_handler& >;
}  // namespace

static task< void > de_command_call_task( task_ctx&, de_command_call_q& q, de_blink& b, int& done )
{
        co_await q.push_and_wait( b );
        ++done;
}

TEST_CASE( "async_queue - derived_elements admits a type derived through another" )
{
        de_mem                     mem;
        de_q                       q{ mem };
        std::vector< std::string > log;
        int                        destroyed = 0;
        static_assert( de_q::_traits::slot_index< de_grand > == 0 );
        CHECK( q.try_push( de_grand{ &destroyed, 5, 6 } ) );
        de_open( log, q );
        CHECK( log == std::vector< std::string >{ "derived:5:6" } );
        CHECK( destroyed == 1 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_queue - derived_elements refuses a const object" )
{
        static_assert( de_q::_traits::slot_index< de_derived const > == 2 );
        static_assert( !std::constructible_from< de_q::push_bundle, de_derived const&& > );
        static_assert( std::constructible_from< de_q::push_bundle, de_derived&& > );
        static_assert( !_accepts_const_derived_call< de_call_q > );
}

TEST_CASE( "async_queue - an element type with its own unary operator& is pushed" )
{
        de_mem                                             mem;
        async_queue< queue_default_cfg< de_mem >, de_amp > q{ mem };
        CHECK( q.try_push( de_amp{ 7 } ) );
        auto v = q.try_pop();
        REQUIRE( v.holds< de_amp >() );
        CHECK( v.get_if< de_amp >()->v == 7 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_queue - derived_elements hands an explicitly built push_bundle over" )
{
        de_mem                     mem;
        de_q                       q{ mem };
        std::vector< std::string > log;
        int                        destroyed = 0;
        CHECK( q.try_push( de_q::push_bundle( de_derived{ &destroyed, 4, 9 } ) ) );
        de_open( log, q );
        CHECK( log == std::vector< std::string >{ "derived:4:9" } );
        CHECK( destroyed == 1 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - with derived_elements push_and_wait() of an abstract element type" )
{
        nd_mem                 tmem;
        task_ctx               ctx{ tmem };
        de_mem                 mem;
        de_command_call_q      q{ mem };
        int                    out = 0, done = 0;
        de_blink               b{ 6 };
        de_command_call_pump_t p{ ctx, q, de_runner{ &out } };
        p.start();
        ctx.core.run_n( 4 );

        auto t = de_command_call_task( ctx, q, b, done ).connect( _dummy_receiver{} );
        t.start();
        ctx.core.run_n( 8 );
        CHECK( out == 6 );
        CHECK( done == 1 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_queue - with derived_elements pop() completes a push_and_wait() call" )
{
        nd_mem                     tmem;
        task_ctx                   ctx{ tmem };
        de_mem                     mem;
        de_call_q                  q{ mem };
        std::vector< std::string > log;
        int                        destroyed = 0, done = 0;
        de_derived                 d{ &destroyed, 2, 8 };

        auto t = de_call_task( ctx, q, d, done ).connect( _dummy_receiver{} );
        t.start();
        ctx.core.run_n( 4 );
        CHECK( done == 0 );

        auto op = q.pop().connect( de_pop_recv{ &log } );
        op.start();
        ctx.core.run_n( 4 );
        CHECK( log == std::vector< std::string >{ "derived:2:8" } );
        CHECK( done == 1 );
        CHECK( destroyed == 0 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - with derived_elements a pump destroyed before handling releases the node" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        de_q                             q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        int                              destroyed = 0;
        de_handler                       h{ &gate, &log };
        {
                de_pump_t p{ ctx, q, h };
                p.start();
                ctx.core.run_n( 4 );
                CHECK( q.try_push( de_derived{ &destroyed, 3, 7 } ) );
                CHECK( mem.live == 1 );
                CHECK( log.empty() );
        }
        CHECK( destroyed == 1 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - with derived_elements close() completes while an item is kept" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        de_close_q                       q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log, close_log;
        int                              destroyed = 0;
        de_handler                       h{ &gate, &log };
        de_close_pump_t                  p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( de_derived{ &destroyed, 3, 7 } ) );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:derived:3:7" } );

        auto close_op = q.close().connect( sig_recv{ &close_log, "c" } );
        close_op.start();
        ctx.core.run_n( 8 );
        CHECK( close_log == std::vector< std::string >{ "c:value" } );
        CHECK( mem.live == 1 );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:derived:3:7", "done:derived:3:7" } );
        CHECK( destroyed == 1 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - with derived_elements stop() lets a kept item's handler finish" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        de_q                             q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log, stop_log;
        int                              destroyed = 0;
        de_handler                       h{ &gate, &log };
        de_stop_pump_t                   p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( de_derived{ &destroyed, 3, 7 } ) );
        ctx.core.run_n( 8 );
        auto stop_op = p.stop().connect( sig_recv{ &stop_log, "s" } );
        stop_op.start();
        ctx.core.run_n( 8 );
        CHECK( stop_log.empty() );
        CHECK( mem.live == 1 );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:derived:3:7", "done:derived:3:7" } );
        CHECK( stop_log == std::vector< std::string >{ "s:value" } );
        CHECK( destroyed == 1 );
        CHECK( mem.live == 0 );
}


namespace
{
        struct kept_cfg : queue_default_cfg< de_mem >
        {
                static constexpr async_queue_api push_api = async_queue_api::parking;
        };

        using kept_q = async_queue< kept_cfg, int >;

        struct kept_handler
        {
                ll_source< unit, set_value_t() >* gate;
                std::vector< std::string >*       log;
        };

        task< void > handle( task_ctx& ctx, kept_handler& h, int& ev )
        {
                h.log->push_back( "start:" + std::to_string( ev ) );
                co_await h.gate->schedule();
                h.log->push_back( "done:" + std::to_string( ev ) );
                std::ignore = ctx;
        }

        using kept_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, kept_q, kept_handler& >;
}  // namespace

TEST_CASE( "event_pump - an item stays in its node until its handler finishes" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        kept_q                           q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        int                              pushed = 0;
        kept_handler                     h{ &gate, &log };
        kept_pump_t                      p{ ctx, q, h };
        mem.limit = 1;
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:1" } );
        CHECK( mem.live == 1 );
        CHECK( !q.try_push( 2 ) );
        auto op = q.push( 2 ).connect( de_push_recv{ &pushed } );
        op.start();
        CHECK( pushed == 0 );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( pushed == 1 );
        CHECK( log == std::vector< std::string >{ "start:1", "done:1", "start:2" } );
        CHECK( mem.live == 1 );

        broadcast( gate, []( auto& e ) {
                e.set_value();
        } );
        ctx.core.run_n( 8 );
        CHECK( log.back() == "done:2" );
        CHECK( mem.live == 0 );
}


namespace
{
        struct self_push_handler
        {
                kept_q* q;
                bool*   pushed;
        };

        task< void > handle( task_ctx& ctx, self_push_handler& h, int& /*ev*/ )
        {
                *h.pushed   = h.q->try_push( 9 );
                std::ignore = ctx;
                co_return;
        }

        using self_push_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, kept_q, self_push_handler >;

        /// Counts its moves.
        struct kept_counted
        {
                explicit kept_counted( int* moves ) noexcept
                  : moves( moves )
                {
                }
                kept_counted( kept_counted&& o ) noexcept
                  : moves( o.moves )
                {
                        ++*moves;
                }
                ~kept_counted() = default;

                int* moves;
        };

        struct kept_owning_cfg : kept_cfg
        {
                static constexpr bool trivially_copyable_only = false;
        };

        using kept_owning_q = async_queue< kept_owning_cfg, kept_counted >;

        struct kept_counted_handler
        {
                std::vector< int >* seen;
        };

        task< void > handle( task_ctx& ctx, kept_counted_handler& h, kept_counted& ev )
        {
                h.seen->push_back( *ev.moves );
                std::ignore = ctx;
                co_return;
        }

        using kept_owning_pump_t = event_pump<
            pump_default_cfg< task_ctx, task< void > >,
            kept_owning_q,
            kept_counted_handler >;

        using kept_big_q = async_queue< kept_cfg, std::array< char, 64 > >;
}  // namespace

TEST_CASE( "event_pump - its size does not depend on the queue's element types" )
{
        static_assert(
            sizeof( kept_pump_t ) == sizeof( event_pump<
                                             pump_default_cfg< task_ctx, task< void > >,
                                             kept_big_q,
                                             kept_handler& > ) );
}

TEST_CASE( "event_pump - a handler's try_push() competes with its own event for memory" )
{
        nd_mem           tmem;
        task_ctx         ctx{ tmem };
        de_mem           mem;
        kept_q           q{ mem };
        bool             pushed = true;
        self_push_pump_t p{ ctx, q, self_push_handler{ &q, &pushed } };
        mem.limit = 1;
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 8 );
        CHECK( !pushed );
        CHECK( mem.live == 0 );
        CHECK( q.empty() );
}

TEST_CASE( "event_pump - a destroyed pump releases its item and serves a producer waiting for it" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        kept_q                           q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        int                              pushed = 0;
        kept_handler                     h{ &gate, &log };
        mem.limit = 1;
        auto op   = q.push( 2 ).connect( de_push_recv{ &pushed } );
        {
                kept_pump_t p{ ctx, q, h };
                p.start();
                ctx.core.run_n( 4 );
                CHECK( q.try_push( 1 ) );
                op.start();
                CHECK( pushed == 0 );
                CHECK( log.empty() );
        }
        CHECK( pushed == 1 );
        CHECK( mem.live == 1 );
        CHECK( q.size() == 1 );
}

TEST_CASE( "event_pump - hands an owning item to its handler without moving it" )
{
        nd_mem             tmem;
        task_ctx           ctx{ tmem };
        de_mem             mem;
        kept_owning_q      q{ mem };
        std::vector< int > seen;
        int                moves = 0;
        kept_owning_pump_t p{ ctx, q, kept_counted_handler{ &seen } };
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( kept_counted{ &moves } ) );
        CHECK( moves == 1 );
        ctx.core.run_n( 8 );
        CHECK( seen == std::vector< int >{ 1 } );
        CHECK( moves == 1 );
        CHECK( mem.live == 0 );
}


namespace
{
        struct de_call_recv
        {
                using receiver_concept = receiver_t;

                std::string* out;

                void set_value() noexcept
                {
                        *out = "value";
                }

                void set_error( auto&& /*err*/ ) noexcept
                {
                        *out = "error";
                }

                void set_stopped() noexcept
                {
                        *out = "stopped";
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// Completes at once; its operation state records, when destroyed, the event it was
        /// given and how many nodes the memory resource still holds.
        struct lt_sender
        {
                using sender_concept        = sender_t;
                using completion_signatures = ecor::completion_signatures< set_value_t() >;

                int const*                  ev;
                de_mem*                     mem;
                std::vector< std::string >* log;

                template < typename R >
                struct op
                {
                        using operation_state_concept = operation_state_t;

                        R                           r;
                        int const*                  ev;
                        de_mem*                     mem;
                        std::vector< std::string >* log;

                        op( R rr, int const* e, de_mem* m, std::vector< std::string >* l ) noexcept
                          : r( std::move( rr ) )
                          , ev( e )
                          , mem( m )
                          , log( l )
                        {
                        }
                        op( op const& )            = delete;
                        op& operator=( op const& ) = delete;
                        ~op()
                        {
                                log->push_back(
                                    "op-dtor:" + std::to_string( *ev ) +
                                    ":live=" + std::to_string( mem->live ) );
                        }

                        void start() noexcept
                        {
                                r.set_value();
                        }
                };

                template < typename R >
                op< R > connect( R r ) noexcept
                {
                        return { std::move( r ), ev, mem, log };
                }
        };

        struct lt_handler
        {
                de_mem*                     mem;
                std::vector< std::string >* log;
        };

        lt_sender handle( task_ctx& /*ctx*/, lt_handler& h, int& ev )
        {
                return { &ev, h.mem, h.log };
        }

        using lt_pump_t = event_pump< pump_default_cfg< task_ctx, lt_sender >, kept_q, lt_handler >;
}  // namespace

TEST_CASE( "event_pump - an item is released only after its handler's operation state is gone" )
{
        nd_mem                     tmem;
        task_ctx                   ctx{ tmem };
        de_mem                     mem;
        kept_q                     q{ mem };
        std::vector< std::string > log;
        lt_pump_t                  p{ ctx, q, lt_handler{ &mem, &log } };
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( 5 ) );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "op-dtor:5:live=1" } );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - a destroyed pump completes a call it took but did not handle stopped" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        de_call_q                        q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        std::string                      out;
        int                              destroyed = 0;
        de_handler                       h{ &gate, &log };
        de_derived                       d{ &destroyed, 1, 2 };
        auto                             op = q.push_and_wait( d ).connect( de_call_recv{ &out } );
        {
                de_call_pump_t p{ ctx, q, h };
                p.start();
                ctx.core.run_n( 4 );
                op.start();
                CHECK( out.empty() );
                CHECK( log.empty() );
        }
        CHECK( out == "stopped" );
        CHECK( mem.live == 0 );
}


namespace
{
        struct empty_owning
        {
                empty_owning() noexcept = default;
                empty_owning( empty_owning&& /*o*/ ) noexcept
                {
                }
                ~empty_owning()
                {
                }
        };

        struct empty_plain
        {
        };

        template < typename T >
        bool payload_is_value()
        {
                using N = _queue_node_of< T >;
                alignas( N ) unsigned char raw[sizeof( N )];
                auto*                      n = ::new ( raw ) N( _queue_node_desc_of< T, 0 >, T{} );
                bool ok = _queue_payload< false >( *n ) == static_cast< void* >( &n->_val );
                n->~N();
                return ok;
        }
}  // namespace

TEST_CASE( "async_queue - the payload of a node is where its value lives, empty or not" )
{
        CHECK( payload_is_value< empty_owning >() );
        CHECK( payload_is_value< empty_plain >() );
        CHECK( payload_is_value< int >() );
        CHECK( payload_is_value< std::string >() );
}


namespace
{
        using ring_mem = circular_buffer_memory< uint16_t >;

        struct ring_kept_cfg : queue_default_cfg< ring_mem >
        {
                static constexpr async_queue_api push_api = async_queue_api::parking;
        };

        using ring_kept_q = async_queue< ring_kept_cfg, int >;

        using ring_kept_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, ring_kept_q, kept_handler& >;

        struct kept_close_cfg : kept_cfg
        {
                static constexpr bool is_closeable = true;
        };

        using kept_close_q = async_queue< kept_close_cfg, int >;

        using kept_close_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, kept_close_q, kept_handler& >;

        struct kept_stop_pump_cfg : pump_default_cfg< task_ctx, task< void > >
        {
                static constexpr bool is_stoppable = true;
        };

        using kept_stop_pump_t = event_pump< kept_stop_pump_cfg, kept_q, kept_handler& >;

        /// Records how many nodes the memory resource holds when it completes.
        struct live_recv
        {
                using receiver_concept = receiver_t;

                de_mem* mem;
                int*    live_at_completion;

                void set_value() noexcept
                {
                        *live_at_completion = mem->live;
                }

                void set_stopped() noexcept
                {
                        *live_at_completion = -1;
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        /// Records the order in which parked pushes complete.
        struct order_recv
        {
                using receiver_concept = receiver_t;

                std::vector< int >* order;
                int                 id;

                void set_value() noexcept
                {
                        order->push_back( id );
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };

        struct fwd_handler
        {
                kept_q*                     to;
                std::vector< std::string >* log;
        };

        task< void > handle( task_ctx& ctx, fwd_handler& h, int& ev )
        {
                h.log->push_back( "fwd-start:" + std::to_string( ev ) );
                co_await h.to->push( ev );
                h.log->push_back( "fwd-done:" + std::to_string( ev ) );
                std::ignore = ctx;
        }

        using fwd_pump_t =
            event_pump< pump_default_cfg< task_ctx, task< void > >, kept_q, fwd_handler >;

        void open_gate( ll_source< unit, set_value_t() >& gate )
        {
                broadcast( gate, []( auto& e ) {
                        e.set_value();
                } );
        }
}  // namespace

TEST_CASE( "event_pump - two pumps on a ring free their nodes as their handlers finish" )
{
        constexpr std::size_t node = sizeof( _queue_node_of< int > );
        static_assert( node % 8 == 0 && alignof( _queue_node_of< int > ) == 8 );

        nd_mem                                            tmem;
        task_ctx                                          ctx{ tmem };
        alignas( 8 ) std::array< uint8_t, 3 * node + 24 > buffer;
        ring_mem                                          mem{ std::span{ buffer } };
        ring_kept_q                                       q{ mem };
        ll_source< unit, set_value_t() >                  gate_a, gate_b;
        std::vector< std::string >                        log;
        int                                               pushed = 0;
        kept_handler                                      ha{ &gate_a, &log }, hb{ &gate_b, &log };
        ring_kept_pump_t                                  pa{ ctx, q, ha };
        ring_kept_pump_t                                  pb{ ctx, q, hb };
        pa.start();
        ctx.core.run_n( 4 );
        pb.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( 2 ) );
        CHECK( q.try_push( 3 ) );
        REQUIRE( !q.try_push( 9 ) );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:1", "start:2" } );
        auto op = q.push( 4 ).connect( de_push_recv{ &pushed } );
        op.start();

        // The newer node goes first and leaves a hole the ring cannot reuse.
        open_gate( gate_b );
        ctx.core.run_n( 8 );
        CHECK( log.back() == "start:3" );
        CHECK( pushed == 0 );

        // The oldest node goes, and the producer fits in front of the one still held.
        open_gate( gate_a );
        ctx.core.run_n( 8 );
        CHECK( pushed == 1 );
        CHECK( log.back() == "start:4" );

        open_gate( gate_a );
        open_gate( gate_b );
        ctx.core.run_n( 8 );
        CHECK( q.empty() );
        CHECK( mem.used_bytes() == 0 );
}

TEST_CASE( "event_pump - close() completes while an item of a plain queue is kept" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        kept_close_q                     q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log, close_log;
        kept_handler                     h{ &gate, &log };
        kept_close_pump_t                p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 8 );
        auto close_op = q.close().connect( sig_recv{ &close_log, "c" } );
        close_op.start();
        ctx.core.run_n( 8 );
        CHECK( close_log == std::vector< std::string >{ "c:value" } );
        CHECK( mem.live == 1 );

        open_gate( gate );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:1", "done:1" } );
        CHECK( mem.live == 0 );
        CHECK( !ctx.core.run_once() );
}

TEST_CASE( "event_pump - stop() completes after the kept item of a plain queue is released" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        kept_q                           q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        int                              live_at_stop = -2;
        kept_handler                     h{ &gate, &log };
        kept_stop_pump_t                 p{ ctx, q, h };
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 8 );
        auto stop_op = p.stop().connect( live_recv{ &mem, &live_at_stop } );
        stop_op.start();
        ctx.core.run_n( 8 );
        CHECK( live_at_stop == -2 );
        CHECK( mem.live == 1 );

        open_gate( gate );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "start:1", "done:1" } );
        CHECK( live_at_stop == 0 );
}

namespace
{
        struct finish_recv
        {
                using receiver_concept = receiver_t;

                kept_pump_t* pump;
                bool*        idle;

                void set_value() noexcept
                {
                        pump->finish();
                        *idle = pump->idle();
                }

                [[nodiscard]] empty_env get_env() const noexcept
                {
                        return {};
                }
        };
}  // namespace

TEST_CASE( "event_pump - finish() from a producer that the pump's own release admits" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        kept_q                           q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        kept_handler                     h{ &gate, &log };
        kept_pump_t                      p{ ctx, q, h };
        bool                             idle_inside = true;
        mem.limit                                    = 1;
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks

        CHECK( q.try_push( 1 ) );
        CHECK( ctx.core.run_once() );  // pump: starts the handler of 1
        CHECK( ctx.core.run_once() );  // handler: waits for the gate
        auto op2 = q.push( 2 ).connect( finish_recv{ &p, &idle_inside } );
        op2.start();

        open_gate( gate );
        CHECK( ctx.core.run_once() );  // handler: ends
        CHECK( ctx.core.run_once() );  // pump: releases 1, which admits 2
        CHECK( !idle_inside );
        CHECK( p.idle() );
        CHECK( !ctx.core.run_once() );
        CHECK( q.size() == 1 );
        CHECK( log == std::vector< std::string >{ "start:1", "done:1" } );
}

TEST_CASE(
    "event_pump - producers waiting for memory are admitted in order, one per released node" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        kept_q                           q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log;
        std::vector< int >               order;
        kept_handler                     h{ &gate, &log };
        kept_pump_t                      p{ ctx, q, h };
        mem.limit = 1;
        p.start();
        ctx.core.run_n( 4 );

        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 8 );
        auto op2 = q.push( 2 ).connect( order_recv{ &order, 2 } );
        auto op3 = q.push( 3 ).connect( order_recv{ &order, 3 } );
        op2.start();
        op3.start();
        CHECK( order.empty() );

        open_gate( gate );
        ctx.core.run_n( 8 );
        CHECK( order == std::vector< int >{ 2 } );
        CHECK( !q.try_push( 9 ) );

        open_gate( gate );
        ctx.core.run_n( 8 );
        CHECK( order == std::vector< int >{ 2, 3 } );

        open_gate( gate );
        ctx.core.run_n( 8 );
        CHECK(
            log == std::vector< std::string >{
                       "start:1", "done:1", "start:2", "done:2", "start:3", "done:3" } );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - a handler pushing into another queue over the same full memory waits" )
{
        nd_mem                     tmem;
        task_ctx                   ctx{ tmem };
        de_mem                     mem;
        kept_q                     qa{ mem }, qb{ mem };
        std::vector< std::string > log;
        fwd_pump_t                 p{ ctx, qa, fwd_handler{ &qb, &log } };
        mem.limit = 2;
        p.start();
        ctx.core.run_n( 4 );

        CHECK( qa.try_push( 1 ) );
        CHECK( qa.try_push( 2 ) );
        ctx.core.run_n( 32 );
        CHECK( log == std::vector< std::string >{ "fwd-start:1" } );
        CHECK( mem.live == 2 );
        CHECK( !ctx.core.run_once() );

        // Only the other queue's own service retries its parked producer.
        mem.limit = 4;
        CHECK( qb.try_push( 0 ) );
        ctx.core.run_n( 32 );
        CHECK(
            log == std::vector< std::string >{
                       "fwd-start:1", "fwd-done:1", "fwd-start:2", "fwd-done:2" } );
}

namespace
{
        /// Only a parked `push()` waits for an item to leave.
        struct sv_push_cfg : queue_default_cfg< de_mem >
        {
                static constexpr async_queue_api push_api = async_queue_api::parking;
        };

        using sv_push_q = async_queue< sv_push_cfg, int >;

        /// As `sv_push_cfg`, with `pop()`.
        struct sv_push_pop_cfg : sv_push_cfg
        {
                static constexpr async_queue_api pop_api = async_queue_api::parking;
        };

        using sv_push_pop_q = async_queue< sv_push_pop_cfg, int >;

        /// Closeable, with nothing asynchronous: only `close()` waits for an item to leave.
        struct sv_close_cfg : queue_default_cfg< de_mem >
        {
                static constexpr bool is_closeable = true;
        };

        using sv_close_q = async_queue< sv_close_cfg, int >;

        /// As `sv_close_cfg`, for a queue that a pump drains.
        struct sv_close_pump_cfg : sv_close_cfg
        {
                static constexpr async_queue_api pop_api = async_queue_api::parking;
        };

        using sv_close_pump_q = async_queue< sv_close_pump_cfg, int >;

        using sv_close_pump_t = event_pump<
            pump_default_cfg< task_ctx, task< void > >,
            sv_close_pump_q,
            kept_handler& >;
}  // namespace

TEST_CASE( "async_queue - an item that leaves serves the queue where a producer or close() waits" )
{
        static_assert( !async_queue< minimal_cfg, int >::_traits::serves_takes );
        static_assert( !async_queue< pop_only_cfg, int >::_traits::serves_takes );
        static_assert( !async_queue< cancellable_no_close_cfg, int >::_traits::serves_takes );
        static_assert( sv_push_q::_traits::serves_takes );
        static_assert( sv_close_q::_traits::serves_takes );
        static_assert( sv_close_pump_q::_traits::serves_takes );
        static_assert( q_t::_traits::serves_takes );
}

TEST_CASE( "async_queue - try_pop() admits a producer parked on a queue that cannot close" )
{
        static_assert( !_has_close< sv_push_q > && !_has_pop< sv_push_q > );

        de_mem    mem;
        sv_push_q q{ mem };
        int       pushed = 0;
        mem.limit        = 1;

        CHECK( q.try_push( 1 ) );
        auto op = q.push( 2 ).connect( de_push_recv{ &pushed } );
        op.start();
        CHECK( pushed == 0 );
        CHECK( q.size() == 1 );

        auto a = q.try_pop();
        REQUIRE( a );
        CHECK( a.get< int >() == 1 );
        CHECK( pushed == 1 );
        CHECK( q.size() == 1 );

        auto b = q.try_pop();
        REQUIRE( b );
        CHECK( b.get< int >() == 2 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_queue - pop() admits a producer parked on a queue that cannot close" )
{
        static_assert( !_has_close< sv_push_pop_q > && _has_pop< sv_push_pop_q > );

        de_mem                     mem;
        sv_push_pop_q              q{ mem };
        std::vector< std::string > log;
        int                        pushed = 0;
        mem.limit                         = 1;

        CHECK( q.try_push( 1 ) );
        auto push_op = q.push( 2 ).connect( de_push_recv{ &pushed } );
        push_op.start();
        CHECK( pushed == 0 );

        auto pop_op = q.pop().connect( de_pop_recv{ &log } );
        pop_op.start();
        CHECK( log == std::vector< std::string >{ "int:1" } );
        CHECK( pushed == 1 );
        CHECK( q.size() == 1 );

        auto b = q.try_pop();
        REQUIRE( b );
        CHECK( b.get< int >() == 2 );
        CHECK( mem.live == 0 );
}

TEST_CASE( "async_queue - the last try_pop() completes a close() of a queue with no senders" )
{
        static_assert( !_has_pop< sv_close_q > && !_has_push< sv_close_q > );

        de_mem                     mem;
        sv_close_q                 q{ mem };
        std::vector< std::string > log;

        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( 2 ) );
        auto close_op = q.close().connect( sig_recv{ &log, "c" } );
        close_op.start();
        CHECK( log.empty() );

        CHECK( q.try_pop() );
        CHECK( log.empty() );

        CHECK( q.try_pop() );
        CHECK( log == std::vector< std::string >{ "c:value" } );
        CHECK( !q.try_push( 3 ) );
}

TEST_CASE( "event_pump - taking the last queued item completes a pending close()" )
{
        nd_mem                           tmem;
        task_ctx                         ctx{ tmem };
        de_mem                           mem;
        sv_close_pump_q                  q{ mem };
        ll_source< unit, set_value_t() > gate;
        std::vector< std::string >       log, close_log;
        kept_handler                     h{ &gate, &log };
        sv_close_pump_t                  p{ ctx, q, h };

        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( 2 ) );
        auto close_op = q.close().connect( sig_recv{ &close_log, "c" } );
        close_op.start();
        p.start();

        // The pump takes the first item as it parks; the second is still queued.
        CHECK( ctx.core.run_once() );
        CHECK( q.size() == 1 );
        CHECK( close_log.empty() );

        // Its handler starts and waits at the gate.
        CHECK( ctx.core.run_once() );
        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< std::string >{ "start:1" } );
        CHECK( !ctx.core.run_once() );

        // The handler finishes, and the pump is scheduled.
        open_gate( gate );
        CHECK( ctx.core.run_once() );
        CHECK( log == std::vector< std::string >{ "start:1", "done:1" } );
        CHECK( close_log.empty() );

        // The pump releases the first item and takes the last one as it parks again.
        CHECK( ctx.core.run_once() );
        CHECK( q.empty() );
        CHECK( close_log == std::vector< std::string >{ "c:value" } );
        CHECK( mem.live == 1 );
        CHECK( log.size() == 2 );

        CHECK( ctx.core.run_once() );
        CHECK( ctx.core.run_once() );
        CHECK( log.back() == "start:2" );
        open_gate( gate );
        CHECK( ctx.core.run_once() );
        CHECK( ctx.core.run_once() );
        CHECK( log.back() == "done:2" );
        CHECK( mem.live == 0 );
        CHECK( !ctx.core.run_once() );
}

namespace
{
        /// `Mem` that records the address of each live block, oldest first.
        template < typename Mem >
        struct spied_ring : Mem
        {
                using Mem::Mem;

                std::vector< std::size_t > live;

                void* allocate( std::size_t bytes, std::size_t align )
                {
                        void* p = Mem::allocate( bytes, align );
                        if ( p )
                                live.push_back( reinterpret_cast< std::uintptr_t >( p ) );
                        return p;
                }

                void deallocate( void* p, std::size_t bytes, std::size_t align )
                {
                        live.erase( live.begin() );
                        Mem::deallocate( p, bytes, align );
                }
        };

        using spied_fifo = spied_ring< fifo_buffer_memory< uint16_t > >;
        using spied_circ = spied_ring< circular_buffer_memory< uint16_t > >;

        struct words
        {
                uint32_t w[5] = {};
        };
        struct pair_of_words
        {
                uint64_t w[2] = {};
        };
        struct alignas( 32 ) wide
        {
                uint8_t b[40] = {};
        };

        template < typename Mem, typename... Ts >
        using sized_q = async_queue< queue_default_cfg< Mem >, Ts... >;

        /// Pushes a value of the element type at index `i`.
        template < typename CFG, typename... Ts >
        bool push_at( async_queue< CFG, Ts... >& q, std::size_t i )
        {
                bool        ok = false;
                std::size_t at = 0;
                ( ( at++ == i ? void( ok = q.try_push( Ts{} ) ) : void() ), ... );
                return ok;
        }

        /// Bytes for `Ns` elements of each type of the queue.
        template < std::size_t... Ns, typename CFG, typename... Ts >
        constexpr std::size_t sum_of( async_queue< CFG, Ts... > const* )
        {
                return ( (Ns * async_queue< CFG, Ts... >::template node_size< Ts >) +... );
        }

        /// Reaches every state that pushes and pops lead to while at most `Ns` elements of each
        /// type are queued, in a buffer of `Size` bytes that starts `skew` bytes behind an aligned
        /// address. True when no push failed.
        template < typename Q, std::size_t Size, std::size_t... Ns >
        bool always_fits( std::size_t skew )
        {
                static constexpr std::size_t types       = sizeof...( Ns );
                static constexpr std::size_t pop         = types;
                static constexpr std::size_t room[types] = { Ns... };

                alignas( 64 ) uint8_t raw[Size + 64];

                std::set< std::vector< std::size_t > >   seen;
                std::deque< std::vector< std::size_t > > todo{ {} };
                while ( !todo.empty() ) {
                        auto const path = std::move( todo.front() );
                        todo.pop_front();
                        for ( std::size_t op = 0; op <= types; ++op ) {
                                typename Q::mem_type mem{
                                    std::span< uint8_t, Size >{ raw + skew, Size } };
                                Q                         q{ mem };
                                std::deque< std::size_t > queued;
                                auto const                run = [&]( std::size_t o ) {
                                        if ( o == pop ) {
                                                queued.pop_front();
                                                return bool( q.try_pop() );
                                        }
                                        queued.push_back( o );
                                        return push_at( q, o );
                                };
                                for ( std::size_t o : path )
                                        std::ignore = run( o );
                                if ( op == pop ? queued.empty() :
                                                 std::ranges::count( queued, op ) ==
                                                     std::ptrdiff_t( room[op] ) )
                                        continue;
                                if ( !run( op ) )
                                        return false;
                                // Together with the live blocks, the free bytes decide where the
                                // next one goes.
                                auto state = mem.live;
                                state.push_back( mem.used_bytes() );
                                state.insert( state.end(), queued.begin(), queued.end() );
                                if ( !seen.insert( state ).second )
                                        continue;
                                auto next = path;
                                next.push_back( op );
                                todo.push_back( std::move( next ) );
                        }
                }
                return true;
        }

        /// `always_fits` in a buffer as `node_size` asks for: the sum and `max_node_size`.
        template < typename Q, std::size_t... Ns >
        bool fits_by_rule( std::size_t skew )
        {
                constexpr std::size_t sum = sum_of< Ns... >( static_cast< Q* >( nullptr ) );
                return always_fits< Q, sum + Q::max_node_size, Ns... >( skew );
        }

        /// Ring that puts 10 bytes in front of each block.
        struct own_ring_mem : nd_mem
        {
                static constexpr std::size_t block_overhead = 10;
        };

        template < typename Q, typename T >
        concept has_node_size = requires { Q::template node_size< T >; };

        template < typename Mem >
        struct sized_derived_cfg : queue_default_cfg< Mem >
        {
                static constexpr bool trivially_copyable_only = false;
                static constexpr bool derived_elements        = true;
        };

        struct shape_base
        {
        };
        struct small_shape : shape_base
        {
                uint8_t v = 0;
        };
        struct large_shape : shape_base
        {
                uint32_t v[7] = {};
        };
        using shape_q =
            async_queue< sized_derived_cfg< fifo_buffer_memory< uint16_t > >, shape_base >;
}  // namespace

TEST_CASE_TEMPLATE(
    "async_queue - the sum of node_size and max_node_size always fit",
    Mem,
    spied_fifo,
    spied_circ )
{
        for ( std::size_t skew : { 0, 1, 7, 8, 31 } ) {
                CAPTURE( skew );
                CHECK( fits_by_rule< sized_q< Mem, uint8_t >, 1 >( skew ) );
                CHECK( fits_by_rule< sized_q< Mem, uint8_t >, 3 >( skew ) );
                CHECK( fits_by_rule< sized_q< Mem, wide >, 3 >( skew ) );
                CHECK( fits_by_rule< sized_q< Mem, uint8_t, words >, 1, 1 >( skew ) );
                CHECK( fits_by_rule< sized_q< Mem, uint8_t, words >, 3, 1 >( skew ) );
                CHECK( fits_by_rule< sized_q< Mem, uint8_t, words >, 1, 3 >( skew ) );
                CHECK( fits_by_rule< sized_q< Mem, uint8_t, pair_of_words >, 4, 2 >( skew ) );
                CHECK( fits_by_rule< sized_q< Mem, uint8_t, wide >, 2, 2 >( skew ) );
                CHECK( fits_by_rule< sized_q< Mem, uint8_t, words, wide >, 1, 2, 1 >( skew ) );
        }
}

TEST_CASE_TEMPLATE( "async_queue - node_size is no more than needed", Mem, spied_fifo, spied_circ )
{
        // One type in an aligned buffer leaves no end unused.
        using one = sized_q< Mem, uint8_t >;
        CHECK( always_fits< one, 3 * one::template node_size< uint8_t >, 3 >( 0 ) );
        CHECK( !always_fits< one, 3 * one::template node_size< uint8_t > - 1, 3 >( 0 ) );

        // Two types need more than the sum.
        using two                 = sized_q< Mem, uint8_t, words >;
        constexpr std::size_t sum = sum_of< 1, 3 >( static_cast< two* >( nullptr ) );
        CHECK( !always_fits< two, sum, 1, 3 >( 0 ) );
}

TEST_CASE( "async_queue - node_size counts the overhead and the alignment" )
{
        constexpr std::size_t node = sizeof( _queue_node_of< uint8_t > );
        constexpr std::size_t unit = alignof( _queue_node );

        using fifo = sized_q< fifo_buffer_memory< uint16_t >, uint8_t, wide >;
        using circ = sized_q< circular_buffer_memory< uint16_t >, uint8_t >;
        static_assert( fifo::node_size< uint8_t > == node );
        static_assert( fifo::node_size< wide > == sizeof( _queue_node_of< wide > ) + 32 - unit );
        static_assert( fifo::max_node_size == fifo::node_size< wide > );
        static_assert( circ::node_size< uint8_t > == node + _round_up( 4, unit ) );

        // A memory resource of the user states its own overhead.
        using own = sized_q< own_ring_mem, uint8_t >;
        static_assert( own::node_size< uint8_t > == node + _round_up( 10, unit ) );

        // Exists for the types that can be pushed, derived ones included.
        static_assert(
            shape_q::node_size< large_shape > == sizeof( _queue_node_of< large_shape > ) );
        static_assert( has_node_size< shape_q, small_shape > );
        static_assert( !has_node_size< shape_q, words > );
        static_assert( !has_node_size< circ, words > );
}

TEST_CASE( "event_pump - the event being handled needs room in the buffer, too" )
{
        using queue = async_queue< queue_default_cfg< fifo_buffer_memory< uint16_t > >, int >;
        using pump = event_pump< pump_default_cfg< task_ctx, task< void > >, queue, plain_handler >;

        nd_mem                         tmem;
        task_ctx                       ctx{ tmem };
        alignas( 8 ) uint8_t           buffer[3 * queue::node_size< int >];
        fifo_buffer_memory< uint16_t > mem{ buffer };
        queue                          q{ mem };
        std::vector< std::string >     log;
        pump                           p{ ctx, q, plain_handler{ &log } };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks

        CHECK( q.try_push( 0 ) );
        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( 2 ) );
        for ( int i = 3; i < 20; ++i ) {
                CHECK( ctx.core.run_once() );  // pump: starts the handler, keeping the event
                CHECK( q.size() == 2 );
                CHECK( !q.try_push( i ) );
                CHECK( ctx.core.run_once() );  // handler
                CHECK( !q.try_push( i ) );
                CHECK( ctx.core.run_once() );  // pump: releases the event, takes the next
                CHECK( q.try_push( i ) );
        }
        CHECK( log.size() == 17 );
}

namespace
{
        /// Base of handlers whose coroutine fails, or waits for a stop with `wait`.
        struct doomed_handler
        {
                std::vector< std::string >* log;
                bool                        wait = false;
                void const*                 at   = nullptr;
        };

        task< void > handle( task_ctx& ctx, doomed_handler& h, auto& ev )
        {
                h.at = &ev;
                h.log->push_back( "handle" );
                while ( h.wait )
                        co_await ecor::suspend;
                std::ignore = ctx;
                co_yield with_error( task_error::task_unfinished );
        }

        /// Hooks that take the event for a string and leave it out for any other type.
        struct mixed_hooks : doomed_handler
        {
                void on_error( task_error )
                {
                        log->push_back( "error" );
                }
                void on_error( task_error, std::string& ev )
                {
                        CHECK( at == &ev );
                        log->push_back( "error:" + ev );
                }
                void on_stopped()
                {
                        log->push_back( "stopped" );
                }
                void on_stopped( std::string& ev )
                {
                        CHECK( at == &ev );
                        log->push_back( "stopped:" + ev );
                }
        };

        /// A hook for one event type only.
        struct string_hook : doomed_handler
        {
                void on_error( task_error, std::string& ev )
                {
                        log->push_back( "error:" + ev );
                }
        };

        struct stopped_hook : doomed_handler
        {
                void on_stopped( std::string& ev )
                {
                        log->push_back( "stopped:" + ev );
                }
        };

        using task_pump_cfg = pump_default_cfg< task_ctx, task< void > >;
}  // namespace

TEST_CASE( "event_pump - on_error() gets the event, which lives until the pump's next step" )
{
        nd_mem                     mem, qmem;
        task_ctx                   ctx{ mem };
        q_t                        q{ qmem };
        std::vector< std::string > log;
        mixed_hooks                h{ { &log } };

        event_pump< task_pump_cfg, q_t, mixed_hooks& > p{ ctx, q, h };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks

        CHECK( q.try_push( std::string{ "a" } ) );
        CHECK( ctx.core.run_once() );  // pump: starts the handler
        CHECK( log.empty() );
        CHECK( ctx.core.run_once() );  // handler: fails
        CHECK( log == std::vector< std::string >{ "handle", "error:a" } );
        CHECK( qmem.live == 1 );
        CHECK( ctx.core.run_once() );  // pump: releases the event
        CHECK( qmem.live == 0 );

        // An event type without a form of its own gets the plain one.
        log.clear();
        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 3 );
        CHECK( log == std::vector< std::string >{ "handle", "error" } );
        CHECK( !ctx.core.run_once() );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - on_stopped() gets the event" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log, slog;
        mixed_hooks                h{ { &log, true } };

        event_pump< pump_cfg, q_t, mixed_hooks& > p{ ctx, q, h };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks

        std::vector< std::string > expected;
        SUBCASE( "a type with a form of its own" )
        {
                CHECK( q.try_push( std::string{ "a" } ) );
                expected = { "handle", "stopped:a" };
        }
        SUBCASE( "a type without" )
        {
                CHECK( q.try_push( 1 ) );
                expected = { "handle", "stopped" };
        }
        ctx.core.run_n( 3 );  // pump: starts the handler, which suspends
        CHECK( log == std::vector< std::string >{ "handle" } );

        auto st = p.stop().connect( sig_recv{ &slog, "stop" } );
        st.start();
        ctx.core.run_n( 4 );
        CHECK( log == expected );
        CHECK( slog == std::vector< std::string >{ "stop:value" } );
        CHECK( mem.live == 0 );
}

TEST_CASE( "event_pump - on_stopped() with the event may be the only hook" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log, slog;

        event_pump< pump_cfg, q_t, stopped_hook > p{ ctx, q, stopped_hook{ { &log, true } } };
        p.start();
        CHECK( q.try_push( std::string{ "a" } ) );
        ctx.core.run_n( 4 );
        auto st = p.stop().connect( sig_recv{ &slog, "stop" } );
        st.start();
        ctx.core.run_n( 4 );
        CHECK( log == std::vector< std::string >{ "handle", "stopped:a" } );
        CHECK( slog == std::vector< std::string >{ "stop:value" } );
}

namespace
{
        enum hook_form : unsigned
        {
                member_plain = 1,
                member_event = 2,
                free_plain   = 4,
                free_event   = 8,
        };

        /// Has the forms of `on_error` in `E` and those of `on_stopped` in `S`; the ones with the
        /// event are for a string only.
        template < unsigned E, unsigned S >
        struct chosen_hooks : doomed_handler
        {
                void on_error( task_error )
                        requires( ( E & member_plain ) != 0 )
                {
                        log->push_back( "member" );
                }
                void on_error( task_error, std::string& ev )
                        requires( ( E & member_event ) != 0 )
                {
                        log->push_back( "member:" + ev );
                }
                void on_stopped()
                        requires( ( S & member_plain ) != 0 )
                {
                        log->push_back( "member" );
                }
                void on_stopped( std::string& ev )
                        requires( ( S & member_event ) != 0 )
                {
                        log->push_back( "member:" + ev );
                }
        };

        template < unsigned E, unsigned S >
                requires( ( E & free_plain ) != 0 )
        void on_error( chosen_hooks< E, S >& h, task_error )
        {
                h.log->push_back( "free" );
        }
        template < unsigned E, unsigned S >
                requires( ( E & free_event ) != 0 )
        void on_error( chosen_hooks< E, S >& h, task_error, std::string& ev )
        {
                h.log->push_back( "free:" + ev );
        }
        template < unsigned E, unsigned S >
                requires( ( S & free_plain ) != 0 )
        void on_stopped( chosen_hooks< E, S >& h )
        {
                h.log->push_back( "free" );
        }
        template < unsigned E, unsigned S >
                requires( ( S & free_event ) != 0 )
        void on_stopped( chosen_hooks< E, S >& h, std::string& ev )
        {
                h.log->push_back( "free:" + ev );
        }

        /// What a pump logs for the event `ev`, whose handler fails or, with `stop`, is stopped.
        template < typename Handler, typename Event >
        std::vector< std::string > logged_hooks( Event ev, bool stop )
        {
                nd_mem                     mem;
                task_ctx                   ctx{ mem };
                q_t                        q{ mem };
                std::vector< std::string > log, slog;

                event_pump< pump_cfg, q_t, Handler > p{ ctx, q, Handler{ { &log, stop } } };
                p.start();
                CHECK( q.try_push( std::move( ev ) ) );
                ctx.core.run_n( 8 );
                auto st = p.stop().connect( sig_recv{ &slog, "stop" } );
                st.start();
                ctx.core.run_n( 8 );
                CHECK( slog == std::vector< std::string >{ "stop:value" } );
                CHECK( mem.live == 0 );
                return log;
        }

        /// Checks a handler whose only hook has the forms in `Forms`.
        template < unsigned Forms >
        void check_hook_choice()
        {
                CAPTURE( Forms );
                std::vector< std::string > for_int{ "handle" };
                if ( Forms & member_plain )
                        for_int.push_back( "member" );
                else if ( Forms & free_plain )
                        for_int.push_back( "free" );

                std::vector< std::string > for_string{ "handle" };
                if ( Forms & member_event )
                        for_string.push_back( "member:a" );
                else if ( Forms & free_event )
                        for_string.push_back( "free:a" );
                else
                        for_string = for_int;

                std::string const a = "a";
                CHECK( logged_hooks< chosen_hooks< Forms, 0 > >( 1, false ) == for_int );
                CHECK( logged_hooks< chosen_hooks< Forms, 0 > >( a, false ) == for_string );
                CHECK( logged_hooks< chosen_hooks< 0, Forms > >( 1, true ) == for_int );
                CHECK( logged_hooks< chosen_hooks< 0, Forms > >( a, true ) == for_string );
        }
}  // namespace

TEST_CASE( "event_pump - a hook with the event comes first, then a member before a free function" )
{
        []< unsigned... Forms >( std::integer_sequence< unsigned, Forms... > ) {
                ( check_hook_choice< Forms >(), ... );
        }( std::make_integer_sequence< unsigned, 16 >{} );
}

TEST_CASE( "event_pump - a hook for one event type is not called for another" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ mem };
        std::vector< std::string > log;

        event_pump< task_pump_cfg, q_t, string_hook > p{ ctx, q, string_hook{ { &log } } };
        p.start();
        CHECK( q.try_push( 1 ) );
        CHECK( q.try_push( std::string{ "b" } ) );
        ctx.core.run_n( 16 );
        CHECK( log == std::vector< std::string >{ "handle", "handle", "error:b" } );
        CHECK( mem.live == 0 );
}

namespace
{
        /// Completes with an error the receiver may only read.
        struct const_error_sender
        {
                using sender_concept = sender_t;
                using completion_signatures =
                    ecor::completion_signatures< set_value_t(), set_error_t( task_error const& ) >;

                template < receiver R >
                struct op
                {
                        using operation_state_concept = operation_state_t;

                        R recv;

                        void start()
                        {
                                static constexpr task_error err = task_error::task_unfinished;
                                recv.set_error( err );
                        }
                };

                template < receiver R >
                op< R > connect( R r ) const
                {
                        return { std::move( r ) };
                }
        };

        /// Hooks of which the one with the event accepts only a const error.
        struct const_error_hooks
        {
                std::vector< std::string >* log;

                void on_error( task_error const&, int& ev )
                {
                        log->push_back( "error:" + std::to_string( ev ) );
                }
                void on_error( task_error&, int& ) = delete;
                void on_error( task_error const& )
                {
                        log->push_back( "error" );
                }
        };

        const_error_sender handle( task_ctx&, const_error_hooks&, int& )
        {
                return {};
        }
}  // namespace

TEST_CASE( "event_pump - a hook that takes the event may require a const error" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        hook_q                     q{ mem };
        std::vector< std::string > log;

        event_pump< pump_default_cfg< task_ctx, const_error_sender >, hook_q, const_error_hooks > p{
            ctx, q, const_error_hooks{ &log } };
        p.start();
        CHECK( q.try_push( 1 ) );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "error:1" } );
        CHECK( mem.live == 0 );
}

namespace
{
        /// Task memory that refuses beyond `limit` live blocks.
        struct limited_mem : nd_mem
        {
                int limit = 0;

                void* allocate( std::size_t bytes, std::size_t align )
                {
                        return live == limit ? nullptr : nd_mem::allocate( bytes, align );
                }
        };

        /// Pushes an event again when its coroutine got no memory, and then grants some.
        struct retrying_handler
        {
                std::vector< std::string >* log;
                q_t*                        q;
                limited_mem*                mem;

                void on_error( task_error err, std::string& ev )
                {
                        CHECK( err == task_error::task_allocation_failure );
                        log->push_back( "retry:" + ev );
                        mem->limit = 1;
                        CHECK( q->try_push( std::move( ev ) ) );
                }
        };

        task< void > handle( task_ctx& ctx, retrying_handler&, int& )
        {
                std::ignore = ctx;
                co_return;
        }

        task< void > handle( task_ctx& ctx, retrying_handler& h, std::string& ev )
        {
                h.log->push_back( "done:" + ev );
                std::ignore = ctx;
                co_return;
        }
}  // namespace

TEST_CASE( "event_pump - on_error() can push an event again whose coroutine got no memory" )
{
        nd_mem                     qmem;
        limited_mem                mem;
        task_ctx                   ctx{ mem };
        q_t                        q{ qmem };
        std::vector< std::string > log;

        event_pump< task_pump_cfg, q_t, retrying_handler > p{
            ctx, q, retrying_handler{ &log, &q, &mem } };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks

        CHECK( q.try_push( std::string{ "a" } ) );
        CHECK( ctx.core.run_once() );  // pump: starts the handler, which fails at once
        CHECK( log == std::vector< std::string >{ "retry:a" } );
        CHECK( q.size() == 1 );
        CHECK( ctx.core.run_once() );  // pump: releases the event, takes the next
        CHECK( ctx.core.run_once() );  // pump: starts the handler
        CHECK( ctx.core.run_once() );  // handler
        CHECK( log == std::vector< std::string >{ "retry:a", "done:a" } );
        CHECK( ctx.core.run_once() );  // pump: releases the event
        CHECK( qmem.live == 0 );
        CHECK( mem.live == 0 );
}

namespace
{
        /// Leaves a mark in a call's object when its handler fails.
        struct call_hooks : doomed_handler
        {
                void on_error( task_error, req& ev )
                {
                        CHECK( at == &ev );
                        ev.reply = -1;
                        log->push_back( "hook" );
                }
        };
}  // namespace

TEST_CASE( "event_pump - on_error() gets a call's own object before the caller its error" )
{
        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        call_q                     q{ mem };
        std::vector< std::string > log;

        event_pump< task_pump_cfg, call_q, call_hooks > p{ ctx, q, call_hooks{ { &log } } };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks

        req  r{ .id = 5 };
        auto op = q.push_and_wait( r ).connect( call_recv{ &log, "c" } );
        op.start();
        CHECK( ctx.core.run_once() );  // pump: starts the handler
        CHECK( ctx.core.run_once() );  // handler: fails
        CHECK( log == std::vector< std::string >{ "handle", "hook", "c:error" } );
        CHECK( r.reply == -1 );
        CHECK( ctx.core.run_once() );  // pump: parks again
        CHECK( mem.live == 0 );
}

namespace
{
        struct derived_hooks : doomed_handler
        {
                void on_error( task_error, de_base& ev )
                {
                        CHECK( at == &ev );
                        log->push_back( "error:" + std::to_string( ev.id() ) );
                }
        };
}  // namespace

TEST_CASE( "event_pump - on_error() gets an event of a derived type as its base" )
{
        using queue = async_queue< de_cfg, de_base >;

        nd_mem                     mem;
        de_mem                     qmem;
        task_ctx                   ctx{ mem };
        queue                      q{ qmem };
        std::vector< std::string > log;
        int                        destroyed = 0;

        event_pump< task_pump_cfg, queue, derived_hooks > p{ ctx, q, derived_hooks{ { &log } } };
        p.start();
        CHECK( ctx.core.run_once() );  // pump: parks

        CHECK( q.try_push( de_derived{ &destroyed, 1, 2 } ) );
        CHECK( ctx.core.run_once() );  // pump: starts the handler
        CHECK( ctx.core.run_once() );  // handler: fails
        CHECK( log == std::vector< std::string >{ "handle", "error:1" } );
        CHECK( destroyed == 0 );
        CHECK( ctx.core.run_once() );  // pump: releases the event
        CHECK( destroyed == 1 );
        CHECK( qmem.live == 0 );
}

namespace
{
        /// Takes its event over and then fails.
        struct taking_handler
        {
                std::vector< std::string >* log;

                void on_error( task_error, std::unique_ptr< int >& ev )
                {
                        log->push_back( ev ? "there" : "moved" );
                }
        };

        task< void > handle( task_ctx& ctx, taking_handler&, std::unique_ptr< int >& ev )
        {
                auto taken  = std::move( ev );
                std::ignore = ctx;
                co_yield with_error( task_error::task_unfinished );
        }
}  // namespace

TEST_CASE( "event_pump - on_error() may get an event its handler has moved from" )
{
        using queue = async_queue< nd_cfg, std::unique_ptr< int > >;

        nd_mem                     mem;
        task_ctx                   ctx{ mem };
        queue                      q{ mem };
        std::vector< std::string > log;

        event_pump< task_pump_cfg, queue, taking_handler > p{ ctx, q, taking_handler{ &log } };
        p.start();
        CHECK( q.try_push( std::make_unique< int >( 1 ) ) );
        ctx.core.run_n( 8 );
        CHECK( log == std::vector< std::string >{ "moved" } );
        CHECK( mem.live == 0 );
}

namespace
{
        /// Completes at once and calls `*on_destroy` when its operation state is destroyed.
        struct hook_sender
        {
                using sender_concept        = sender_t;
                using completion_signatures = ecor::completion_signatures< set_value_t() >;

                std::function< void() >* on_destroy;

                template < typename R >
                struct op
                {
                        using operation_state_concept = operation_state_t;

                        op( std::function< void() >* f, R recv )
                          : on_destroy( f )
                          , r( std::move( recv ) )
                        {
                        }

                        op( op&& ) = delete;

                        ~op()
                        {
                                ( *on_destroy )();
                        }

                        void start() noexcept
                        {
                                r.set_value();
                        }

                        std::function< void() >* on_destroy;
                        R                        r;
                };

                template < typename R >
                op< R > connect( R r ) const
                {
                        return { on_destroy, std::move( r ) };
                }
        };

        struct hook_handler
        {
                std::function< void() > on_destroy;
        };

        hook_sender handle( task_ctx& /*ctx*/, hook_handler& h, int& /*ev*/ )
        {
                return { &h.on_destroy };
        }

        struct hook_queue_cfg : queue_default_cfg< de_mem >
        {
                using push_and_wait_signatures = completion_signatures< set_value_t() >;
        };

        using hook_queue = async_queue< hook_queue_cfg, int >;

        struct hook_pump_cfg : pump_default_cfg< task_ctx, hook_sender >
        {
                static constexpr bool is_stoppable = true;
        };

        using hook_pump_t = event_pump< hook_pump_cfg, hook_queue, hook_handler& >;
}  // namespace

TEST_CASE( "event_pump - is not idle while a handler's operation state is destroyed" )
{
        nd_mem                     tmem;
        task_ctx                   ctx{ tmem };
        de_mem                     mem;
        hook_queue                 q{ mem };
        std::string                out;
        std::vector< std::string > log;
        op_slot                    slot;
        int                        destroyed = 0;
        hook_handler               h;
        hook_pump_t                p{ ctx, q, h };

        h.on_destroy = [&] {
                ++destroyed;
                CHECK( !p.idle() );
                slot.emplace_from( [&] {
                            return p.stop().connect( self_destroying_recv{ &log, &slot } );
                    } )
                    .start();
                ctx.core.run_n( 8 );
                CHECK( log.empty() );
        };
        p.start();
        ctx.core.run_n( 4 );

        int  ev = 1;
        auto op = q.push_and_wait( ev ).connect( de_call_recv{ &out } );

        SUBCASE( "call" )
        {
                op.start();
                ctx.core.run_n( 8 );
                CHECK( out == "value" );
        }
        SUBCASE( "item" )
        {
                CHECK( q.try_push( 1 ) );
                ctx.core.run_n( 8 );
        }
        CHECK( destroyed == 1 );
        CHECK( p.idle() );
        CHECK( log == std::vector< std::string >{ "value" } );
        CHECK( slot.untouched() );
        CHECK( mem.live == 0 );
}

namespace
{
        /// Calls `*on_destroy` when it is destroyed, unless it was moved from.
        struct hook_event
        {
                explicit hook_event( std::function< void() >* f )
                  : on_destroy( f )
                {
                }

                hook_event( hook_event&& other ) noexcept
                  : on_destroy( std::exchange( other.on_destroy, nullptr ) )
                {
                }

                ~hook_event()
                {
                        if ( on_destroy )
                                ( *on_destroy )();
                }

                std::function< void() >* on_destroy;
        };

        hook_sender handle( task_ctx& /*ctx*/, hook_handler& h, hook_event& /*ev*/ )
        {
                return { &h.on_destroy };
        }

        struct hook_event_queue_cfg : queue_default_cfg< de_mem >
        {
                static constexpr bool trivially_copyable_only = false;
        };

        using hook_event_queue = async_queue< hook_event_queue_cfg, hook_event >;
        using hook_event_pump  = event_pump< hook_pump_cfg, hook_event_queue, hook_handler& >;
}  // namespace

TEST_CASE( "event_pump - finish() from a destructor that the end of a handler runs" )
{
        std::function< void() >  nothing = [] {};
        std::function< void() >  finish;
        std::function< void() >* on_event_destroy = &nothing;
        nd_mem                   tmem;
        task_ctx                 ctx{ tmem };
        de_mem                   mem;
        hook_event_queue         q{ mem };
        int                      handled = 0;
        hook_handler             h;
        hook_event_pump          p{ ctx, q, h };

        finish = [&] {
                CHECK( !p.idle() );
                p.finish();
        };

        SUBCASE( "the handler's operation state" )
        {
                h.on_destroy = [&] {
                        ++handled;
                        p.finish();
                };
        }
        SUBCASE( "the event" )
        {
                h.on_destroy = [&] {
                        ++handled;
                };
                on_event_destroy = &finish;
        }
        p.start();
        ctx.core.run_n( 4 );
        CHECK( q.try_push( hook_event{ on_event_destroy } ) );
        ctx.core.run_n( 8 );
        CHECK( handled == 1 );
        CHECK( p.idle() );

        CHECK( q.try_push( hook_event{ &nothing } ) );
        ctx.core.run_n( 8 );
        CHECK( handled == 1 );
        CHECK( q.size() == 1 );
        CHECK( p.idle() );
}

}  // namespace ecor
