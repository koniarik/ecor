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

#pragma once

#include <algorithm>
#include <atomic>
#include <bit>
#include <concepts>
#include <coroutine>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <iterator>
#include <limits>
#include <memory>
#include <new>
#include <optional>
#include <span>
#include <tuple>
#include <type_traits>
#include <utility>
#include <variant>
#include <zll.hpp>

#ifdef ECOR_DEFAULT_ASSERT

#include <cassert>
#define ECOR_ASSERT( expr ) assert( expr )

#else

#ifndef ECOR_ASSERT
#define ECOR_ASSERT( expr ) ( (void) sizeof( expr ) )  // NOLINT(bugprone-sizeof-expression)
#endif

#endif

/// Portable wrapper for the [[no_unique_address]] attribute. The MSVC ABI ignores the standard
/// form, so MSVC and Clang targeting that ABI use the vendor-specific [[msvc::no_unique_address]]
/// (MSVC since VS 2019 16.9 with /Zc:__cplusplus or /std:c++20). All other major compilers
/// honor the standard form.
#ifndef ECOR_NO_UNIQUE_ADDRESS
#ifdef _MSC_VER
#define ECOR_NO_UNIQUE_ADDRESS [[msvc::no_unique_address]]
#else
#define ECOR_NO_UNIQUE_ADDRESS [[no_unique_address]]
#endif
#endif

/// Portable wrapper for `__declspec( empty_bases )`: without it, the MSVC ABI gives every empty
/// base after the first its own byte. Expands to nothing elsewhere, where empty bases cost nothing.
#ifndef ECOR_EMPTY_BASES
#ifdef _MSC_VER
#define ECOR_EMPTY_BASES __declspec( empty_bases )
#else
#define ECOR_EMPTY_BASES
#endif
#endif

/// Portable force-inline hint. Expands to a vendor-specific attribute on Clang, GCC, and MSVC;
/// expands to nothing on other compilers (the function is still implicitly inline because it is
/// defined in a class body or marked `inline` by the user).
#ifndef ECOR_FORCE_INLINE
#if defined( __clang__ ) || defined( __GNUC__ )
#define ECOR_FORCE_INLINE __attribute__( ( always_inline ) ) inline
#elifdef _MSC_VER
#define ECOR_FORCE_INLINE __forceinline
#else
#define ECOR_FORCE_INLINE inline
#endif
#endif

/// Portable no-inline hint. Expands to a vendor-specific attribute on Clang, GCC, and MSVC, and
/// to nothing on other compilers.
#ifndef ECOR_NOINLINE
#if defined( __clang__ ) || defined( __GNUC__ )
#define ECOR_NOINLINE __attribute__( ( noinline ) )
#elifdef _MSC_VER
#define ECOR_NOINLINE __declspec( noinline )
#else
#define ECOR_NOINLINE
#endif
#endif

/// No-clone hint. Expands to GCC's `noclone` attribute, and to nothing on other compilers.
#ifndef ECOR_NOCLONE
#if defined( __GNUC__ ) && !defined( __clang__ )
#define ECOR_NOCLONE __attribute__( ( noclone ) )
#else
#define ECOR_NOCLONE
#endif
#endif

namespace ecor
{

/// The files of one program may differ in this.
#ifdef __cpp_exceptions
inline constexpr bool _has_exceptions = true;
#else
inline constexpr bool _has_exceptions = false;
#endif

template < typename T >
struct _tag
{
};

template < typename T, typename... Ts >
struct _contains_type;

template < typename T, typename U, typename... Ts >
        requires( std::same_as< T, U > )
struct _contains_type< T, U, Ts... >
{
        static constexpr bool value = true;
};

template < typename T, typename U, typename... Ts >
        requires( !std::same_as< T, U > )
struct _contains_type< T, U, Ts... > : _contains_type< T, Ts... >
{
};

template < typename T >
struct _contains_type< T >
{
        static constexpr bool value = false;
};

/// Position of `T` within `Ts...`, `sizeof...(Ts)` when `T` is not in the pack.
template < typename T, typename... Ts >
struct _type_index;

template < typename T >
struct _type_index< T >
{
        static constexpr std::size_t value = 0;
};

template < typename T, typename U, typename... Ts >
struct _type_index< T, U, Ts... >
{
        static constexpr std::size_t value =
            std::same_as< T, U > ? 0 : 1 + _type_index< T, Ts... >::value;
};

/// Position of the one class in `Ts...` that `U` is or derives from publicly, `sizeof...(Ts)`
/// when none or several are.
template < typename U, typename... Ts >
struct _base_index
{
        static constexpr std::size_t value = [] {
                constexpr bool is_base[] = { std::derived_from< U, Ts >..., false };
                std::size_t    found     = sizeof...( Ts );
                for ( std::size_t i = 0; i < sizeof...( Ts ); ++i ) {
                        if ( !is_base[i] )
                                continue;
                        if ( found != sizeof...( Ts ) )
                                return sizeof...( Ts );
                        found = i;
                }
                return found;
        }();
};

/// How many of `Us...` `T` is or derives from publicly.
template < typename T, typename... Us >
inline constexpr std::size_t _base_count =
    ( static_cast< std::size_t >( std::derived_from< T, Us > ) + ... + 0 );

/// No type in `Ts...` derives publicly from another of them.
template < typename... Ts >
concept _none_derived_from_another = ( ( _base_count< Ts, Ts... > <= 1 ) && ... );

/// Position of `U` in `Ts...`, or with `ByBase` of the one class in `Ts...` that a cv-unqualified
/// `U` is or derives from publicly; `sizeof...(Ts)` when there is none.
template < bool ByBase, typename U, typename... Ts >
inline constexpr std::size_t _match_index = [] {
        if constexpr ( _contains_type< U, Ts... >::value )
                return _type_index< U, Ts... >::value;
        else if constexpr ( ByBase && std::same_as< U, std::remove_cv_t< U > > )
                return _base_index< U, Ts... >::value;
        else
                return sizeof...( Ts );
}();

template < typename B, typename D >
consteval bool _base_at_start_impl() noexcept
{
        union storage
        {
                char none;
                D    d;
                constexpr storage() noexcept
                  : none()
                {
                }
                constexpr ~storage() noexcept
                {
                }
        } s;
        D* const d = std::addressof( s.d );
        B* const b = d;
        return static_cast< void const* >( b ) == static_cast< void const* >( d );
}

/// The `B` part of a `D` lies at the address of the `D`, for a public base `B` of a non-abstract
/// `D`; false for a virtual base. No `D` is constructed.
template < typename B, typename D >
concept _base_at_start =
    requires( B* b ) { static_cast< D* >( b ); } && _base_at_start_impl< B, D >();

/// True when no type occurs twice in `Ts...`.
template < typename... Ts >
struct _all_distinct : std::true_type
{
};

template < typename T, typename... Ts >
struct _all_distinct< T, Ts... >
{
        static constexpr bool value =
            !_contains_type< T, Ts... >::value && _all_distinct< Ts... >::value;
};

template < typename... Ts >
struct _type_list
{
        static constexpr std::size_t size = sizeof...( Ts );
};

template < std::size_t I, typename List >
struct _type_at;

template < typename T, typename... Ts >
struct _type_at< 0, _type_list< T, Ts... > >
{
        using type = T;
};

template < std::size_t I, typename T, typename... Ts >
        requires( I != 0 )
struct _type_at< I, _type_list< T, Ts... > > : _type_at< I - 1, _type_list< Ts... > >
{
};

/// The type at position `I` of a `_type_list`.
template < std::size_t I, typename List >
using _type_at_t = typename _type_at< I, List >::type;

template < typename... Lists >
struct _type_list_cat;

template <>
struct _type_list_cat<>
{
        using type = _type_list<>;
};

template < typename... Ts >
struct _type_list_cat< _type_list< Ts... > >
{
        using type = _type_list< Ts... >;
};

template < typename... Ts, typename... Us, typename... Lists >
struct _type_list_cat< _type_list< Ts... >, _type_list< Us... >, Lists... >
  : _type_list_cat< _type_list< Ts..., Us... >, Lists... >
{
};

/// One `_type_list` with the types of every list in `Lists`, in order.
template < typename... Lists >
using _type_list_cat_t = typename _type_list_cat< Lists... >::type;

template < template < class... > class L, typename Done, typename... Ts >
struct _unique_into_impl;

template < template < class... > class L, typename... Done >
struct _unique_into_impl< L, _type_list< Done... > >
{
        using type = L< Done... >;
};

template < template < class... > class L, typename... Done, typename T, typename... Ts >
        requires( _contains_type< T, Done... >::value )
struct _unique_into_impl< L, _type_list< Done... >, T, Ts... >
  : _unique_into_impl< L, _type_list< Done... >, Ts... >
{
};

template < template < class... > class L, typename... Done, typename T, typename... Ts >
        requires( !_contains_type< T, Done... >::value )
struct _unique_into_impl< L, _type_list< Done... >, T, Ts... >
  : _unique_into_impl< L, _type_list< Done..., T >, Ts... >
{
};

/// `L< Ts... >` with every type after its first occurrence left out.
template < template < class... > class L, typename... Ts >
using _unique_into_t = typename _unique_into_impl< L, _type_list<>, Ts... >::type;

template < typename F, typename Tuple, typename Is >
struct _apply_result;

template < typename F, typename Tuple, std::size_t... I >
struct _apply_result< F, Tuple, std::index_sequence< I... > >
{
        using type =
            std::invoke_result_t< F, decltype( std::get< I >( std::declval< Tuple >() ) )... >;
};

/// What `std::apply` returns for a callable `F` and a `Tuple`, whose elements get the value
/// category of the tuple.
template < typename F, typename Tuple >
using _apply_result_t = typename _apply_result<
    F,
    Tuple,
    std::make_index_sequence< std::tuple_size_v< std::remove_cvref_t< Tuple > > > >::type;

/// The smallest unsigned integer type that holds `Max`.
template < std::uint64_t Max >
using _uint_for_t = std::conditional_t<
    Max <= std::numeric_limits< std::uint8_t >::max(),
    std::uint8_t,
    std::conditional_t<
        Max <= std::numeric_limits< std::uint16_t >::max(),
        std::uint16_t,
        std::conditional_t<
            Max <= std::numeric_limits< std::uint32_t >::max(),
            std::uint32_t,
            std::uint64_t > > >;

/// Stand-in for a base or member of type `T` that a configuration leaves out: empty, a distinct
/// type per `T` so that several share one address, and constructible from any arguments, which it
/// drops.
template < typename T >
struct _absent
{
        constexpr explicit _absent( auto&&... /*args*/ ) noexcept
        {
        }
};

/// Holds the `T` that a call returns, built in place: `T` may be immovable, and whatever its
/// constructors accept, none of them is given the callable.
template < typename T >
struct _call_result
{
        template < typename F >
        explicit _call_result( F&& f )
          : value( f() )
        {
        }

        T value;
};

/// Generic node for type-erased linked lists: every node is of this one type and carries a
/// callback. A specific node inherits from it and passes the callback written for that node, which
/// is why the callback can always `static_cast` the `_fn_node&` it gets to the derived type.
struct _fn_node : zll::ll_base< _fn_node >
{
        using fn = void ( * )( _fn_node& );

        explicit _fn_node( fn f ) noexcept
          : _fn( f )
        {
        }

        ECOR_FORCE_INLINE void _call()
        {
                _fn( *this );
        }

protected:
        ~_fn_node() = default;

        fn _fn;
};

/// Typed view over a list of `Link` nodes that holds only `T`s, restoring `T` at the API
/// boundary while every list over `Link` shares one instance of the list code. Each list is
/// homogeneous by construction, so the downcasts are sound.
///
/// The `derived_from` constraint is load-bearing beyond documentation: it is defined in terms
/// of the pointer conversion, which is ill-formed when `T` reaches `Link` by more than one
/// path. A node inheriting the link twice would leave `ll_header` ambiguous and silently
/// corrupt a list; this makes it a compile error instead.
template < typename T, typename Link >
        requires( std::derived_from< T, Link > )
struct _typed_list
{
        [[nodiscard]] bool empty() const noexcept
        {
                return _l.empty();
        }

        void link_back( T& n ) noexcept
        {
                _l.link_back( n );
        }

        [[nodiscard]] T& front() noexcept
        {
                return static_cast< T& >( _l.front() );
        }

        [[nodiscard]] T& take_front() noexcept
        {
                return static_cast< T& >( _l.take_front() );
        }

        /// The untyped list, for a node that links itself.
        [[nodiscard]] zll::ll_list< Link >& links() noexcept
        {
                return _l;
        }

private:
        zll::ll_list< Link > _l;
};

/// Sender concept tag, used for marking types as senders.
struct sender_t
{
};

/// Receiver concept tag, used for marking types as receivers.
struct receiver_t
{
};

/// Operation state concept tag, used for marking types as operation states.
struct operation_state_t
{
};

/// Type tag for set_value completion signal.
struct set_value_t
{
};

/// Type tag for set_error completion signal.
struct set_error_t
{
};

/// Type tag for set_stopped completion signal.
struct set_stopped_t
{
};

/// Type tag for get_stopped query.
struct get_stopped_t
{
};

/// Type container for completion signatures, used to specify the set of possible completion
/// signals.
template < typename... S >
struct completion_signatures
{
};

/// Helper to apply a template C to the signatures in a completion_signatures type.
template < template < typename... > class C, typename T >
struct _apply_to_sigs;

template < template < typename... > class C, typename... Ts >
struct _apply_to_sigs< C, completion_signatures< Ts... > >
{
        using type = C< Ts... >;
};

template < template < typename... > class C, typename T >
using _apply_to_sigs_t = typename _apply_to_sigs< C, T >::type;

/// Standard empty environment.
struct empty_env
{
};

template < typename T >
struct _any_type : std::true_type
{
};

/// Base of the query object `Tag`: a call with `o` returns `o.query( Tag )`, with `o` const. Not
/// callable with an object that does not answer the query. An answer that may throw, or whose type
/// `T` has a false `Answer< T >`, does not compile.
template < typename Tag, template < typename > typename Answer = _any_type >
struct _query_object
{
        template < typename T >
                requires requires( T const& o, Tag tag ) { o.query( tag ); }
        decltype( auto ) operator()( T const& o ) const noexcept
        {
                static_assert( noexcept( o.query( Tag{} ) ), "The query must not throw" );
                static_assert(
                    Answer< decltype( o.query( Tag{} ) ) >::value,
                    "The answer to the query has a wrong type" );
                return o.query( Tag{} );
        }
};

template < typename Q, typename Tag, typename... Args >
concept _has_query =
    requires( Q const& q, Tag tag, Args const&... args ) { q.query( tag, args... ); };

template < typename Q, typename Tag, typename... Args >
concept _try_queryable = _has_query< Q, Tag, Args... > || _has_query< Q, Tag >;

/// `q.query( tag, args... )`, or `q.query( tag )` if `q` does not take the arguments.
template < typename Q, typename Tag, typename... Args >
        requires( _try_queryable< Q, Tag, Args... > )
decltype( auto ) _try_query( Q const& q, Tag tag, Args const&... args ) noexcept
{
        if constexpr ( _has_query< Q, Tag, Args... > ) {
                static_assert( noexcept( q.query( tag, args... ) ), "The query must not throw" );
                return q.query( tag, args... );
        } else {
                static_assert( noexcept( q.query( tag ) ), "The query must not throw" );
                return q.query( tag );
        }
}

/// Data type representing nothing, used instead of `void` in contexts where a type is required but
/// no data is needed.
struct unit
{
};

/// Empty base class for base-class customization point.
struct noop_base
{
};


/// Thin wrapper over error value, used to tag value as an error for ecor library.
template < typename E >
struct with_error
{
        using type = std::remove_cvref_t< E >;
        E error;

        explicit with_error( E e )
          : error( std::move( e ) )
        {
        }
};

template < typename T >
struct _is_signature : std::false_type
{
};

template < typename... Args >
struct _is_signature< set_value_t( Args... ) > : std::true_type
{
};
template < typename Err >
struct _is_signature< set_error_t( Err ) > : std::true_type
{
};
template <>
struct _is_signature< set_stopped_t() > : std::true_type
{
};
/// Type is isgnature if it is one of the valid completion signatures (set_value, set_error,
/// set_stopped). This is used to validate the types used in
/// completion_signatures.
template < typename T >
concept signature = _is_signature< T >::value;

/// True when `Sig` is `Tag( A... )`, whatever its arguments.
template < typename Tag, typename Sig >
inline constexpr bool _is_sig_of = false;

template < typename Tag, typename... A >
inline constexpr bool _is_sig_of< Tag, Tag( A... ) > = true;

/// `completion_signatures< set_value_t( A... ) >` for `_type_list< A... >`.
template < typename List >
struct _set_value_of;

template < typename... A >
struct _set_value_of< _type_list< A... > >
{
        using type = completion_signatures< set_value_t( A... ) >;
};

template < typename List >
using _set_value_of_t = typename _set_value_of< List >::type;

// XXX: figure out a better name for this concept
template < typename T >
concept _op_signature = signature< T > || std::same_as< T, get_stopped_t() >;

/// A descriptor defines its own completion signatures as a nested type alias and is
/// move-constructible.  The descriptor IS the payload stored in each entry.
///
/// Satisfied by any move-constructible payload type.  Use as a constraint when you only
/// need to store and move the payload, without caring about its completion signatures.
template < typename T >
concept event_payload = std::move_constructible< T >;

/// Satisfied by a payload type that also carries its own completion signatures in a nested
/// `::completion_signatures` type alias.  When `ll_source<D>` (single-arg) is used with
/// an `event_descriptor`, those signatures are derived from `D::completion_signatures`
/// automatically.  Providing explicit `S...` args overrides them.
///
/// NOTE: `get_stopped_t()` may be included in `D::completion_signatures` to enable
/// stop-polling in `ll_source::query_next()`.
template < typename T >
concept event_descriptor = event_payload< T > && requires { typename T::completion_signatures; };

template < typename Acc, typename Sigs >
struct _filter_basic_signatures;

template < typename... Acc, signature S, typename... Sigs >
struct _filter_basic_signatures<
    completion_signatures< Acc... >,
    completion_signatures< S, Sigs... > >
  : _filter_basic_signatures< completion_signatures< Acc..., S >, completion_signatures< Sigs... > >
{
};

template < typename... Acc, _op_signature S, typename... Sigs >
struct _filter_basic_signatures<
    completion_signatures< Acc... >,
    completion_signatures< S, Sigs... > >
  : _filter_basic_signatures< completion_signatures< Acc... >, completion_signatures< Sigs... > >
{
};

template < typename... Acc >
struct _filter_basic_signatures< completion_signatures< Acc... >, completion_signatures<> >
{
        using type = completion_signatures< Acc... >;
};

template < typename Sigs >
using _filter_basic_signatures_t =
    typename _filter_basic_signatures< completion_signatures<>, Sigs >::type;

template < typename S >
struct _decay_signature;

template < typename Tag, typename... Args >
struct _decay_signature< Tag( Args... ) >
{
        using type = Tag( std::decay_t< Args >... );
};

template < typename Sigs >
struct _decay_sigs;

template < typename... S >
struct _decay_sigs< completion_signatures< S... > >
{
        using type = completion_signatures< typename _decay_signature< S >::type... >;
};

/// `Sigs` with every argument decayed; may contain duplicates.
template < typename Sigs >
using _decay_sigs_t = typename _decay_sigs< Sigs >::type;

/// Check whether a `completion_signatures<S...>` type contains `get_stopped_t()`.
template < typename Sigs >
struct _sigs_contains_get_stopped;

template < _op_signature... S >
struct _sigs_contains_get_stopped< completion_signatures< S... > >
{
        static constexpr bool value = _contains_type< get_stopped_t(), S... >::value;
};

template < typename T >
struct _value_setter
{
        using type = set_value_t( T );
};

template <>
struct _value_setter< void >
{
        using type = set_value_t();
};

/// The value completion signature of something that completes with a `T`: `set_value_t( T )`, or
/// `set_value_t()` when `T` is `void`.
///
/// Usage: `using completion_signatures = ecor::completion_signatures<
/// ecor::set_value_signature< T >, ecor::set_stopped_t() >;`
template < typename T >
using set_value_signature = typename _value_setter< T >::type;

template < typename S >
struct _multivalue_value_signature : std::false_type
{
};

template < typename T, typename U, typename... Ts >
struct _multivalue_value_signature< set_value_t( T, U, Ts... ) > : std::true_type
{
};

template < typename S >
struct _no_value_signature : std::false_type
{
};

template <>
struct _no_value_signature< set_value_t() > : std::true_type
{
};

/// Helper concept to check if all set_value signatures in a sender's completion signatures are
/// singular, i.e. they have at exactly one argument.
template < typename... S >
concept all_value_signatures_singular =
    ( ... && ( !_multivalue_value_signature< S >::value && !_no_value_signature< S >::value ) );

template < typename T >
struct _is_all_singular;

template < typename... S >
struct _is_all_singular< completion_signatures< S... > >
{
        static constexpr bool value = all_value_signatures_singular< S... >;
};

/// Helper variable template for checking if all set_value signatures in completion signatures are
/// singular.
template < typename Sigs >
static constexpr bool is_all_singular_v = _is_all_singular< Sigs >::value;


// ------------------------------------------------------------------------------

template < typename T >
constexpr T _align_idx( uint8_t const* buff, T idx, std::size_t align ) noexcept
{
        auto* p = buff + idx;
        auto  a = ( (uintptr_t) p ) % align;
        if ( a )
                p += align - a;
        return (T) ( p - buff );
}

constexpr std::size_t _round_up( std::size_t v, std::size_t to ) noexcept
{
        return ( v + to - 1 ) / to * to;
}

/// Whether `bytes` from offset `at` end at or before `end`, for any `at` and `bytes`.
constexpr bool _fits_in( std::size_t at, std::size_t bytes, std::size_t end ) noexcept
{
        return at <= end && bytes <= end - at;
}

template < std::size_t N >
constexpr auto _pick_index_type() noexcept
{
        if constexpr ( N <= 0xff )
                return uint8_t{};
        else if constexpr ( N <= 0xffff )
                return uint16_t{};
        else if constexpr ( N <= 0xffffffff )
                return uint32_t{};
        else
                return;
}

/// Helper to select the smallest unsigned integer type that can index a buffer of size N.
template < std::size_t N >
using smallest_index_type = decltype( _pick_index_type< N >() );


struct _allocate_t
{
        template < typename T >
                requires( requires( T x ) { x.allocate( std::size_t{}, std::size_t{} ); } )
        void* operator()( T& x, std::size_t bytes, std::size_t align ) const
            noexcept( noexcept( x.allocate( bytes, align ) ) )
        {
                return x.allocate( bytes, align );
        }
};
/// Allocate CPO for memory resources.
static constexpr _allocate_t allocate{};


struct _deallocate_t
{
        template < typename T >
                requires( requires( T x, void* p, std::size_t b, std::size_t a ) {
                        x.deallocate( p, b, a );
                } )
        void operator()( T& x, void* p, std::size_t bytes, std::size_t align ) const
            noexcept( noexcept( x.deallocate( p, bytes, align ) ) )
        {
                x.deallocate( p, bytes, align );
        }
};
/// Deallocate CPO for memory resources.
static constexpr _deallocate_t deallocate{};

/// Type is memory resource if it can be used with allocate and deallocate CPOs.
template < typename T >
concept memory_resource = requires( T a, std::size_t bytes, std::size_t align, void* p ) {
        { allocate( a, bytes, align ) } -> std::same_as< void* >;
        { deallocate( a, p, bytes, align ) } -> std::same_as< void >;
};


/// Unique span with custom deleter, useful for managing memory from custom memory resources.
/// Combines the semantics of std::unique_ptr and std::span.
///
template <
    typename T,
    std::size_t Extent = std::dynamic_extent,
    typename Deleter   = std::default_delete< T[] > >
struct unique_span : std::span< T, Extent >
{
        using span_type = std::span< T, Extent >;

        unique_span() noexcept = default;

        /// Construct a unique_span with given data, size, and deleter.
        unique_span( T* data, std::size_t size, Deleter deleter = Deleter{} ) noexcept(
            std::is_nothrow_move_constructible_v< Deleter > )
          : span_type( data, size )
          , _deleter( std::move( deleter ) )
        {
        }

        unique_span( unique_span const& )            = delete;
        unique_span& operator=( unique_span const& ) = delete;

        /// Move constructor - transfers ownership from other to this unique_span.
        unique_span( unique_span&& other ) noexcept
          : span_type( other.data(), other.size() )
          , _deleter( std::move( other._deleter ) )
        {
                *(span_type*) &other = span_type{};
        }

        /// Move assignment operator - transfers ownership from other to this unique_span.
        unique_span& operator=( unique_span&& other ) noexcept
        {
                if ( this != &other ) {
                        if ( this->data() )
                                _deleter( this->data() );
                        *(span_type*) this   = span_type( other.data(), other.size() );
                        _deleter             = std::move( other._deleter );
                        *(span_type*) &other = span_type{};
                }
                return *this;
        }

        /// Release ownership of the managed span and return it. After this call, the unique_span is
        /// empty.
        std::span< T, Extent > release() noexcept
        {
                T*          data   = this->data();
                std::size_t size   = this->size();
                *(span_type*) this = span_type{};
                return span_type( data, size );
        }

        /// Destructor - calls the deleter on the managed span if it is not empty.
        ~unique_span()
        {
                if ( this->data() )
                        _deleter( this->data() );
        }

private:
        ECOR_NO_UNIQUE_ADDRESS Deleter _deleter;
};

/// Circular buffer memory resource, manages a provided memory block as a circular buffer for
/// dynamic allocations. Uses an index-based linked list to track allocated blocks.
///
/// The buffer is treated as a circular space, and allocations are made by finding a suitable space
/// after the last allocated block. Deallocations mark blocks as free, and the allocator can reuse
/// freed space for future allocations. The internal linked list structure allows for efficient
/// tracking of allocated blocks and free space.
///
/// Note that if first block is allocated and is not freed, the buffer is considered full, even if
/// there is free space between first block and the last block.
///
/// The template parameters are:
/// - `IndexType`: An unsigned integer type used for indexing into the buffer. The maximum
///   capacity of the buffer is limited by the maximum value of this type. The implementation
///   provides a helper to automatically select an appropriate index type based on the buffer size.
/// - `Base`: An optional base class that can be used for customization. This allows the
///    user to pick an interface used for the memory resource.
///
template < typename IndexType, typename Base = noop_base >
struct circular_buffer_memory : Base
{
        static_assert(
            std::is_unsigned_v< IndexType >,
            "IndexType must be an unsigned integer type" );

        /// Type of the index used for tracking allocations.
        using index_type = IndexType;

        template < std::size_t N >
                requires( std::numeric_limits< IndexType >::max() >= N )
        constexpr circular_buffer_memory( std::span< uint8_t, N > b ) noexcept
          : _buff( std::move( b ) )
        {
        }
        template < std::size_t N >
                requires( std::numeric_limits< IndexType >::max() >= N )
        constexpr circular_buffer_memory( uint8_t ( &b )[N] ) noexcept
          : _buff( b )
        {
        }

        struct _deleter
        {
                circular_buffer_memory< IndexType, Base >* mem;

                template < typename T >
                void operator()( T* p ) noexcept
                {
                        if ( p ) {
                                p->~T();
                                mem->deallocate( p );
                        }
                }
        };

        /// Unique pointer type for objects allocated from this memory resource, with automatic
        /// deallocation.
        template < typename T >
        using uptr = std::unique_ptr< T, _deleter >;

        /// Allocate and construct an object of type T with given arguments, returning a unique
        /// pointer that manages the allocated object. The memory for the object is allocated from
        /// this memory resource, and will be automatically deallocated when the unique pointer is
        /// destroyed.
        ///
        /// Undefined behavior if circular_buffer_memory ends lifetime before the unique pointer.
        ///
        template < typename T, typename... Args >
        uptr< T > make( Args&&... args )
        {
                void* p = allocate( sizeof( T ), alignof( T ) );
                if ( !p )
                        return { nullptr, _deleter{ this } };
                T* t = new ( p ) T( (Args&&) args... );
                return { t, _deleter{ this } };
        }

        /// Unique span type for arrays allocated from this memory resource, with automatic
        /// deallocation.
        template < typename T, std::size_t Extent = std::dynamic_extent >
        using uspan = unique_span< T, Extent, _deleter >;

        /// Allocate and construct an array of type T with given size, returning a unique span that
        /// manages the allocated array. The memory for the array is allocated from this memory
        /// resource, and will be automatically deallocated when the unique span is destroyed.
        ///
        /// Undefined behavior if circular_buffer_memory ends lifetime before the unique span.
        ///
        template < typename T >
        uspan< T > make_span( std::size_t n )
        {
                void* p = allocate( sizeof( T ) * n, alignof( T ) );
                if ( !p )
                        return uspan< T >{ nullptr, 0, _deleter{ this } };
                auto* pp = new ( p ) T[n]();
                return uspan< T >{ pp, n, _deleter{ this } };
        }

        /// Overload for fixed-size arrays, deduces the size from the template parameter. Rest is
        /// same as for the other make_span.
        template < typename T, std::size_t Extent >
        uspan< T, Extent > make_span()
        {
                constexpr std::size_t n  = Extent;
                auto                  sp = make_span< T >( n );
                return sp;
        }

        /// Allocate `bytes` with `align`, returns nullptr if no space is available.
        /// The returned pointer is valid until the memory resource is destroyed or the memory is
        /// deallocated.
        ///
        /// User is expected to call deallocate with the same size and alignment when the memory is
        /// no longer needed.
        [[nodiscard]] void* allocate( std::size_t bytes, std::size_t align ) noexcept
        {
                auto* p = _allocate( _buff, bytes, align );
                return p;
        }

        /// Deallocate pointer previously allocated by allocate()
        void deallocate( void* p, std::size_t bytes, std::size_t align ) noexcept
        {
                std::ignore = bytes;
                std::ignore = align;
                _deallocate( _buff.data(), (uint8_t*) p );
        }

        /// Deallocate pointer previously allocated by allocate(), overload without size and
        /// alignment. This is provided for convenience.
        void deallocate( void* p ) noexcept
        {
                _deallocate( _buff.data(), (uint8_t*) p );
        }

        /// Get total capacity of the buffer in bytes.
        [[nodiscard]] std::size_t capacity() const noexcept
        {
                return _buff.size();
        }

        /// Get total used bytes in the buffer.
        [[nodiscard]] std::size_t used_bytes() const noexcept
        {
                if ( _first == npos )
                        return 0;
                if ( _first < _next )
                        return ( _next - _first );
                return ( _buff.size() - _first ) + _next;
        }

        /// Special value indicating no position.
        static constexpr index_type npos = std::numeric_limits< index_type >::max();

        /// Internal node structure for tracking allocated blocks. Each node represents an allocated
        /// block and contains indices to the next and previous nodes in the linked list. The actual
        /// data for the block starts immediately after the node header in the buffer.
        ///
        /// The header of a block freed between two live ones may stay linked as a gap marker: the
        /// older live block's next_idx points at it, its own next_idx is the newer live block and
        /// its prev_idx is npos. At most one marker stands between two live blocks, at the header
        /// of the block that was allocated right behind the older one, which is where the free
        /// space starts once every newer block is gone. A live block's prev_idx is always the
        /// live block before it, npos for the oldest.
        ///
        /// Public for testing purposes, but not intended for external use.
        struct _node
        {
                index_type next_idx = npos;
                index_type prev_idx = npos;
        };

        /// Bytes in front of each block, the padding for its alignment not included.
        static constexpr std::size_t block_overhead = sizeof( _node );

private:
        /// XXX: verify that test case scenarion in which we use this as a "stack" exists, it is
        /// expected to behave well in that case

        // Pick index where to allocate `bytes` with `align`, returns npos if no space
        // is available. The returned index points to the node header, the actual data
        // starts after sizeof(node).
        [[nodiscard]] index_type _pick_index(
            std::span< uint8_t > buff,
            std::size_t          bytes,
            std::size_t          align ) const noexcept
        {
                // Non-overflow state, [ ][x][x][x][ ][ ], unless changed below.
                std::size_t from     = _next;
                std::size_t end      = buff.size();
                std::size_t wrap_end = _first;
                if ( _last == npos ) {
                        ECOR_ASSERT( _first == npos && _last == npos );
                        // A search from the buffer's start tries no second place.
                        from = 0;
                } else if ( _first >= _next ) {
                        // Overflow state: [x][x][ ][ ][x][x]
                        end      = _first;
                        wrap_end = 0;
                }
                // Must stay a loop: both places share one copy of the code that places a block.
                for ( ;; ) {
                        std::size_t const at =
                            _align_idx( buff.data(), from + sizeof( _node ), align );
                        if ( _fits_in( at, bytes, end ) )
                                return static_cast< index_type >( at - sizeof( _node ) );
                        if ( from == 0 )
                                return npos;
                        from = 0;
                        end  = wrap_end;
                }
        }

        void _set_node( uint8_t* buff, index_type idx, _node const& n ) noexcept
        {
                std::memcpy( buff + idx, &n, sizeof( _node ) );
        }

        void _set_field(
            uint8_t*    buff,
            index_type  idx,
            std::size_t offset_in_node,
            index_type  value ) noexcept
        {
                std::memcpy( buff + idx + offset_in_node, &value, sizeof( index_type ) );
        }

        void* _allocate( std::span< uint8_t > buff, std::size_t bytes, std::size_t align ) noexcept
        {
                auto idx = _pick_index( buff, bytes, align );
                if ( idx == npos )
                        return nullptr;
                auto* p = buff.data() + idx;
                if ( _first == npos ) {
                        _first = idx;
                } else {
                        auto nn     = _get_node( buff.data(), _last );
                        nn.next_idx = idx;
                        _set_node( buff.data(), _last, nn );
                }
                _node const n{
                    .next_idx = npos,
                    .prev_idx = _last,
                };
                _last = idx;
                _next = idx + sizeof( _node ) + bytes;
                _set_node( buff.data(), idx, n );
                return p + sizeof( _node );
        }

        void _deallocate( uint8_t* buff, void* p ) noexcept
        {
                auto*            pp   = (uint8_t*) p - sizeof( _node );
                index_type const idx  = pp - buff;
                _node const      n    = _get_node( buff, idx );
                index_type const prev = n.prev_idx;

                // The live block after this one, behind a gap marker if there is one.
                index_type next = n.next_idx;
                if ( next != npos ) {
                        _node const nn = _get_node( buff, next );
                        if ( nn.prev_idx != idx )
                                next = nn.next_idx;
                }
                if ( next == npos )
                        _last = prev;
                else
                        _set_field( buff, next, offsetof( _node, prev_idx ), prev );

                if ( prev == npos ) {
                        _first = next;
                        if ( next == npos )
                                _next = npos;
                } else {
                        // This block, or the gap marker in front of it.
                        index_type const gap = _get_node( buff, prev ).next_idx;
                        if ( next == npos ) {
                                _next = gap;
                                _set_field( buff, prev, offsetof( _node, next_idx ), npos );
                        } else {
                                _set_field( buff, gap, offsetof( _node, next_idx ), next );
                                _set_field( buff, gap, offsetof( _node, prev_idx ), npos );
                        }
                }
        }

public:
        /// Get the node header for the block at given index. The returned node contains the next
        /// and previous indices for the linked list. The actual data for the block starts
        /// immediately after the node header in the buffer. This is provided for testing purposes
        /// to verify the internal structure of the buffer, but is not intended for external use.
        _node _get_node( uint8_t* buff, index_type idx ) const noexcept
        {
                _node n;
                std::memcpy( &n, buff + idx, sizeof( _node ) );
                return n;
        }

        /// Index of first node in the list, npos if empty. Public for testing purposes, but not
        /// intended for external use.
        index_type _first = npos;
        /// Index of last node in the list, npos if empty. Public for testing purposes, but not
        /// intended for external use.
        index_type _last = npos;
        /// Index where the free space behind _last starts, npos if empty. Public for testing
        /// purposes, but not intended for external use.
        index_type _next = npos;

private:
        std::span< uint8_t > _buff;
};

/// Allocator that uses reference to circular_buffer_memory for allocating memory. This can be used
/// to create standard library containers that use circular_buffer_memory for their allocations.
///
/// The template parameters are:
/// - `T`: The type of objects to allocate.
/// - `IndexType`: The index type used by the circular_buffer_memory.
/// - `Base`: The base class used by the circular_buffer_memory, included here for compatibility
///   with circular_buffer_memory's template parameters.
///
template < typename T, typename IndexType, typename Base >
struct circular_buffer_allocator
{
        using value_type      = T;
        using size_type       = std::size_t;
        using difference_type = std::ptrdiff_t;

        // Required for C++17 allocator requirements
        template < typename U >
        struct rebind
        {
                using other = circular_buffer_allocator< U, IndexType, Base >;
        };

        /// Construct an allocator that uses the given circular_buffer_memory for allocations.
        explicit circular_buffer_allocator(
            circular_buffer_memory< IndexType, Base >& buffer ) noexcept
          : _buffer( &buffer )
        {
        }

        /// Copy constructor, allows copying the allocator. The copied allocator will refer to the
        /// same circular_buffer_memory.
        circular_buffer_allocator( circular_buffer_allocator const& ) noexcept = default;

        /// Template copy constructor, allows copying from an allocator of a different type. The
        /// copied allocator will refer to the same circular_buffer_memory.
        template < typename U >
        circular_buffer_allocator(
            circular_buffer_allocator< U, IndexType, Base > const& other ) noexcept
          : _buffer( other._buffer )
        {
        }

        /// Allocate memory for n objects of type T, returns pointer to the allocated memory. The
        /// memory is allocated from the circular_buffer_memory associated with this allocator. The
        /// returned pointer is valid until the memory resource is destroyed or the memory is
        /// deallocated.
        ///
        /// Throws std::bad_alloc if allocation fails, or calls std::abort() when built without
        /// exceptions.
        ///
        T* allocate( std::size_t n )
        {
                if ( n == 0 )
                        return nullptr;

                std::size_t bytes = n * sizeof( T );
                void*       ptr   = _buffer->allocate( bytes, alignof( T ) );

                if ( !ptr )
#ifdef __cpp_exceptions
                        throw std::bad_alloc();
#else
                        std::abort();
#endif

                return static_cast< T* >( ptr );
        }

        /// Deallocate memory previously allocated by allocate(). The pointer must have been
        /// returned by a previous call to allocate() on this allocator, and the size n must match
        /// the size used in that call. The memory is deallocated back to the circular_buffer_memory
        /// associated with this allocator.
        void deallocate( T* ptr, std::size_t n )
        {
                if ( ptr )
                        _buffer->deallocate( ptr, n * sizeof( T ), alignof( T ) );
        }

        /// Equality comparison operators, allocators are equal if they refer to the same
        /// circular_buffer_memory.
        bool operator==( circular_buffer_allocator const& other ) const noexcept
        {
                return _buffer == other._buffer;
        }

        /// Inequality comparison operator, defined in terms of operator==.
        bool operator!=( circular_buffer_allocator const& other ) const noexcept
        {
                return !( *this == other );
        }

        /// Grant access to other allocator types for copying. This allows allocators of different
        /// types to access each other's internal buffer pointer when copying.
        template < typename U, typename IdxType, typename Base2 >
        friend struct circular_buffer_allocator;

private:
        circular_buffer_memory< IndexType, Base >* _buffer;
};

/// Memory resource over a provided buffer for blocks that are freed in the order they were
/// allocated, such as the nodes of one `async_queue`. The buffer is used as a ring: a block is
/// placed behind the newest one, or at the buffer's start once the rest of the buffer has no room
/// for it, and freeing the oldest block gives its bytes back. Nothing is stored with a block, so
/// a block takes its own bytes and the padding in front of it that its alignment asks for.
///
/// deallocate() takes the oldest live block only, with the size and alignment it was allocated
/// with; anything else is undefined behaviour. `async_queue` states which of its setups free its
/// nodes in that order.
///
/// Usage: `ecor::fifo_buffer_memory< uint16_t > mem{ std::span{ buffer } };`
///
/// The template parameters are those of `circular_buffer_memory`:
/// - `IndexType`: An unsigned integer type that holds any offset into the buffer, its size
///   included.
/// - `Base`: An optional base class that can be used for customization.
///
template < typename IndexType, typename Base = noop_base >
struct fifo_buffer_memory : Base
{
        static_assert(
            std::is_unsigned_v< IndexType >,
            "IndexType must be an unsigned integer type" );

        using index_type = IndexType;

        /// Bytes in front of each block, the padding for its alignment not included.
        static constexpr std::size_t block_overhead = 0;

        template < std::size_t N >
                requires( std::numeric_limits< IndexType >::max() >= N )
        constexpr fifo_buffer_memory( std::span< uint8_t, N > b ) noexcept
          : _buff( b )
        {
        }
        template < std::size_t N >
                requires( std::numeric_limits< IndexType >::max() >= N )
        constexpr fifo_buffer_memory( uint8_t ( &b )[N] ) noexcept
          : _buff( b )
        {
        }

        /// Returns nullptr, changing nothing, when there is no room or `bytes` is zero.
        [[nodiscard]] void* allocate( std::size_t bytes, std::size_t align ) noexcept
        {
                uint8_t* const b      = _buff.data();
                index_type*    newest = &_wrapped;
                std::size_t    limit  = _head;
                if ( _wrapped == 0 ) {
                        newest = &_tail;
                        limit  = _buff.size();
                }
                // Must stay a loop: both places share one copy of the code that places a block.
                for ( ;; ) {
                        std::size_t const at = _align_idx( b, std::size_t{ *newest }, align );
                        if ( _fits( at, bytes, limit ) ) {
                                *newest = static_cast< index_type >( at + bytes );
                                return b + at;
                        }
                        if ( newest == &_wrapped )
                                return nullptr;
                        newest = &_wrapped;
                        limit  = _head;
                }
        }

        /// Takes the oldest live block only, with the size and alignment it was allocated with.
        void deallocate( void* p, std::size_t bytes, std::size_t align ) noexcept
        {
                ECOR_ASSERT( _is_oldest( p, bytes, align ) );
                std::ignore      = align;
                std::size_t head = _offset_of( p ) + bytes;
                if ( head == _tail ) {
                        head     = 0;
                        _tail    = _wrapped;
                        _wrapped = 0;
                }
                _head = static_cast< index_type >( head );
        }

        [[nodiscard]] std::size_t capacity() const noexcept
        {
                return _buff.size();
        }

        /// Bytes that are not free, padding included.
        [[nodiscard]] std::size_t used_bytes() const noexcept
        {
                std::size_t const head = _head;
                if ( _wrapped == 0 )
                        return _tail - head;
                return _buff.size() - head + _wrapped;
        }

        /// Whether `p` can be the oldest live block; exact when all blocks share one alignment.
        /// Public for testing purposes, but not intended for external use.
        [[nodiscard]] bool
        _is_oldest( void const* p, std::size_t bytes, std::size_t align ) const noexcept
        {
                uint8_t* const    b  = _buff.data();
                std::size_t const at = _align_idx( b, std::size_t{ _head }, align );
                return p == b + at && _fits( at, bytes, _tail );
        }

        // The live blocks lie in [_head, _tail) and, newer than those, in [0, _wrapped);
        // all three are zero while no block is live. Public for testing purposes, but not
        // intended for external use.
        index_type _head    = 0;
        index_type _tail    = 0;
        index_type _wrapped = 0;

private:
        /// False for an empty block, which would share its address with the next one.
        [[nodiscard]] static constexpr bool
        _fits( std::size_t at, std::size_t bytes, std::size_t end ) noexcept
        {
                return _fits_in( at, bytes, end ) && bytes != 0;
        }

        [[nodiscard]] std::size_t _offset_of( void const* p ) const noexcept
        {
                return static_cast< std::size_t >(
                    static_cast< uint8_t const* >( p ) - _buff.data() );
        }

        std::span< uint8_t > _buff;
};

// ------------------------------------------------------------------------------

struct _get_env_t
{
        template < typename T >
        decltype( auto ) operator()( T const& o ) const noexcept
        {
                static constexpr bool v = requires( T const& o ) {
                        { o.get_env() };
                };
                if constexpr ( v )
                        return o.get_env();
                else
                        return empty_env{};
        }
};
/// CPO for getting the environment from senders and receivers. If the type does not have a get_env
/// member function, returns empty_env.
inline constexpr _get_env_t get_env{};

/// Helper to get the environment type of a sender or receiver. This is the type returned by get_env
/// when called with an object of type T.
template < typename T >
using env_type = decltype( get_env( std::declval< T const& >() ) );

struct _get_completion_signatures_t
{
        template < typename S, typename E >
        decltype( auto ) operator()( S& s, E& e ) const
        {
                static constexpr bool has_member = requires( S& s, E& e ) {
                        { s.get_completion_signatures( e ) };
                };
                if constexpr ( has_member )
                        return s.get_completion_signatures( e );
                else {
                        using sigs = typename S::completion_signatures;
                        return sigs{};
                }
        }
};
/// CPO for getting the completion signatures from a sender. If the sender has a
/// get_completion_signatures member function, it is called with the environment to get the
/// completion signatures. Otherwise, it returns the sender's completion_signatures member type.
///
inline constexpr _get_completion_signatures_t get_completion_signatures{};

/// Helper to get the completion signatures of a sender (or similar) with a given environment.
template < typename S, typename Env >
using _sender_completions_t =
    decltype( get_completion_signatures( std::declval< S& >(), std::declval< Env& >() ) );

/// Concept for types that can be used as queryable objects in the environment. A type is queryable
/// if it is an object type (i.e., not a reference, function, or void type) and contains query
/// member functions for appropriate query types.
template < typename T >
concept queryable = std::is_object_v< T >;

/// Internal exposition only concept for sneders.
///
/// Note: in contrast to std:: version, we do not consider awaitables to be senders.
template < typename T >
concept _enable_sender = requires { typename T::sender_concept; } &&
                         std::derived_from< typename T::sender_concept, sender_t >;

/// Concept for senders, requires that the member type sneder_concept derives from sender_t, has a
/// get_env member function that returns a queryable type, and is move constructible and
/// constructible from itself.
template < typename T >
concept sender = _enable_sender< std::remove_cvref_t< T > > &&
                 requires( std::remove_cvref_t< T > const& s ) {
                         { get_env( s ) } -> queryable;
                 } && std::move_constructible< std::remove_cvref_t< T > > &&
                 std::constructible_from< std::remove_cvref_t< T >, T >;

/// P2300's base class for a sender adaptor that is still waiting for its sender. A class `D`
/// derived from `sender_adaptor_closure< D >` is called with a sender and returns a sender; it
/// then works with `|`: `s | d` calls a copy of `d`, as an rvalue, with `s`, and `d | e` is an
/// adaptor whose `s | ( d | e )` is `s | d | e`.
template < typename D >
struct sender_adaptor_closure
{
};

template < typename T >
concept _adaptor_closure = !sender< T > && std::derived_from<
                                               std::remove_cvref_t< T >,
                                               sender_adaptor_closure< std::remove_cvref_t< T > > >;

/// `First` and then `Second`, as one adaptor.
template < typename First, typename Second >
struct _composed_closure : sender_adaptor_closure< _composed_closure< First, Second > >
{
        First  _first;
        Second _second;

        template < typename Self, sender S >
        ECOR_FORCE_INLINE auto operator()( this Self&& self, S&& s )
            -> decltype( ( (Self&&) self )._second( ( (Self&&) self )._first( (S&&) s ) ) )
        {
                return ( (Self&&) self )._second( ( (Self&&) self )._first( (S&&) s ) );
        }
};

/// Takes both by value: a reference would keep each temporary of a pipe in the frame of the
/// coroutine that awaits it.
template < sender S, _adaptor_closure C >
        requires std::invocable< C, S >
ECOR_FORCE_INLINE auto operator|( S s, C c )
{
        return std::move( c )( std::move( s ) );
}

template < _adaptor_closure C1, _adaptor_closure C2 >
constexpr auto operator|( C1 c1, C2 c2 )
{
        return _composed_closure< C1, C2 >{ {}, std::move( c1 ), std::move( c2 ) };
}

/// Concept for receivers, requires that the member type receiver_concept derives from receiver_t,
/// has a get_env member function that returns a queryable type, and is move constructible and
/// constructible from itself.
template < typename T >
concept receiver =
    std::derived_from< typename std::remove_cvref_t< T >::receiver_concept, receiver_t > &&
    requires( T const& r ) {
            { get_env( r ) } -> queryable;
    } && std::move_constructible< std::remove_cvref_t< T > > &&
    std::constructible_from< std::remove_cvref_t< T >, T >;

/// A receiver that forwards everything to the receiver at `_r`, which must outlive it.
template < typename R >
struct _receiver_ref
{
        using receiver_concept = receiver_t;

        R* _r;

        template < typename... A >
        void set_value( A&&... a )
        {
                _r->set_value( (A&&) a... );
        }

        template < typename E >
        void set_error( E&& e )
        {
                _r->set_error( (E&&) e );
        }

        void set_stopped()
        {
                _r->set_stopped();
        }

        [[nodiscard]] env_type< R > get_env() const noexcept
        {
                return ecor::get_env( *_r );
        }
};

template < typename S, typename R >
concept _connectable = sender< S > && receiver< R > && requires( S&& s, R r ) {
        { ( (S&&) s ).connect( std::move( r ) ) };
};

struct _connect_t
{
        template < typename S, typename R >
                requires _connectable< S, R >
        auto operator()( S&& s, R r ) const
            noexcept( noexcept( ( (S&&) s ).connect( std::move( r ) ) ) )
        {
                return ( (S&&) s ).connect( std::move( r ) );
        }
};
/// Connect CPO for connecting senders to receivers.
inline constexpr _connect_t connect{};

/// Operation state type of a sender-receiver connection. The type returned by connecting a sender
/// to a receiver.
template < typename S, typename R >
using connect_type = decltype( connect( std::declval< S >(), std::declval< R >() ) );

template < typename R, typename T >
struct _receiver_sig_callable;

template < typename R, typename... Args >
struct _receiver_sig_callable< R, set_value_t( Args... ) >
{
        static constexpr bool value =
            requires( R& r, Args&&... args ) { r.set_value( (Args&&) args... ); };
};

template < typename R, typename Err >
struct _receiver_sig_callable< R, set_error_t( Err ) >
{
        static constexpr bool value = requires( R& r, Err&& err ) { r.set_error( (Err&&) err ); };
};

template < typename R >
struct _receiver_sig_callable< R, set_stopped_t() >
{
        static constexpr bool value = requires( R& r ) { r.set_stopped(); };
};

/// `get_stopped_t()` is an op-level signature — the op handles it, never the receiver.
template < typename R >
struct _receiver_sig_callable< R, get_stopped_t() >
{
        static constexpr bool value = true;
};

template < typename R, typename Sigs >
struct _receiver_for_impl;

template < typename R, typename... S >
struct _receiver_for_impl< R, completion_signatures< S... > >
{
        static constexpr bool value = ( ... && _receiver_sig_callable< R, S >::value );
};

/// Concept for receivers that can handle a specific sender's completion signatures. Requires that R
/// satisfies the receiver concept and has the callable member functions required by every signature
/// in the completion signatures of sender S (queried with R's own environment). Use this to
/// constrain connect() overloads to receivers that are compatible with a given sender type.
template < typename R, typename S >
concept receiver_for =
    receiver< R > && _receiver_for_impl< R, _sender_completions_t< S, env_type< R > > >::value;

/// Concept for receivers that can handle an explicitly listed set of completion signatures.
/// Requires that R satisfies the receiver concept and has callable member functions for each of the
/// provided signatures Sig. Unlike receiver_for, the signatures are supplied directly rather than
/// derived from a sender type, which creates more human-friendly error messages when the constraint
/// is not satisfied, as the signatures are explicitly listed in the error rather than being buried
/// inside the sender's type.
template < typename R, typename... Sig >
concept receiver_for_sigs = receiver< R > && ( ... && _receiver_sig_callable< R, Sig >::value );

/// Single row of vtable for a specific completion signature. This contains the function pointer for
/// invoking the corresponding completion signal on derived class, and a constructor that
/// initializes the function pointer based on the derived and base types.
///
/// Any row shall have an invoke function that takes the signature tag, a pointer to the derived
/// object, and the arguments for the completion signal, and invokes the corresponding member
/// function on the derived object.
template < _op_signature S >
struct _sig_vtable_row;

template < typename... Args >
struct _sig_vtable_row< set_value_t( Args... ) >
{

        using f_t = void ( * )( void*, Args... );
        f_t _set_value;

        template < typename D, typename B >
        constexpr _sig_vtable_row( _tag< D > /*derived*/, _tag< B > /*base*/ ) noexcept
          : _set_value{ +[]( void* self, Args... args ) {
                  static_cast< D& >( *static_cast< B* >( self ) ).set_value( (Args&&) args... );
          } }
        {
        }

        void invoke( set_value_t /*tag*/, void* self, Args... args ) const
        {
                _set_value( self, (Args&&) args... );
        }
};

template < typename... Args >
struct _sig_vtable_row< set_error_t( Args... ) >
{
        using f_t = void ( * )( void*, Args... );
        f_t _set_error;

        template < typename D, typename B >
        constexpr _sig_vtable_row( _tag< D > /*derived*/, _tag< B > /*base*/ ) noexcept
          : _set_error{ +[]( void* self, Args... args ) {
                  static_cast< D& >( *static_cast< B* >( self ) ).set_error( (Args&&) args... );
          } }
        {
        }

        void invoke( set_error_t /*tag*/, void* self, Args... args ) const
        {
                _set_error( self, (Args&&) args... );
        }
};

template <>
struct _sig_vtable_row< set_stopped_t() >
{
        using f_t = void ( * )( void* );
        f_t _set_stopped;

        template < typename D, typename B >
        constexpr _sig_vtable_row( _tag< D > /*derived*/, _tag< B > /*base*/ ) noexcept
          : _set_stopped{ +[]( void* self ) {
                  static_cast< D& >( *static_cast< B* >( self ) ).set_stopped();
          } }
        {
        }

        void invoke( set_stopped_t /*tag*/, void* self ) const
        {
                _set_stopped( self );
        }
};

template <>
struct _sig_vtable_row< get_stopped_t() >
{
        using f_t = bool ( * )( void* );
        f_t _get_stopped;

        template < typename D, typename B >
        constexpr _sig_vtable_row( _tag< D > /*derived*/, _tag< B > /*base*/ ) noexcept
          : _get_stopped{ +[]( void* self ) {
                  return static_cast< D& >( *static_cast< B* >( self ) ).get_stopped();
          } }
        {
        }

        bool invoke( get_stopped_t /*tag*/, void* self ) const
        {
                return _get_stopped( self );
        }
};

/// Vtable containing rows for all completion signatures in the signature list. This is used as a
/// custom implementation of virtual table for the completion signals, allowing for dynamic dispatch
/// of the completion signal handlers based on the actual type of the receiver.
template < _op_signature... S >
struct _sig_vtable : _sig_vtable_row< S >...
{
        template < typename D, typename B >
        constexpr _sig_vtable( _tag< D > dt, _tag< B > bt ) noexcept
          : _sig_vtable_row< S >( dt, bt )...
        {
        }

        using _sig_vtable_row< S >::invoke...;
};

/// Helper to construct a vtable for a given derived type D, with base type B, and signature list
/// VTable.
template < typename D, typename B, typename VTable >
inline constexpr VTable _vtable_of = { _tag< D >{}, _tag< B >{} };

/// Concept to check if a vtable can invoke set_value with given arguments.
template < typename VTable, typename... Args >
concept _vtable_can_call_value = requires( VTable v, void* self, Args&&... args ) {
        ( v.invoke( set_value_t{}, self, (Args&&) args... ) );
};

/// Concept to check if a vtable can invoke set_error with given arguments.
template < typename VTable, typename Arg >
concept _vtable_can_call_error = requires( VTable v, void* self, Arg&& arg ) {
        ( v.invoke( set_error_t{}, self, (Arg&&) arg ) );
};

/// Concept to check if a vtable can invoke set_stopped with no arguments.
template < typename VTable >
concept _vtable_can_call_stopped =
    requires( VTable v, void* self ) { ( v.invoke( set_stopped_t{}, self ) ); };

/// Base class that provides the vtable for completion signal dispatch. This mixins a reference to
/// appropiate vtable as a base class of the object.
///
template < _op_signature... S >
struct _vtable_mixin
{
        using _vtable = _sig_vtable< S... >;

        template < typename D >
        _vtable_mixin( _tag< D > /*derived*/ ) noexcept
          : vtable( _vtable_of< D, _vtable_mixin< S... >, _vtable > )
        {
                static_assert(
                    std::derived_from< D, _vtable_mixin< S... > >,
                    "Derived type must derive from _vtable_mixin with the same signature list" );
        }

        template < typename... Args >
        void _set_value( Args... args )
        {
                vtable.invoke( set_value_t{}, this, (Args&&) args... );
        }

        template < typename... Args >
        void _set_error( Args... args )
        {
                vtable.invoke( set_error_t{}, this, (Args&&) args... );
        }

        void _set_stopped()
        {
                vtable.invoke( set_stopped_t{}, this );
        }

        bool _get_stopped() noexcept
        {
                return vtable.invoke( get_stopped_t{}, this );
        }

private:
        _vtable const& vtable;
};

/// ------------------------------------------------------------------------------


/// Helper to filter and map completion signatures based on a given tag (set_value, set_error, or
/// set_stopped). This is used to extract the relevant signatures for a specific completion signal
/// from a list of completion signatures, and to transform them into a different form (e.g., mapping
/// set_value( T ) to T or to set_value( T ) depending on the user's needs).
///
/// The template parameters are:
/// - `TL`: The current list of mapped signatures, accumulated during the recursion. Serves as the
///     output of the metafunction, and is typically initialized as an empty variant.
/// - `Tag`: The tag to filter the signatures by (e.g., set_value_t, set_error_t, or set_stopped_t),
///     ignores any non-matching signatures.
/// - `Sigs`: The list of completion signatures to filter and map.
/// - `Tuple`: A template template parameter that is used to construct the mapped signatures. For
///   example, this could be std::tuple to map set_value( T ) to std::tuple< T >, or
///   _type_identity_t to map set_value( T ) to T
///
template < typename TL, typename Tag, typename Sigs, template < class... > class Tuple >
struct _filter_map_tag;

template <
    template < class... > class Variant,
    typename... S,
    typename Tag,
    template < class... > class Tuple >
struct _filter_map_tag< Variant< S... >, Tag, completion_signatures<>, Tuple >
{
        using type = Variant< S... >;
};

template <
    template < class... > class Variant,
    typename... S,
    typename Tag,
    typename... Us,
    typename... Ts,
    template < class... > class Tuple >
struct _filter_map_tag< Variant< S... >, Tag, completion_signatures< Tag( Us... ), Ts... >, Tuple >
  : _filter_map_tag< Variant< S..., Tuple< Us... > >, Tag, completion_signatures< Ts... >, Tuple >
{
};

template <
    template < class... > class Variant,
    typename... S,
    typename Tag,
    typename T,
    typename... Ts,
    template < class... > class Tuple >
struct _filter_map_tag< Variant< S... >, Tag, completion_signatures< T, Ts... >, Tuple >
  : _filter_map_tag< Variant< S... >, Tag, completion_signatures< Ts... >, Tuple >
{
};

template < typename T >
using _type_identity_t = T;

template < typename T >
using _decay_t = std::remove_cvref_t< T >;

/// Helper to generate a signature type for a given tag. For example, _sig_generator_t< set_value_t
/// >::type< T, U > will generate the signature type set_value_t( T, U ).
template < typename Tag >
struct _sig_generator_t
{
        template < typename... Args >
        using type = Tag( Args... );
};

template < typename Sigs >
using _filter_errors_as_variant_t =
    typename _filter_map_tag< std::variant<>, set_error_t, Sigs, _type_identity_t >::type;

template < typename Sigs >
using _filter_values_of_t = typename _filter_map_tag<
    completion_signatures<>,
    set_value_t,
    Sigs,
    _sig_generator_t< set_value_t >::type >::type;

template < typename ValueSigs >
struct _value_completion_impl;

template < typename... Sigs >
struct _value_completion_impl< completion_signatures< Sigs... > >
{
        static constexpr std::size_t count = sizeof...( Sigs );
        using args                         = _type_list<>;
};

template < typename... Args >
struct _value_completion_impl< completion_signatures< set_value_t( Args... ) > >
{
        static constexpr std::size_t count = 1;
        using args                         = _type_list< Args... >;
};

/// The value completions in `Sigs`: `count` says how many there are, `args` is a `_type_list` of
/// the only one's arguments. It is empty unless `count` is 1.
template < typename Sigs >
using _value_completion = _value_completion_impl< _filter_values_of_t< Sigs > >;

template < typename Sigs >
using _filter_errors_of_t = typename _filter_map_tag<
    completion_signatures<>,
    set_error_t,
    Sigs,
    _sig_generator_t< set_error_t >::type >::type;

template < typename Sigs >
using _filter_stopped_of_t = typename _filter_map_tag<
    completion_signatures<>,
    set_stopped_t,
    Sigs,
    _sig_generator_t< set_stopped_t >::type >::type;

template < typename T, typename U >
struct _sigs_contains_type;

template < typename T, typename... Ts >
struct _sigs_contains_type< T, completion_signatures< Ts... > > : _contains_type< T, Ts... >
{
};

/// Concept to check if a list of completion signatures contains a set_stopped signature.
template < typename U >
concept _sigs_contains_set_stopped = _sigs_contains_type< set_stopped_t(), U >::value;

template < typename Sig, typename Front, typename Back, typename... S >
struct _sigs_front_impl;

template < typename Sig, typename... F, typename... B >
struct _sigs_front_impl< Sig, completion_signatures< F... >, completion_signatures< B... > >
{
        using type = completion_signatures< F..., B... >;
};

template < typename Sig, typename... F, typename... B, typename... S >
struct _sigs_front_impl<
    Sig,
    completion_signatures< F... >,
    completion_signatures< B... >,
    Sig,
    S... >
  : _sigs_front_impl< Sig, completion_signatures< F..., Sig >, completion_signatures< B... >, S... >
{
};

template < typename Sig, typename... F, typename... B, typename H, typename... S >
struct _sigs_front_impl< Sig, completion_signatures< F... >, completion_signatures< B... >, H, S... >
  : _sigs_front_impl< Sig, completion_signatures< F... >, completion_signatures< B..., H >, S... >
{
};

/// `Sigs` with every `Sig` in it moved to the front, the other signatures in their order.
template < typename Sig, typename Sigs >
struct _sigs_front;

template < typename Sig, typename... S >
struct _sigs_front< Sig, completion_signatures< S... > >
  : _sigs_front_impl< Sig, completion_signatures<>, completion_signatures<>, S... >
{
};

template < typename Sig, typename Sigs >
using _sigs_front_t = typename _sigs_front< Sig, Sigs >::type;

template < typename Sigs1, typename Sigs2 >
struct _sig_is_underset_of_impl;

template < typename... S1, typename... S2 >
struct _sig_is_underset_of_impl< completion_signatures< S1... >, completion_signatures< S2... > >
{
        static constexpr bool value = ( _contains_type< S1, S2... >::value && ... && true );
};

/// Sigs1 is compatible with Sigs2 if every signature in Sigs1 is also present in Sigs2.
template < typename Sigs1, typename Sigs2 >
concept _sig_is_underset_of = _sig_is_underset_of_impl< Sigs1, Sigs2 >::value;


template < typename O, typename... Ts >
struct _sigs_merge_impl;

template < typename... S1, typename S, typename... S2, typename... Ts >
        requires( !_contains_type< S, S1... >::value )
struct _sigs_merge_impl< completion_signatures< S1... >, completion_signatures< S, S2... >, Ts... >
  : _sigs_merge_impl< completion_signatures< S1..., S >, completion_signatures< S2... >, Ts... >
{
};

template < typename... S1, typename S, typename... S2, typename... Ts >
        requires( _contains_type< S, S1... >::value )
struct _sigs_merge_impl< completion_signatures< S1... >, completion_signatures< S, S2... >, Ts... >
  : _sigs_merge_impl< completion_signatures< S1... >, completion_signatures< S2... >, Ts... >
{
};

template < typename... S1, typename... Ts >
struct _sigs_merge_impl< completion_signatures< S1... >, completion_signatures<>, Ts... >
  : _sigs_merge_impl< completion_signatures< S1... >, Ts... >
{
};
template < typename... S1 >
struct _sigs_merge_impl< completion_signatures< S1... > >
{
        using type = completion_signatures< S1... >;
};

/// Helper to merge multiple lists of completion signatures into a single list that contains all
/// unique signatures from the input lists.
template < typename... S >
using _sigs_merge_t = typename _sigs_merge_impl< completion_signatures<>, S... >::type;

template < typename S, typename... Ts >
struct _sigs_append_impl;

template < typename... S, typename... Ts >
struct _sigs_append_impl< completion_signatures< S... >, Ts... >
{
        using type = completion_signatures< S..., Ts... >;
};

/// Helper to append a list of signatures to an existing list of completion signatures.
template < typename Sigs, typename... Ts >
using _sigs_append_t = typename _sigs_append_impl< Sigs, Ts... >::type;

template < typename S, typename... Ts >
struct _sigs_concat_impl;

template < typename... S >
struct _sigs_concat_impl< completion_signatures< S... > >
{
        using type = completion_signatures< S... >;
};

template < typename... S1, typename... S2, typename... Ts >
struct _sigs_concat_impl< completion_signatures< S1... >, completion_signatures< S2... >, Ts... >
  : _sigs_concat_impl< completion_signatures< S1..., S2... >, Ts... >
{
};

/// Helper to concatenate multiple lists of completion signatures into a single list that contains
/// all signatures from the input lists.
template < typename... Sigs >
using _sigs_concat_t = typename _sigs_concat_impl< completion_signatures<>, Sigs... >::type;

template < typename Tag, typename Sigs >
struct _filter_out;

template < typename Tag, typename... S >
struct _filter_out< Tag, completion_signatures< S... > >
{
        using type = _sigs_concat_t< std::conditional_t<
            _is_sig_of< Tag, S >,
            completion_signatures<>,
            completion_signatures< S > >... >;
};

/// `Sigs` without the completions of `Tag`, the others in their order.
template < typename Tag, typename Sigs >
using _filter_out_t = typename _filter_out< Tag, Sigs >::type;

/// The decayed arguments of each completion of `Tag` in `Sigs`, as
/// `_type_list< std::tuple< A... >... >` without duplicates.
template < typename Tag, typename Sigs >
using _decayed_args_of_t = typename _filter_map_tag<
    _type_list<>,
    Tag,
    _sigs_merge_t< _decay_sigs_t< Sigs > >,
    std::tuple >::type;

/// ------------------------------------------------------------------------------

/// Concept for stoppable tokens, requires that the type has stop_requested and stop_possible member
/// functions that return bool, is copyable, equality comparable, and swappable.
///
/// Stop tokens provide an API for checking if a stop has been requested, and if stopping is
/// possible. They are used in the environment to allow senders and receivers to cooperatively
/// handle cancellation of asynchronous operations.
template < class Token >
concept stoppable_token = requires( Token const tok ) {
        { tok.stop_requested() } noexcept -> std::same_as< bool >;
        { tok.stop_possible() } noexcept -> std::same_as< bool >;
        { Token( tok ) } noexcept;
} && std::copyable< Token > && std::equality_comparable< Token > && std::swappable< Token >;

/// Concept for unstoppable tokens, which are a special case of stoppable tokens that cannot be
/// stopped: their type alone says so, through a static `stop_possible()` that is a constant
/// `false`.
template < class Token >
concept unstoppable_token = stoppable_token< Token > && requires {
        requires std::bool_constant< !Token::stop_possible() >::value;
};

/// Concept for stoppable sources, requires that the type has get_token, stop_possible,
/// stop_requested, and request_stop member functions with appropriate signatures, and that the
/// token returned by get_token satisfies the stoppable_token concept.
///
/// Stop source provides stop_tokens and the source is used to signal that stop was requested.
template < class Source >
concept stoppable_source = requires( Source& src, Source const csrc ) {
        { csrc.get_token() } -> stoppable_token;
        { csrc.stop_possible() } noexcept -> std::same_as< bool >;
        { csrc.stop_requested() } noexcept -> std::same_as< bool >;
        { src.request_stop() } -> std::same_as< bool >;
};

/// In-place stop token, which is a simple implementation of a stoppable token that is designed to
/// be used in-place without dynamic memory allocation.
struct inplace_stop_token;

/// In-place stop callback, which is a callback that can be registered with an inplace_stop_token to
/// be invoked when a stop is requested. This allows for cooperative cancellation of asynchronous
/// operations without the need for dynamic memory allocation.
template < typename CallbackFn >
struct inplace_stop_callback;

struct inplace_stop_source;

struct _inplace_stop_callback_base : _fn_node
{
        /// What the function that runs the callback gets, to be cast to the derived type.
        using node_t = _fn_node;

        using _fn_node::_fn_node;

        /// Registers with `src`, or runs the callback at once when `src` has already been asked
        /// to stop. A null `src`, a token without a source, registers nothing.
        ECOR_NOINLINE inline void _register( inplace_stop_source const* src );

protected:
        ~_inplace_stop_callback_base() = default;
};

/// In-place stop source, which is a simple implementation of a stoppable source that is designed to
/// be used in-place without dynamic memory allocation. It maintains a list of registered callbacks
/// that are invoked when a stop is requested, allowing for cooperative cancellation of asynchronous
/// operations without the need for dynamic memory allocation.
struct inplace_stop_source
{
        inplace_stop_source() noexcept = default;

        inplace_stop_source( inplace_stop_source const& )            = delete;
        inplace_stop_source& operator=( inplace_stop_source const& ) = delete;

        /// Get the stop token associated with this stop source. The returned token can be used to
        /// check if a stop has been requested, and to register callbacks that will be invoked when
        /// a stop is requested.
        [[nodiscard]] inplace_stop_token get_token() const noexcept;

        /// Check if stopping is possible. For inplace_stop_source, this always returns true since
        /// it can always be stopped.
        [[nodiscard]] static bool stop_possible() noexcept
        {
                return true;
        }

        /// Check if a stop has been requested. This returns true if request_stop() has been called
        /// on this stop source, and false otherwise.
        [[nodiscard]] bool stop_requested() const noexcept
        {
                return _stopped;
        }

        /// Request a stop. This sets the internal state to indicate that a stop has been requested,
        /// and invokes all registered callbacks. Returns true if this call successfully requested a
        /// stop, or false if a stop had already been requested.
        ///
        /// A callback may destroy this source, itself and any other callback.
        bool request_stop()
        {
                if ( _stopped )
                        return false;
                _stopped = true;

                auto callbacks = std::move( _callbacks );
                while ( !callbacks.empty() ) {
                        auto& cb = callbacks.front();
                        callbacks.detach_front();
                        cb._call();
                }

                return true;
        }

private:
        bool _stopped = false;

        // XXX: veve oficially hates that standard requires this to be mutable
        mutable zll::ll_list< _inplace_stop_callback_base::node_t > _callbacks;

        template < typename CallbackFn >
        friend struct inplace_stop_callback;
        friend struct _inplace_stop_callback_base;
};

void _inplace_stop_callback_base::_register( inplace_stop_source const* src )
{
        if ( !src )
                return;
        if ( src->stop_requested() )
                _call();
        else
                src->_callbacks.link_back( *this );
}

struct inplace_stop_token
{
        inplace_stop_token() noexcept = default;

        /// Check if a stop has been requested. This returns true if the associated stop source has
        /// had request_stop() called on it, and false otherwise. If this token is not associated
        /// with a stop source, this returns false.
        [[nodiscard]] bool stop_requested() const noexcept
        {
                return _source && _source->stop_requested();
        }

        /// Check if stopping is possible. This returns true if this token is associated with a stop
        /// source, and false otherwise. If this token is not associated with a stop source, this
        /// returns false since there is no source to request a stop from.
        [[nodiscard]] constexpr bool stop_possible() const noexcept
        {
                return _source != nullptr;
        }

        /// Equality comparison operators, two inplace_stop_tokens are equal if they are associated
        /// with the same stop source (or both are not associated with any stop source).
        friend bool
        operator==( inplace_stop_token const& lhs, inplace_stop_token const& rhs ) noexcept
        {
                return lhs._source == rhs._source;
        }

        /// Inequality comparison operator, defined in terms of operator==.
        friend bool
        operator!=( inplace_stop_token const& lhs, inplace_stop_token const& rhs ) noexcept
        {
                return lhs._source != rhs._source;
        }

        template < typename CallbackFn >
        using callback_type = inplace_stop_callback< CallbackFn >;

private:
        inplace_stop_source const* _source = nullptr;

        inplace_stop_token( inplace_stop_source const* source ) noexcept
          : _source( source )
        {
        }

        friend struct inplace_stop_source;

        template < typename CallbackFn >
        friend struct inplace_stop_callback;
};

inline inplace_stop_token inplace_stop_source::get_token() const noexcept
{
        return inplace_stop_token{ this };
}

/// In-place stop callback, which is a callback that can be registered with an inplace_stop_token to
/// be invoked when a stop is requested. This allows for cooperative cancellation of asynchronous
/// operations without the need for dynamic memory allocation. The callback is constructed with a
/// stop token and an initializer for the callback function. If the stop token is already in a
/// stopped state when the callback is constructed, the callback function is invoked immediately.
///
/// The callback is automatically unlinked from the stop source when it is destroyed, ensuring that
/// it will not be invoked after it has been destroyed. The callback function is stored in-place
/// within the callback object, allowing for efficient storage without dynamic memory allocation.
///
template < typename CallbackFn >
struct inplace_stop_callback final : _inplace_stop_callback_base
{
        template < typename Initializer >
        explicit inplace_stop_callback( inplace_stop_token st, Initializer&& init ) noexcept(
            std::is_nothrow_constructible_v< CallbackFn, Initializer > &&
            std::is_nothrow_invocable_v< CallbackFn > )
          : _inplace_stop_callback_base( &_run )
          , _callback_fn( (Initializer&&) init )
        {
                _register( st._source );
        }

        inplace_stop_callback( inplace_stop_callback&& )                 = delete;
        inplace_stop_callback( inplace_stop_callback const& )            = delete;
        inplace_stop_callback& operator=( inplace_stop_callback&& )      = delete;
        inplace_stop_callback& operator=( inplace_stop_callback const& ) = delete;

        static void _run( _inplace_stop_callback_base::node_t& self )
        {
                ( (CallbackFn&&) static_cast< inplace_stop_callback& >( self )._callback_fn )();
        }

private:
        CallbackFn _callback_fn;
};

template < typename CallbackFn >
inplace_stop_callback( inplace_stop_token, CallbackFn ) -> inplace_stop_callback< CallbackFn >;

/// Never stop token, which is a simple implementation of an unstoppable token that can be used as a
/// default stop token in environments where stopping is not supported or needed. This token always
/// reports that stopping is not possible and that a stop has not been requested, and its callback
/// type is a no-op callback that does nothing when invoked.
struct never_stop_token
{
        struct cb_type
        {
                explicit cb_type( never_stop_token /*token*/, auto&& /*cb*/ ) noexcept
                {
                }
        };

public:
        template < class >
        using callback_type = cb_type;

        static constexpr bool stop_requested() noexcept
        {
                return false;
        }
        static constexpr bool stop_possible() noexcept
        {
                return false;
        }

        bool operator==( never_stop_token const& ) const = default;
};

struct get_stop_token_t
{
        template < typename T >
        decltype( auto ) operator()( T const& env ) const noexcept
        {
                static constexpr bool v = requires( get_stop_token_t t ) {
                        { env.query( t ) };
                };  // namespace ecor
                if constexpr ( v )
                        return env.query( *this );
                else
                        return never_stop_token{};
        }
};
/// CPO for getting the stop token from the environment. If the environment does not have a stop
/// token, returns a never_stop_token that cannot be stopped.
inline constexpr get_stop_token_t get_stop_token{};

/// The stop token type that `get_stop_token` gives for an environment of type `Env`.
template < typename Env >
using _stop_token_of_t =
    std::remove_cvref_t< decltype( get_stop_token( std::declval< Env const& >() ) ) >;

/// A minimal environment that carries a stop token and satisfies `get_stop_token` queries.
/// `Token` may be a value type or a reference type — e.g. `inplace_stop_token` or
/// `inplace_stop_token&`. Using a reference avoids copying and reflects live token state.
template < typename Token = inplace_stop_token >
struct stop_token_env
{
        Token _token;

        [[nodiscard]] decltype( auto ) query( get_stop_token_t /*tag*/ ) const noexcept
        {
                return _token;
        }
};

/// ------------------------------------------------------------------------------

/// List node that links itself into `list`, which must still exist when `_link()` is called.
/// Not a template, so that all entry types share one `_link()`.
struct _ll_link : zll::ll_base< _ll_link >
{
        explicit _ll_link( zll::ll_list< _ll_link >& list ) noexcept
          : _list( list )
        {
        }

        _ll_link( _ll_link&& ) noexcept = default;

        ECOR_NOINLINE void _link() noexcept
        {
                _list.link_back( *this );
        }

        /// Does nothing when it is not in the list.
        void _unlink() noexcept
        {
                zll::detach( *this );
        }

protected:
        ~_ll_link() = default;

        zll::ll_list< _ll_link >& _list;
};

template < typename E >
using _ll_entry_list = _typed_list< E, _ll_link >;

/// Internal base for all linked-list entry types.
/// `D` is the payload data type; `Sigs` is `completion_signatures<...>`.
/// `_ll_link` stays the first base, at the entry's own address, so that `start()` hands
/// `_link()` the address its caller already holds.
template < typename D, typename Sigs >
struct _ll_entry;

template < typename D, _op_signature... S >
struct _ll_entry< D, completion_signatures< S... > > : _ll_link, _vtable_mixin< S... >
{
        static constexpr bool has_get_stopped = _contains_type< get_stopped_t(), S... >::value;
        using completion_signatures =
            _filter_basic_signatures_t< ecor::completion_signatures< S... > >;

        ECOR_NO_UNIQUE_ADDRESS D data;

        template < typename Derived >
        _ll_entry( _tag< Derived > /*derived*/, D d, zll::ll_list< _ll_link >& list ) noexcept(
            std::is_nothrow_move_constructible_v< D > )
          : _ll_link( list )
          , _vtable_mixin< S... >( _tag< Derived >{} )
          , data( (D&&) d )
        {
        }

        template < typename... Args >
        void set_value( Args&&... args )
        {
                this->_set_value( (Args&&) args... );
        }

        template < typename E >
        void set_error( E&& e )
        {
                this->_set_error( (E&&) e );
        }

        void set_stopped()
        {
                this->_set_stopped();
        }
};

/// Linked-list entry node with explicit completion signatures.
/// `T` is the payload data type. Use `unit` when no payload is needed.
/// `S...` are completion signatures. May include `get_stopped_t()` to enable stop-polling.
template < typename T, _op_signature... S >
struct ll_entry : _ll_entry< T, completion_signatures< S... > >
{
        using _base = _ll_entry< T, completion_signatures< S... > >;
        using _base::_base;
};

/// Descriptor specialisation: when `D` satisfies `event_descriptor`, signatures come from
/// `D::completion_signatures`.  The single-argument form `ll_entry<D>` keeps error messages short.
template < event_descriptor D >
struct ll_entry< D > : _ll_entry< D, typename D::completion_signatures >
{
        using _base = _ll_entry< D, typename D::completion_signatures >;
        using _base::_base;
};

/// Operation state for list-based senders. This is the type of the object that is linked into the
/// list of the scheduler, and contains the receiver and the vtable for dispatching the completion
/// signals to the receiver.
template < typename R, typename T, _op_signature... S >
struct _ll_op : ll_entry< T, S... >
{
        using operation_state_concept = operation_state_t;

        _ll_op( T data, zll::ll_list< _ll_link >& list, R receiver ) noexcept(
            std::is_nothrow_move_constructible_v< R > && std::is_nothrow_move_constructible_v< T > )
          : ll_entry< T, S... >( _tag< _ll_op >{}, (T&&) data, list )
          , _r( std::move( receiver ) )
        {
        }

        // Forward vtable-dispatched calls to the receiver.  These explicit methods disambiguate
        // from ll_entry's identically-named helpers (which route back through the vtable).
        template < typename... Args >
        void set_value( Args&&... args )
        {
                _r.set_value( (Args&&) args... );
        }

        template < typename Err >
        void set_error( Err&& e )
        {
                _r.set_error( (Err&&) e );
        }

        void set_stopped()
        {
                _r.set_stopped();
        }

        void start() noexcept
        {
                this->_link();
        }

        [[nodiscard]] constexpr bool get_stopped() const noexcept
        {
                if constexpr ( ll_entry< T, S... >::has_get_stopped )
                        return get_stop_token( get_env( _r ) ).stop_requested();
                else
                        return false;
        }

private:
        ECOR_NO_UNIQUE_ADDRESS R _r;
};

/// Skew-heap node of every `seq_source` entry with key type `K`, holding the key.
template < typename K >
struct _sh_link : zll::sh_base< _sh_link< K > >
{
        template < typename KK >
                requires( std::constructible_from< K, KK > )
        explicit _sh_link( KK&& k ) noexcept( std::is_nothrow_constructible_v< K, KK > )
          : key( (KK&&) k )
        {
        }

        constexpr bool operator<( _sh_link const& o ) const
            noexcept( noexcept( std::declval< K const& >() < std::declval< K const& >() ) )
        {
                return key < o.key;
        }

        K key;

protected:
        ~_sh_link() = default;
};

/// Internal base for all skew-heap entry types.
/// `K` is the ordering key; `D` is the payload; `Sigs` is `completion_signatures<...>`.
template < typename K, typename D, typename Sigs >
struct _sh_entry;

template < typename K, typename D, _op_signature... S >
struct _sh_entry< K, D, completion_signatures< S... > > : _sh_link< K >, _vtable_mixin< S... >
{
        static constexpr bool has_get_stopped = _contains_type< get_stopped_t(), S... >::value;
        using completion_signatures =
            _filter_basic_signatures_t< ecor::completion_signatures< S... > >;

        ECOR_NO_UNIQUE_ADDRESS D data;

        template < typename Derived, typename KK, typename DD >
        _sh_entry( KK&& k, DD&& d, _tag< Derived > /*derived*/ ) noexcept(
            std::is_nothrow_constructible_v< K, KK > && std::is_nothrow_constructible_v< D, DD > )
          : _sh_link< K >( (KK&&) k )
          , _vtable_mixin< S... >{ _tag< Derived >{} }
          , data( (DD&&) d )
        {
        }

        template < typename... Args >
        void set_value( Args&&... args )
        {
                this->_set_value( (Args&&) args... );
        }

        template < typename E >
        void set_error( E&& e )
        {
                this->_set_error( (E&&) e );
        }

        void set_stopped()
        {
                this->_set_stopped();
        }
};


/// Skew-heap entry node with explicit completion signatures.
/// `K` is the ordering key, `T` the payload (`unit` for no-data sources), `S...` the signatures.
/// May include `get_stopped_t()` to enable stop-polling in `seq_source::query_next()`.
template < typename K, typename T, _op_signature... S >
struct seq_entry : _sh_entry< K, T, completion_signatures< S... > >
{
        using _base = _sh_entry< K, T, completion_signatures< S... > >;
        using _base::_base;
};

/// Descriptor specialisation: signatures (filtered, no `get_stopped_t()`) come from
/// `D::completion_signatures`.  The two-argument form `seq_entry<K, D>` keeps error messages short.
template < typename K, event_descriptor D >
struct seq_entry< K, D > : _sh_entry< K, D, typename D::completion_signatures >
{
        using _base = _sh_entry< K, D, typename D::completion_signatures >;
        using _base::_base;
};

/// Operation state for skew heap-based senders. This is the type of the object that is linked into
/// the skew heap of the scheduler, and contains the receiver, the key for ordering in the heap, and
/// the vtable for dispatching the completion signals to the receiver.
template < typename R, typename K, typename T, _op_signature... S >
struct _sh_op : seq_entry< K, T, S... >
{
        using operation_state_concept = operation_state_t;

        ECOR_NO_UNIQUE_ADDRESS R _r;

        template < typename... Args >
        void set_value( Args&&... args )
        {
                _r.set_value( (Args&&) args... );
        }

        template < typename Err >
        void set_error( Err&& e )
        {
                _r.set_error( (Err&&) e );
        }

        void set_stopped()
        {
                _r.set_stopped();
        }

        [[nodiscard]] constexpr bool get_stopped() const noexcept
        {
                if constexpr ( seq_entry< K, T, S... >::has_get_stopped )
                        return get_stop_token( get_env( _r ) ).stop_requested();
                else
                        return false;
        }

        template < typename KK, typename TT >
        _sh_op( auto& heap, KK&& key, TT&& val, R receiver ) noexcept(
            std::is_nothrow_move_constructible_v< R > && std::is_nothrow_constructible_v< K, KK > &&
            std::is_nothrow_constructible_v< T, TT > )
          : seq_entry< K, T, S... >( (KK&&) key, (TT&&) val, _tag< _sh_op >{} )
          , _r( std::move( receiver ) )
          , _heap( heap )
        {
        }

        void start() noexcept
        {
                _heap.link( *this );
        }

private:
        zll::sh_heap< _sh_link< K > >& _heap;
};

// ---------------------------------------------------------------------------

/// Sender type for linked-list-based schedulers. This is the type returned by the schedule()
/// function of a linked-list-based scheduler, and contains a reference to the list of the
/// scheduler and the data value to store in the entry.
/// `T` is the payload type (`unit` for no-data sources), or an `event_descriptor` (single-arg).
/// `S...` are optional explicit completion signatures (override descriptor sigs when provided).
template < typename T, _op_signature... S >
struct _ll_sender
{
        using sender_concept = sender_t;
        using entry_type     = ll_entry< T, S... >;

        _ll_sender( T&& val, _ll_entry_list< ll_entry< T, S... > >& ll ) noexcept(
            std::is_nothrow_move_constructible_v< T > )
          : _val( (T&&) val )
          , _ll( ll )
        {
        }

        using completion_signatures = typename entry_type::completion_signatures;

        template < receiver R >
        _ll_op< R, T, S... > connect( R receiver ) noexcept(
            std::is_nothrow_move_constructible_v< R > && std::is_nothrow_move_constructible_v< T > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for the sender's completion signatures" );
                return { (T&&) _val, _ll.links(), std::move( receiver ) };
        }

private:
        ECOR_NO_UNIQUE_ADDRESS T               _val;
        _ll_entry_list< ll_entry< T, S... > >& _ll;
};

/// Sender type for skew-heap-based schedulers. This is the type returned by the schedule() function
/// of a skew-heap-based scheduler, and contains a reference to the heap of the scheduler, the key
/// for ordering in the heap, and an optional data payload stored in the entry.
/// `K` is the key type, `T` is the payload type (`unit` for no-data sources), `S...` are the
/// completion signatures.
template < typename K, typename T, _op_signature... S >
struct _sh_sender
{
        using sender_concept        = sender_t;
        using entry_type            = seq_entry< K, T, S... >;
        using completion_signatures = typename entry_type::completion_signatures;

        _sh_sender( K&& key, T&& val, zll::sh_heap< _sh_link< K > >& sh ) noexcept(
            std::is_nothrow_move_constructible_v< K > && std::is_nothrow_move_constructible_v< T > )
          : _key( (K&&) key )
          , _val( (T&&) val )
          , _sh( sh )
        {
        }

        template < receiver R >
        _sh_op< R, K, T, S... > connect( this auto&& self, R receiver ) noexcept(
            std::is_nothrow_move_constructible_v< K > &&
            std::is_nothrow_move_constructible_v< T > && std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for the sender's completion signatures" );
                static constexpr bool is_rval = std::is_rvalue_reference_v< decltype( self ) >;
                return {
                    self._sh,
                    static_cast< std::conditional_t< is_rval, K&&, K& > >( self._key ),
                    static_cast< std::conditional_t< is_rval, T&&, T& > >( self._val ),
                    std::move( receiver ) };
        }

private:
        K                              _key;
        ECOR_NO_UNIQUE_ADDRESS T       _val;
        zll::sh_heap< _sh_link< K > >& _sh;
};


/// General-purpose linked-list source.
///
/// `T`   — payload data type embedded in each entry (`unit` for no-data use-cases). For a
///          reference type `U&` the entry refers to the object passed to `schedule()`, which
///          must outlive the operation state; `schedule()` then takes no temporaries.
/// `S...` — completion signatures. May include `get_stopped_t()` to enable stop-polling
///          at dequeue time (see `query_next()`).
///
/// Entries are added to the back of the list (FIFO) when their op-state is `start()`-ed.
/// Use `ecor::broadcast()` to dispatch all pending entries at once (snapshot-at-call-time
/// semantics), or call `query_next()` / `query_next_unchecked()` for single-entry or
/// custom dispatch strategies. When ordering by a key (e.g. a timestamp or deadline) is
/// needed, reach for `seq_source` instead.
///
template < typename T, _op_signature... S >
struct ll_source
{
        using sender_type                     = _ll_sender< T, S... >;
        using entry_type                      = ll_entry< T, S... >;
        static constexpr bool has_get_stopped = entry_type::has_get_stopped;

        /// Whether `schedule()` takes its payload by value: for a reference, scalar or empty `T`.
        /// Any other is taken by reference, which keeps the call sites smaller; the sender holds
        /// its own `T` either way.
        static constexpr bool _payload_by_value =
            std::is_reference_v< T > || std::is_scalar_v< T > || std::is_empty_v< T >;

        /// Schedule a new receiver with this source, with `val` as the payload of its entry,
        /// `T{}` when omitted.
        _ll_sender< T, S... >
        schedule( T val = T{} ) noexcept( std::is_nothrow_move_constructible_v< T > )
                requires( _payload_by_value )
        {
                return { (T&&) val, _ll };
        }

        _ll_sender< T, S... > schedule() noexcept( noexcept( _ll_sender< T, S... >{ T{}, _ll } ) )
                requires( !_payload_by_value )
        {
                return { T{}, _ll };
        }

        _ll_sender< T, S... >
        schedule( T&& val ) noexcept( std::is_nothrow_move_constructible_v< T > )
                requires( !_payload_by_value )
        {
                return { (T&&) val, _ll };
        }

        _ll_sender< T, S... >
        schedule( T const& val ) noexcept( noexcept( _ll_sender< T, S... >{ T( val ), _ll } ) )
                requires( !_payload_by_value && std::is_copy_constructible_v< T > )
        {
                return { T( val ), _ll };
        }

        /// Returns `true` if no receivers are currently pending.
        [[nodiscard]] bool empty() const noexcept
        {
                return _ll.empty();
        }

        /// Peek at the front pending entry without removing it.
        /// Precondition: `!empty()` — behaviour is undefined if the source is empty.
        [[nodiscard]] ll_entry< T, S... >& front() noexcept
        {
                return _ll.front();
        }

        /// Transfer all pending entries out of this source into a snapshot list, leaving
        /// the source empty. Entries added to the source *after* this call are not included
        /// in the returned list, which offers `empty()`, `front()`, `take_front()` and
        /// `link_back()`.
        [[nodiscard]] _ll_entry_list< ll_entry< T, S... > > take_all() noexcept
        {
                return std::move( _ll );
        }

        /// Remove and return the next pending entry for the caller to complete. Returns `nullptr`
        /// if the queue is empty.
        ///
        /// When `get_stopped_t()` is in `S...`, consecutive stopped entries are drained from the
        /// front: each front entry whose stop token is triggered is completed with `set_stopped()`
        /// and removed, until the front entry is live or the queue is empty. Only entries that
        /// surface at the front are examined; `drain_stopped()` reaches the others. Use
        /// `query_next_unchecked()` to bypass this.
        [[nodiscard]] ll_entry< T, S... >* query_next()
        {
                if constexpr ( has_get_stopped )
                        while ( !_ll.empty() && _ll.front()._get_stopped() )
                                _ll.take_front()._set_stopped();
                if ( _ll.empty() )
                        return nullptr;
                return &_ll.take_front();
        }

        /// Remove and return the front entry unconditionally, without checking stop tokens.
        /// Returns `nullptr` if the queue is empty.
        [[nodiscard]] ll_entry< T, S... >* query_next_unchecked() noexcept
        {
                if ( _ll.empty() )
                        return nullptr;
                return &_ll.take_front();
        }

        /// Complete with `set_stopped()` every entry whose stop token is triggered, wherever it
        /// sits, in FIFO order, and return how many it completed. Live entries keep their order.
        /// Every stopped entry is unlinked before the first completes, so a completion may start
        /// a new entry on this source, which waits for a later call, request a stop on a pending
        /// one, which the next call completes, or destroy an entry this call has not completed
        /// yet, which it then skips.
        std::size_t drain_stopped()
                requires( has_get_stopped )
        {
                _ll_entry_list< ll_entry< T, S... > > stopped;
                auto&                                 links = _ll.links();
                for ( auto it = links.begin(); it != links.end(); ) {
                        auto& e = static_cast< ll_entry< T, S... >& >( *it );
                        ++it;
                        if ( e._get_stopped() )
                                stopped.link_back( e );
                }
                std::size_t n = 0;
                for ( ; !stopped.empty(); ++n )
                        stopped.take_front()._set_stopped();
                return n;
        }

private:
        _ll_entry_list< ll_entry< T, S... > > _ll;
};


/// Dispatch all pending entries from `src` to `f` in FIFO order.
///
/// Only entries present at the moment of the call are dispatched — entries added by
/// `f` (or by coroutines that resume during dispatch) are deferred to the next call,
/// preserving the original behaviour of a one-shot broadcast.
///
/// When `get_stopped_t()` is in `S...`, entries whose stop token is already triggered
/// are completed with `set_stopped()` and skipped (not passed to `f`).
///
/// `f` is called as `f(entry)` where `entry` is an `ll_entry<T,S...>&`.
/// Returns the number of live entries dispatched.
template < typename T, _op_signature... S, typename F >
std::size_t broadcast( ll_source< T, S... >& src, F&& f )
{
        auto        snapshot = src.take_all();
        std::size_t count    = 0;
        while ( !snapshot.empty() ) {
                auto& e = snapshot.take_front();
                if constexpr ( ll_source< T, S... >::has_get_stopped ) {
                        if ( e._get_stopped() ) {
                                e._set_stopped();
                                continue;
                        }
                }
                f( e );
                ++count;
        }
        return count;
}

/// Keyed source that implements a scheduler that allows multiple receivers to be scheduled with the
/// same completion signatures, and processes them in order based on a key provided at scheduling
/// time. The key is used to order the scheduled receivers in a min-heap, and the completion signal
/// is always delivered to the receiver with the smallest key first.
///
/// `K`   — key type used for ordering (e.g. a timestamp or priority).
/// `T`   — payload data type embedded in each entry (`unit` for no-data use-cases).
///
/// With a reference type `U&` as `K` or `T`, the entry refers to the object passed to
/// `schedule()`, which must outlive the operation state, and `schedule()` takes no temporaries.
/// A referred key must keep its order while the entry is pending.
/// `S...` — completion signatures.
///
/// Use `seq_source` when you need priority-ordered delivery (e.g. by timestamp or deadline)
/// among multiple subscribers. It is the natural next step after `ll_source` in a reactor
/// loop once ordering by a key becomes important.
///
template < typename K, typename T, _op_signature... S >
struct seq_source
{
        using sender_type                     = _sh_sender< K, T, S... >;
        using entry_type                      = seq_entry< K, T, S... >;
        static constexpr bool has_get_stopped = entry_type::has_get_stopped;

        /// Schedule a new entry with this source, using `key` for heap ordering and `val` as the
        /// payload stored in the entry, `T{}` when omitted.
        _sh_sender< K, T, S... >
        schedule( K key ) noexcept( noexcept( _sh_sender< K, T, S... >{ (K&&) key, T{}, _sh } ) )
        {
                return { (K&&) key, T{}, _sh };
        }

        _sh_sender< K, T, S... > schedule( K key, T&& val ) noexcept(
            noexcept( _sh_sender< K, T, S... >{ (K&&) key, (T&&) val, _sh } ) )
        {
                return { (K&&) key, (T&&) val, _sh };
        }

        _sh_sender< K, T, S... > schedule( K key, T const& val ) noexcept(
            noexcept( _sh_sender< K, T, S... >{ (K&&) key, T( val ), _sh } ) )
                requires( !std::is_reference_v< T > )
        {
                return { (K&&) key, T( val ), _sh };
        }

        /// Returns `true` if no receivers are currently pending.
        [[nodiscard]] bool empty() const noexcept
        {
                return _sh.empty();
        }

        /// Peek at the min-key entry without removing it.
        /// Precondition: `!empty()` — behaviour is undefined if the source is empty.
        [[nodiscard]] seq_entry< K, T, S... > const& front() const noexcept
        {
                return static_cast< seq_entry< K, T, S... > const& >( *_sh.top() );
        }

        /// Peek at the min-key entry without removing it (non-const overload).
        /// Precondition: `!empty()` — behaviour is undefined if the source is empty.
        [[nodiscard]] seq_entry< K, T, S... >& front() noexcept
        {
                return _entry( *_sh.top() );
        }

        /// Remove and return the min-key entry for the caller to complete. Returns `nullptr`
        /// if the heap is empty.
        ///
        /// When `get_stopped_t()` is in the effective signatures (via explicit `S...` or a
        /// descriptor's `completion_signatures`), consecutive stopped entries are drained from
        /// the top: each top (min-key) entry whose stop token is triggered is completed with
        /// `set_stopped()` and removed, until the top entry is live or the heap is empty. Only
        /// entries that surface at the top are examined; `drain_stopped()` reaches the others.
        /// Use `query_next_unchecked()` to bypass.
        [[nodiscard]] seq_entry< K, T, S... >* query_next()
        {
                if constexpr ( has_get_stopped )
                        while ( !_sh.empty() && _entry( *_sh.top() )._get_stopped() )
                                _entry( _sh.take() )._set_stopped();
                if ( _sh.empty() )
                        return nullptr;
                return &_entry( _sh.take() );
        }

        /// Remove and return the min-key entry unconditionally, without checking stop tokens.
        /// Returns `nullptr` if the heap is empty.
        [[nodiscard]] seq_entry< K, T, S... >* query_next_unchecked() noexcept
        {
                if ( _sh.empty() )
                        return nullptr;
                return &_entry( _sh.take() );
        }

        /// Complete with `set_stopped()` every entry whose stop token is triggered, wherever it
        /// sits in the heap, in no particular order, and return how many it completed. Live entries
        /// stay. Every stopped entry is unlinked before the first completes, so a completion may
        /// start a new entry on this source, which waits for a later call, request a stop on a
        /// pending one, which the next call completes, or destroy an entry this call has not
        /// completed yet, which it then skips.
        std::size_t drain_stopped()
                requires( has_get_stopped )
        {
                auto        stopped = _sh.extract_if( []( _sh_link< K >& l ) {
                        return _entry( l )._get_stopped();
                } );
                std::size_t n       = 0;
                for ( ; !stopped.empty(); ++n )
                        _entry( stopped.take() )._set_stopped();
                return n;
        }

private:
        /// Every source with key type `K` shares the heap's node type, but this heap holds only
        /// this source's entries, so the downcast is sound.
        static seq_entry< K, T, S... >& _entry( _sh_link< K >& l ) noexcept
        {
                return static_cast< seq_entry< K, T, S... >& >( l );
        }

        zll::sh_heap< _sh_link< K > > _sh;
};


// ------------------------------------------------------------------------------


/// Scheduler concept tag, used for marking types as schedulers.
struct scheduler_tag
{
};

struct _schedule_t
{
        template < typename Sch >
                requires requires( Sch&& sch ) {
                        { ( (Sch&&) sch ).schedule() } -> sender;
                }
        ECOR_FORCE_INLINE auto operator()( Sch&& sch ) const
            noexcept( noexcept( ( (Sch&&) sch ).schedule() ) )
        {
                return ( (Sch&&) sch ).schedule();
        }
};
/// P2300's `schedule`: a sender that completes with `set_value()` on the execution resource of the
/// scheduler `sch`.
///
/// Usage: `ecor::schedule( ctx.core.sched() ) | ecor::then( [] { step(); } )`
inline constexpr _schedule_t schedule{};

/// The forward progress guarantee of the execution agents a scheduler creates, [intro.progress].
enum class forward_progress_guarantee
{
        /// An agent eventually makes progress, whatever the other agents do.
        concurrent,
        /// As `concurrent`, but only once the agent has executed its first step.
        parallel,
        /// An agent may never make progress: it must not block waiting for another one.
        weakly_parallel
};

struct get_forward_progress_guarantee_t : _query_object< get_forward_progress_guarantee_t >
{
};
/// CPO for getting the `forward_progress_guarantee` of a scheduler.
inline constexpr get_forward_progress_guarantee_t get_forward_progress_guarantee{};

/// Concept for schedulers: copyable handles to an execution resource, equal only if they name the
/// same one.
template < typename T >
concept scheduler =
    std::derived_from< typename std::remove_cvref_t< T >::scheduler_concept, scheduler_tag > &&
    requires( T&& sch ) {
            { schedule( (T&&) sch ) } -> sender;
            { get_forward_progress_guarantee( sch ) } -> std::same_as< forward_progress_guarantee >;
    } && std::equality_comparable< std::remove_cvref_t< T > > &&
    std::copyable< std::remove_cvref_t< T > >;

/// The sender that `schedule()` returns for an lvalue `Sch`.
template < typename Sch >
using _schedule_type = decltype( ecor::schedule( std::declval< Sch& >() ) );

template < typename T >
struct _is_scheduler : std::bool_constant< scheduler< T > >
{
};

struct get_scheduler_t : _query_object< get_scheduler_t, _is_scheduler >
{
};
/// CPO for getting the scheduler an environment offers for new work.
inline constexpr get_scheduler_t get_scheduler{};

struct get_start_scheduler_t : _query_object< get_start_scheduler_t, _is_scheduler >
{
};
/// CPO for getting the scheduler that an operation whose receiver has this environment is started
/// on.
inline constexpr get_start_scheduler_t get_start_scheduler{};

struct get_delegation_scheduler_t : _query_object< get_delegation_scheduler_t, _is_scheduler >
{
};
/// CPO for getting a scheduler that runs work on behalf of whoever waits for it.
inline constexpr get_delegation_scheduler_t get_delegation_scheduler{};

template < typename T >
concept _completion_tag = std::same_as< T, set_value_t > || std::same_as< T, set_error_t > ||
                          std::same_as< T, set_stopped_t >;

/// CPO for getting the scheduler on which the sender `s` completes with `Tag`, for a receiver with
/// the environment `env`: `get_completion_scheduler< set_value_t >( get_env( s ), env )`. Works
/// without `env` where the answer does not depend on it, and is not callable where the sender does
/// not know. With `env`, a scheduler that does not answer is its own completion scheduler.
template < _completion_tag Tag >
struct get_completion_scheduler_t
{
        template < typename Q, typename... Env >
                requires(
                    _try_queryable< Q, get_completion_scheduler_t, Env... > ||
                    (sizeof...( Env ) > 0 && scheduler< Q >) )
        auto operator()( Q const& q, Env const&... env ) const noexcept
        {
                if constexpr ( _try_queryable< Q, get_completion_scheduler_t, Env... > )
                        return _resolve( _try_query( q, *this, env... ), env... );
                else
                        return q;
        }

private:
        /// Follows the value completion schedulers from `sch` to one that is its own.
        template < typename Sch, typename... Env >
        static auto _resolve( Sch sch, Env const&... env ) noexcept
        {
                static_assert( scheduler< Sch >, "The answer to the query has a wrong type" );
                using query_t = get_completion_scheduler_t< set_value_t >;
                if constexpr ( !_try_queryable< Sch, query_t, Env... > ) {
                        return sch;
                } else {
                        auto next = _try_query( sch, query_t{}, env... );
                        if constexpr ( std::same_as< decltype( next ), Sch > ) {
                                while ( !( next == sch ) ) {
                                        sch  = std::move( next );
                                        next = _try_query( sch, query_t{}, env... );
                                }
                                return sch;
                        } else {
                                return _resolve( std::move( next ), env... );
                        }
                }
        }
};
template < _completion_tag Tag >
inline constexpr get_completion_scheduler_t< Tag > get_completion_scheduler{};

/// The attributes of a sender that completes with `Tag` inside `start()`: on the scheduler of the
/// receiver's environment.
template < typename Tag >
struct _inline_attrs
{
        template < typename Env >
                requires std::invocable< get_scheduler_t, Env const& >
        [[nodiscard]] auto
        query( get_completion_scheduler_t< Tag > /*tag*/, Env const& env ) const noexcept
        {
                return get_scheduler( env );
        }
};

// ------------------------------------------------------------------------------

template < typename T >
struct _just_error
{
        using sender_concept = sender_t;

        T err;

        template < receiver R >
        struct _op
        {
                using operation_state_concept = operation_state_t;

                T err;
                R receiver;

                void start()
                {
                        receiver.set_error( std::move( err ) );
                }
        };

        template < receiver R >
        auto connect( R receiver ) && noexcept(
            std::is_nothrow_move_constructible_v< T > && std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    receiver_for< R, _just_error< T > >,
                    "Receiver does not satisfy the requirements for the sender's completion signatures" );
                return _op{ std::move( err ), std::move( receiver ) };
        }

        /// Copies the error, so the sender can be connected again.
        template < receiver R >
                requires( std::is_copy_constructible_v< T > )
        auto connect( R receiver ) const& noexcept(
            std::is_nothrow_copy_constructible_v< T > && std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    receiver_for< R, _just_error< T > >,
                    "Receiver does not satisfy the requirements for the sender's completion signatures" );
                return _op{ err, std::move( receiver ) };
        }

        /// Completes where it is started already.
        [[nodiscard]] _just_error
        affine() && noexcept( std::is_nothrow_move_constructible_v< _just_error > )
        {
                return std::move( *this );
        }

        [[nodiscard]] static _inline_attrs< set_error_t > get_env() noexcept
        {
                return {};
        }

        using completion_signatures = ecor::completion_signatures< set_error_t( T ) >;
};

/// Returns a sender that completes with the given error. The sender returned by this function has a
/// single completion signature of set_error_t( T ), where T is the type of the error passed to the
/// function. When connected to a receiver and started, the sender will immediately complete by
/// calling set_error on the receiver with the error passed to this function.
template < typename T >
_just_error< T > just_error( T err )
{
        return _just_error< T >{ std::move( err ) };
}

template < typename... Ts >
struct _just_value
{
        using sender_concept = sender_t;

        std::tuple< Ts... > _vals;

        template < receiver R >
        struct _op
        {
                using operation_state_concept = operation_state_t;

                std::tuple< Ts... > _vals;
                R                   _receiver;

                void start()
                {
                        std::apply(
                            [&]( auto&&... args ) {
                                    _receiver.set_value( std::move( args )... );
                            },
                            std::move( _vals ) );
                }
        };

        template < receiver R >
        auto connect( R receiver ) && noexcept(
            std::is_nothrow_move_constructible_v< R > &&
            ( std::is_nothrow_move_constructible_v< Ts > && ... ) )
        {
                static_assert(
                    receiver_for< R, _just_value >,
                    "Receiver does not satisfy the requirements for just()'s completion signatures" );
                return _op< R >{ std::move( _vals ), std::move( receiver ) };
        }

        /// Copies the values, so the sender can be connected again.
        template < receiver R >
                requires( std::is_copy_constructible_v< Ts > && ... )
        auto connect( R receiver ) const& noexcept(
            std::is_nothrow_move_constructible_v< R > &&
            ( std::is_nothrow_copy_constructible_v< Ts > && ... ) )
        {
                static_assert(
                    receiver_for< R, _just_value >,
                    "Receiver does not satisfy the requirements for just()'s completion signatures" );
                return _op< R >{ _vals, std::move( receiver ) };
        }

        /// Completes where it is started already.
        [[nodiscard]] _just_value
        affine() && noexcept( std::is_nothrow_move_constructible_v< _just_value > )
        {
                return std::move( *this );
        }

        [[nodiscard]] static _inline_attrs< set_value_t > get_env() noexcept
        {
                return {};
        }

        using completion_signatures = ecor::completion_signatures< set_value_t( Ts... ) >;
};

/// Returns a sender that immediately completes with set_value(values...) when started.
/// Mirrors std::execution::just: stores the given values and delivers them to the receiver's
/// set_value when the operation is started. With no arguments, completes with set_value().
template < typename... Ts >
_just_value< std::decay_t< Ts >... >
just( Ts&&... ts ) noexcept( ( std::is_nothrow_constructible_v< std::decay_t< Ts >, Ts > && ... ) )
{
        return { std::tuple< std::decay_t< Ts >... >{ (Ts&&) ts... } };
}

struct _just_stopped
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_stopped_t() >;

        template < receiver R >
        struct _op
        {
                using operation_state_concept = operation_state_t;

                R _receiver;

                void start() noexcept
                {
                        _receiver.set_stopped();
                }
        };

        template < receiver R >
        auto connect( R receiver ) const noexcept( std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    receiver_for< R, _just_stopped >,
                    "Receiver does not satisfy the requirements for just_stopped's completion signatures" );
                return _op< R >{ std::move( receiver ) };
        }

        /// Completes where it is started already.
        [[nodiscard]] _just_stopped
        affine() && noexcept( std::is_nothrow_move_constructible_v< _just_stopped > )
        {
                return std::move( *this );
        }

        [[nodiscard]] static _inline_attrs< set_stopped_t > get_env() noexcept
        {
                return {};
        }
};

/// CPO returning a sender that completes with `set_stopped()` as soon as it is started, whatever
/// the receiver's stop token says, as P2300's `just_stopped`. Awaited in a task, it ends the task
/// stopped. It does not wait for a stop request; `wait_until_stopped` does, and completes with a
/// value.
///
/// Usage: `co_await ecor::just_stopped();`
struct _just_stopped_t
{
        [[nodiscard]] _just_stopped operator()() const noexcept
        {
                return {};
        }
};

inline constexpr _just_stopped_t just_stopped{};

template < typename Q >
struct _read_env
{
        using sender_concept = sender_t;

        template < typename Env >
        completion_signatures<
            set_value_t( std::invoke_result_t< Q const&, std::remove_cvref_t< Env > const& > ) >
        get_completion_signatures( Env&& /*env*/ ) const noexcept
        {
                return {};
        }

        template < receiver R >
        struct _op
        {
                using operation_state_concept = operation_state_t;

                ECOR_NO_UNIQUE_ADDRESS Q _query;
                R                        _receiver;

                void start() noexcept
                {
                        _receiver.set_value(
                            std::as_const( _query )( ecor::get_env( _receiver ) ) );
                }
        };

        template < receiver R >
        auto connect( R receiver ) const noexcept(
            std::is_nothrow_copy_constructible_v< Q > && std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    receiver_for< R, _read_env >,
                    "Receiver does not satisfy the requirements for read_env's completion signatures" );
                return _op< R >{ _query, std::move( receiver ) };
        }

        /// Completes where it is started already.
        [[nodiscard]] _read_env
        affine() && noexcept( std::is_nothrow_move_constructible_v< _read_env > )
        {
                return std::move( *this );
        }

        [[nodiscard]] static _inline_attrs< set_value_t > get_env() noexcept
        {
                return {};
        }

        ECOR_NO_UNIQUE_ADDRESS Q _query;
};

struct _read_env_t
{
        template < typename Q >
        [[nodiscard]] _read_env< Q > operator()( Q query ) const
            noexcept( std::is_nothrow_move_constructible_v< Q > )
        {
                return { std::move( query ) };
        }
};
/// P2300's `read_env`: a sender that completes with `query( env )` as soon as it is started, where
/// `env` is the environment of its receiver.
///
/// Usage: `inplace_stop_token token = co_await ecor::read_env( ecor::get_stop_token );`
inline constexpr _read_env_t read_env{};

/// P2300's `inline_scheduler`: `schedule()` completes inside `start()`, wherever that runs.
struct inline_scheduler
{
        using scheduler_concept = scheduler_tag;

        [[nodiscard]] static _just_value<> schedule() noexcept
        {
                return {};
        }

        [[nodiscard]] static constexpr forward_progress_guarantee
        query( get_forward_progress_guarantee_t /*tag*/ ) noexcept
        {
                return forward_progress_guarantee::weakly_parallel;
        }

        template < typename Env >
                requires std::invocable< get_scheduler_t, Env const& >
        [[nodiscard]] auto
        query( get_completion_scheduler_t< set_value_t > /*tag*/, Env const& env ) const noexcept
        {
                return get_scheduler( env );
        }

        friend bool
        operator==( inline_scheduler const&, inline_scheduler const& ) noexcept = default;
};

// ------------------------------------------------------------------------------

/// Storage for one `T` whose owner chooses whether it counts as full while the value is destroyed.
/// `std::optional` leaves that open, and it matters when the value's destructor may look at the
/// owner.
///
/// Its own destructor leaves the value alone.
template < typename T >
struct _raw_slot
{
        _raw_slot() noexcept
        {
        }

        _raw_slot( _raw_slot const& )            = delete;
        _raw_slot& operator=( _raw_slot const& ) = delete;

        template < typename... Args >
        T& emplace( Args&&... args ) noexcept( std::is_nothrow_constructible_v< T, Args... > )
        {
                ECOR_ASSERT( !_set );
                T& v = *::new ( static_cast< void* >( _buf ) ) T( (Args&&) args... );
                _set = true;
                return v;
        }

        /// Builds the `T` that `f()` returns in place, so `T` may be immovable.
        template < typename F >
        T& emplace_from( F&& f )
        {
                ECOR_ASSERT( !_set );
                T& v = *::new ( static_cast< void* >( _buf ) ) T( f() );
                _set = true;
                return v;
        }

        T& operator*() noexcept
        {
                ECOR_ASSERT( _set );
                return *_ptr();
        }

        T* operator->() noexcept
        {
                ECOR_ASSERT( _set );
                return _ptr();
        }

        [[nodiscard]] bool has_value() const noexcept
        {
                return _set;
        }

        void destroy_then_clear() noexcept
        {
                ECOR_ASSERT( _set );
                _ptr()->~T();
                _set = false;
        }

        void clear_then_destroy() noexcept
        {
                ECOR_ASSERT( _set );
                _set = false;
                _ptr()->~T();
        }

private:
        T* _ptr() noexcept
        {
                return std::launder( reinterpret_cast< T* >( _buf ) );
        }

        alignas( T ) unsigned char _buf[sizeof( T )];
        bool _set = false;
};

/// Storage for one `T` whose owner knows when it is full, such as a task's result.
///
/// Holds in every build:
/// - The value stays at one address from `emplace()` to `reset()`: this type cannot be copied or
///   moved.
/// - `reset()` and the destructor destroy the value they find, and do nothing when empty.
/// - It is already empty when the value's destructor runs, so a `reset()` from there does nothing.
/// - It is trivially destructible when `T` is.
///
/// Does not hold, where `std::optional` differs:
/// - `emplace()` does not destroy a value already there: without a `reset()` first, the old value's
///   destructor never runs.
/// - It cannot be asked whether it is full: the owner has to know.
template < typename T >
struct _manual_slot
{
        _manual_slot() noexcept
        {
        }

        _manual_slot( _manual_slot const& )            = delete;
        _manual_slot& operator=( _manual_slot const& ) = delete;

        ~_manual_slot()
                requires( std::is_trivially_destructible_v< T > )
        = default;

        ~_manual_slot()
        {
                reset();
        }

        /// Precondition: holds a value.
        T& operator*() noexcept
        {
                return *_v;
        }

        /// Precondition: holds a value.
        T* operator->() noexcept
        {
                return _v.operator->();
        }

        /// Precondition: empty.
        template < typename... Args >
                requires( std::is_constructible_v< T, Args... > )
        T& emplace( Args&&... args ) noexcept( std::is_nothrow_constructible_v< T, Args... > )
        {
                return _v.emplace( (Args&&) args... );
        }

        /// Destroy the value, if any.
        void reset() noexcept
        {
                if constexpr ( !std::is_trivially_destructible_v< T > )
                        _destroy();
                else if ( _v.has_value() )
                        _v.clear_then_destroy();
        }

private:
        /// One copy per `T`, shared by every site that resets one.
        ECOR_NOINLINE void _destroy() noexcept
        {
                if ( _v.has_value() )
                        _v.clear_then_destroy();
        }

        _raw_slot< T > _v;
};

template < typename T >
        requires(
            std::is_trivially_default_constructible_v< T > &&
            std::is_trivially_destructible_v< T > && std::is_trivially_move_assignable_v< T > )
struct _manual_slot< T >
{
        _manual_slot() noexcept
        {
        }

        _manual_slot( _manual_slot const& )            = delete;
        _manual_slot& operator=( _manual_slot const& ) = delete;

        /// Precondition: holds a value.
        T& operator*() noexcept
        {
                return _v;
        }

        /// Precondition: holds a value.
        T* operator->() noexcept
        {
                return &_v;
        }

        template < typename... Args >
                requires( std::is_constructible_v< T, Args... > )
        T& emplace( Args&&... args ) noexcept( std::is_nothrow_constructible_v< T, Args... > )
        {
                return _v = T( (Args&&) args... );
        }

        void reset() noexcept
        {
        }

private:
        T _v;
};

/// Holds a reference as a pointer to the object it refers to.
template < typename T >
        requires( std::is_reference_v< T > )
struct _manual_slot< T >
{
        _manual_slot() noexcept
        {
        }

        _manual_slot( _manual_slot const& )            = delete;
        _manual_slot& operator=( _manual_slot const& ) = delete;

        /// Precondition: holds a reference.
        std::remove_reference_t< T >& operator*() noexcept
        {
                return *_p;
        }

        /// Precondition: holds a reference.
        std::remove_reference_t< T >* operator->() noexcept
        {
                return _p;
        }

        /// Takes only what the reference binds to without a temporary, which would be gone when
        /// this returns.
        template < typename U >
                requires(
                    std::is_constructible_v< T, U > && std::is_convertible_v<
                                                           std::remove_reference_t< U >*,
                                                           std::remove_reference_t< T >* > )
        std::remove_reference_t< T >& emplace( U&& u ) noexcept
        {
                _p = std::addressof( u );
                return *_p;
        }

        void reset() noexcept
        {
        }

private:
        std::remove_reference_t< T >* _p;
};

/// Pairs requests with the operations that take them, in the order they came. The list holds
/// whichever side waits for the other.
struct _request_core : zll::ll_list< _ll_link >
{
        /// Links `node` when there is nothing to pair it with. Pairing may destroy `node` and this
        /// object.
        ECOR_NOINLINE inline void _add( _ll_link& node, bool takes_request );

private:
        bool _holds_takers = false;
};

/// Operation that takes one request from a `_request_core`, waiting until there is one or until its
/// stop token is triggered. Not a template, so that all payloads and receivers share its code.
struct _request_next_base : _ll_link
{
        /// Completes the receiver with `request`, or with `set_stopped()` when it is null.
        using _complete_fn = void ( * )( _request_next_base&, _ll_link* request );

        using _ll_link::_ll_link;

        _request_next_base( _request_next_base const& )            = delete;
        _request_next_base& operator=( _request_next_base const& ) = delete;

        ECOR_NOINLINE void _start( inplace_stop_token token )
        {
                // A callback registered under a requested stop would complete the receiver inside
                // `emplace()`, which writes to this object afterwards.
                if ( token.stop_requested() ) {
                        _complete( *this, nullptr );
                        return;
                }
                _cb.emplace( token, _on_stop{ this } );
                _wait();
        }

        void _wait()
        {
                static_cast< _request_core& >( this->_list )._add( *this, true );
        }

        void _take( _ll_link& request )
        {
                _cb.reset();
                _complete( *this, &request );
        }

        _complete_fn _complete;

protected:
        ~_request_next_base() = default;

private:
        struct _on_stop
        {
                _request_next_base* self;

                void operator()() const
                {
                        self->_unlink();
                        self->_complete( *self, nullptr );
                }
        };

        _manual_slot< inplace_stop_callback< _on_stop > > _cb;
};

void _request_core::_add( _ll_link& node, bool takes_request )
{
        if ( empty() || _holds_takers == takes_request ) {
                _holds_takers = takes_request;
                node._link();
                return;
        }
        auto& other   = take_front();
        auto& taker   = takes_request ? node : other;
        auto& request = takes_request ? other : node;
        static_cast< _request_next_base& >( taker )._take( request );
}

/// A request taken from a `request_source`, to be answered once with one of the `set_*()`
/// functions. Destroyed without an answer it completes the request with `set_stopped()`, so the
/// receiver of the request may run inside the destructor.
///
/// Does not notice when the operation state of the request is destroyed. Only assignment and
/// destruction are allowed once it is answered or moved from.
template < typename Entry >
struct _request
{
        explicit _request( Entry& entry ) noexcept
          : _entry( &entry )
        {
        }

        _request( _request&& other ) noexcept
          : _entry( std::exchange( other._entry, nullptr ) )
        {
        }

        _request& operator=( _request&& other ) noexcept
        {
                _request tmp{ std::move( other ) };
                std::swap( _entry, tmp._entry );
                return *this;
        }

        ~_request()
        {
                if ( _entry )
                        _entry->set_stopped();
        }

        /// What the request carries, stored in its operation state until it is answered.
        [[nodiscard]] auto& data() const noexcept
        {
                ECOR_ASSERT( _entry );
                return _entry->data;
        }

        template < typename... Args >
        void set_value( Args&&... args )
        {
                _release().set_value( (Args&&) args... );
        }

        template < typename E >
        void set_error( E&& err )
        {
                _release().set_error( (E&&) err );
        }

        void set_stopped()
        {
                _release().set_stopped();
        }

private:
        /// The completion may destroy this object, so it is emptied first.
        Entry& _release() noexcept
        {
                ECOR_ASSERT( _entry );
                return *std::exchange( _entry, nullptr );
        }

        Entry* _entry;
};

/// Operation state of `request_source::next()`.
template < typename R, typename Entry >
struct _request_next_op final : _request_next_base
{
        using operation_state_concept = operation_state_t;

        _request_next_op( _request_core& core, R r ) noexcept(
            std::is_nothrow_move_constructible_v< R > )
          : _request_next_base( core )
          , _r( std::move( r ) )
        {
        }

        void start()
        {
                _complete = &_complete_receiver;
                if constexpr ( unstoppable_token< _stop_token_of_t< env_type< R > > > )
                        _wait();
                else
                        _start( get_stop_token( get_env( _r ) ) );
        }

private:
        static void _complete_receiver( _request_next_base& base, _ll_link* request )
        {
                auto& self = static_cast< _request_next_op& >( base );
                if ( request )
                        self._r.set_value( _request< Entry >( static_cast< Entry& >( *request ) ) );
                else
                        self._r.set_stopped();
        }

        ECOR_NO_UNIQUE_ADDRESS R _r;
};

/// Sender returned by `request_source::next()`.
template < typename Entry >
struct _request_next_sender
{
        using sender_concept = sender_t;
        using completion_signatures =
            ecor::completion_signatures< set_value_t( _request< Entry > ), set_stopped_t() >;

        _request_core* _core;

        template < receiver R >
        _request_next_op< R, Entry > connect( R receiver ) const
            noexcept( std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for next()'s completion signatures" );
                return { *_core, std::move( receiver ) };
        }
};

/// Operation state of `request_source::schedule()`.
template < typename R, typename T, signature... S >
struct _request_op final : _ll_op< R, T, S... >
{
        using _ll_op< R, T, S... >::_ll_op;

        /// The request may be taken and answered before this returns, and this object be gone.
        void start()
        {
                static_cast< _request_core& >( this->_list )._add( *this, false );
        }
};

/// Sender returned by `request_source::schedule()`.
template < typename T, signature... S >
struct _request_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = typename ll_entry< T, S... >::completion_signatures;

        _request_sender( T&& val, _request_core& core ) noexcept(
            std::is_nothrow_move_constructible_v< T > )
          : _val( (T&&) val )
          , _core( core )
        {
        }

        template < receiver R >
        _request_op< R, T, S... > connect( R receiver ) noexcept(
            std::is_nothrow_move_constructible_v< R > && std::is_nothrow_move_constructible_v< T > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for the sender's completion signatures" );
                return { (T&&) _val, _core, std::move( receiver ) };
        }

private:
        ECOR_NO_UNIQUE_ADDRESS T _val;
        _request_core&           _core;
};

/// Passes requests from one task to another, which answers each when it is done with it.
///
/// `T`    — what a request carries, read by the answering side as `data()`. For a reference type
///          `U&` it is the object passed to `schedule()`, which must outlive the operation state.
/// `S...` — the answers, as completion signatures. Without them `T` declares its own, as for
///          `ll_source`. `set_stopped_t()` is required, `get_stopped_t()` is not supported.
///
/// `schedule()` completes with the answer to its request, `next()` with a `request_type`, a
/// move-only handle of the oldest request not taken yet. Whoever took a request completes it with
/// `set_value()`, `set_error()` or `set_stopped()`, at any later time and in any order among the
/// requests it holds; a handle destroyed before that completes it with `set_stopped()`. Several
/// senders and several receivers may share one source; both are served in the order they came.
///
/// `next()` completes with `set_stopped()` when its receiver's stop token is triggered, and then
/// takes no request. `schedule()` waits for its answer whatever its stop token says, and for as
/// long as no `next()` takes the request.
///
/// Precondition: the operation state of a request that was taken is not destroyed before the
/// request is completed.
///
/// Usage:
///   bool ok = co_await src.schedule( chunk );                               // one task
///   auto req = co_await src.next();  req.set_value( check( req.data() ) );  // the other
template < typename T, signature... S >
struct request_source
{
        using _entry_type      = ll_entry< T, S... >;
        using request_type     = _request< _entry_type >;
        using sender_type      = _request_sender< T, S... >;
        using next_sender_type = _request_next_sender< _entry_type >;

        static_assert(
            !_entry_type::has_get_stopped,
            "request_source does not support get_stopped_t()" );
        static_assert(
            _sigs_contains_set_stopped< typename _entry_type::completion_signatures >,
            "request_source needs set_stopped_t() among the answers: a request dropped without an "
            "answer completes with it" );

        /// By reference where that keeps the call sites smaller, as in `ll_source::schedule()`; the
        /// sender holds its own `T` either way.
        using _payload_arg = std::conditional_t< ll_source< T, S... >::_payload_by_value, T, T&& >;

        /// Send a request carrying `val`; the sender completes with the answer.
        sender_type
        schedule( _payload_arg val = T{} ) noexcept( std::is_nothrow_move_constructible_v< T > )
        {
                return { (T&&) val, _core };
        }

        sender_type schedule( T const& val ) noexcept( noexcept( sender_type{ T( val ), _core } ) )
                requires(
                    !ll_source< T, S... >::_payload_by_value && std::is_copy_constructible_v< T > )
        {
                return { T( val ), _core };
        }

        /// Take the oldest request, waiting for one if there is none.
        next_sender_type next() noexcept
        {
                return { &_core };
        }

private:
        _request_core _core;
};

struct task_core;
struct task_core_scheduler;

template < receiver R >
struct _core_schedule_op;

/// The sender of `task_core_scheduler::schedule()`.
struct _core_schedule_sender
{
        using sender_concept = sender_t;

        template < typename Env >
        using _completions = std::conditional_t<
            unstoppable_token< _stop_token_of_t< std::remove_cvref_t< Env > > >,
            completion_signatures< set_value_t() >,
            completion_signatures< set_value_t(), set_stopped_t() > >;

        template < typename Env >
        _completions< Env > get_completion_signatures( Env&& /*env*/ ) const noexcept
        {
                return {};
        }

        template < receiver R >
        _core_schedule_op< R > connect( R receiver ) const
            noexcept( std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    receiver_for< R, _core_schedule_sender >,
                    "Receiver does not satisfy the requirements for schedule's completion signatures" );
                return { *_core, std::move( receiver ) };
        }

        /// The scheduler, which answers for its senders.
        [[nodiscard]] task_core_scheduler get_env() const noexcept;

        task_core* _core;
};

/// The scheduler of a `task_core`, returned by `task_core::sched()`. The core must outlive
/// the scheduler and every operation started on it.
///
/// `schedule()` completes inside a later `run_once()`, after the items already on the ready list:
/// with `set_stopped()` if a stop was requested by then, else with `set_value()`. It allocates
/// nothing.
///
/// Not thread-safe, and not usable from an interrupt: an operation is started and destroyed on the
/// thread that runs the core.
struct task_core_scheduler
{
        using scheduler_concept = scheduler_tag;

        explicit task_core_scheduler( task_core& core ) noexcept
          : _core( &core )
        {
        }

        [[nodiscard]] _core_schedule_sender schedule() const noexcept
        {
                return { _core };
        }

        /// One item runs at a time, and holds up the others until it returns.
        [[nodiscard]] static constexpr forward_progress_guarantee
        query( get_forward_progress_guarantee_t /*tag*/ ) noexcept
        {
                return forward_progress_guarantee::weakly_parallel;
        }

        template < typename Tag >
                requires( !std::same_as< Tag, set_error_t > )
        [[nodiscard]] task_core_scheduler
        query( get_completion_scheduler_t< Tag > /*tag*/ ) const noexcept
        {
                return *this;
        }

        friend bool
        operator==( task_core_scheduler const&, task_core_scheduler const& ) noexcept = default;

private:
        task_core* _core;
};

inline task_core_scheduler _core_schedule_sender::get_env() const noexcept
{
        return task_core_scheduler{ *_core };
}

/// The environment of what `Owner` runs: its scheduler is that of `Owner::_core`, and with
/// `Stoppable` its stop token that of `Owner::_stop_src`. Valid as long as the owner.
template < typename Owner, bool Stoppable >
struct _owner_env
{
        Owner const* _owner;

        [[nodiscard]] task_core_scheduler query( get_scheduler_t /*tag*/ ) const noexcept
        {
                return task_core_scheduler{ _owner->_core };
        }

        [[nodiscard]] task_core_scheduler query( get_start_scheduler_t /*tag*/ ) const noexcept
        {
                return task_core_scheduler{ _owner->_core };
        }

        [[nodiscard]] task_core_scheduler query( get_delegation_scheduler_t /*tag*/ ) const noexcept
        {
                return task_core_scheduler{ _owner->_core };
        }

        [[nodiscard]] inplace_stop_token query( get_stop_token_t /*tag*/ ) const noexcept
                requires( Stoppable )
        {
                return _owner->_stop_src.get_token();
        }
};

/// Base class for any item that can be placed in the `task_core` ready queue and resumed.
///
/// A derived type passes the constructor the function that runs it, and `resume()` calls that
/// function with the item; `_resume_of< D >` is such a function for a type `D` with a member
/// `_resume()`. Enqueue items into `task_core` via `reschedule()`.
///
struct schedulable : _fn_node
{
        /// What a resume function gets, to be cast to the type derived from `schedulable`.
        using node_t    = _fn_node;
        using resume_fn = node_t::fn;

        using _fn_node::_fn_node;

        void resume()
        {
                _call();
        }

        template < typename D >
        static void _resume_of( node_t& item )
        {
                static_cast< D& >( item )._resume();
        }

protected:
        void _resume_with( resume_fn resume ) noexcept
        {
                _fn = resume;
        }
};

/// Maintains a list of ready tasks that can be resumed. Used by the library to re-schedule woken-up
/// tasks. Has to be periodically polled by the user to run the ready tasks, either by calling
/// run_once() to run a single task, or run_n() to run multiple tasks.
///
struct task_core
{
        /// Run a single ready task if there is one. This removes the task from the list of ready
        /// tasks and resumes it. Returns true if a task was run, or false if there were no ready
        /// tasks to run.
        bool run_once()
        {
                if ( _ready_tasks.empty() )
                        return false;
                auto& t = _ready_tasks.front();
                _ready_tasks.detach_front();
                t._call();
                return true;
        }

        /// Run up to n ready tasks. This repeatedly calls run_once() until either n tasks have been
        /// run or there are no more ready tasks to run.
        void run_n( std::size_t n )
        {
                for ( std::size_t i = 0; i < n; ++i )
                        if ( !run_once() )
                                break;
        }

        /// True when no task is ready to run.
        [[nodiscard]] bool idle() const noexcept
        {
                return _ready_tasks.empty();
        }

        /// Reschedule a task by adding it's promise to the list of ready tasks. The task will be
        /// resumed the next time run_once() or run_n() is called.
        void reschedule( schedulable& op ) noexcept
        {
                _ready_tasks.link_back( op );
        }

        [[nodiscard]] task_core_scheduler sched() noexcept
        {
                return task_core_scheduler{ *this };
        }

private:
        zll::ll_list< schedulable::node_t > _ready_tasks;
};

/// A schedulable that puts itself on its core's ready list and takes itself off.
struct _reschedulable : schedulable
{
        _reschedulable( task_core& core, resume_fn resume ) noexcept
          : schedulable( resume )
          , _core( core )
        {
        }

        ECOR_NOINLINE void _reschedule() noexcept
        {
                _core.reschedule( *this );
        }

        /// Does nothing when it is not on the ready list.
        void _unschedule() noexcept
        {
                zll::detach< node_t >( *this );
        }

        [[nodiscard]] bool _scheduled() noexcept
        {
                return !zll::detached< node_t >( *this );
        }

        task_core& _core;
};

template < receiver R >
struct _core_schedule_op : _reschedulable
{
        using operation_state_concept = operation_state_t;

        _core_schedule_op( task_core& core, R r ) noexcept(
            std::is_nothrow_move_constructible_v< R > )
          : _reschedulable( core, &schedulable::_resume_of< _core_schedule_op > )
          , _r( std::move( r ) )
        {
        }

        _core_schedule_op( _core_schedule_op const& )            = delete;
        _core_schedule_op& operator=( _core_schedule_op const& ) = delete;

        void start() noexcept
        {
                this->_reschedule();
        }

        void _resume()
        {
                if constexpr ( !unstoppable_token< _stop_token_of_t< env_type< R > > > ) {
                        if ( get_stop_token( ecor::get_env( _r ) ).stop_requested() ) {
                                _r.set_stopped();
                                return;
                        }
                }
                _r.set_value();
        }

private:
        R _r;
};

template < class Alloc >
concept simple_allocator = requires( Alloc alloc, size_t n ) {
        { *alloc.allocate( n ) } -> std::same_as< typename Alloc::value_type& >;
        { alloc.deallocate( alloc.allocate( n ), n ) };
} && std::copy_constructible< Alloc > && std::equality_comparable< Alloc >;


/// Task memory resource that provides allocation and deallocation functions for tasks. This is used
/// by the task implementation to allocate memory for the task state, and can be customized by the
/// user to use different allocation strategies.
///
/// Type erasure is used to allow the task implementation to use the memory resource without knowing
/// its type, and the memory resource is stored as a pointer to the user-provided allocator along
/// with function pointers for allocation and deallocation that operate on the user-provided
/// allocator.
///
struct task_memory_resource
{
        template < typename M >
        task_memory_resource( M& m ) noexcept
          : mem( &m )
        {
                alloc = +[]( void* mem, std::size_t const sz, std::size_t const align ) {
                        return ecor::allocate( *( (M*) mem ), sz, align );
                };
                dealloc = +[]( void* mem, void* p, std::size_t const sz, std::size_t const align ) {
                        ecor::deallocate( *( (M*) mem ), p, sz, align );
                };
        }

        [[nodiscard]] void* allocate( std::size_t const sz, std::size_t const align ) const
        {
                return alloc( mem, sz, align );
        }

        void deallocate( void* p, std::size_t const sz, std::size_t const align ) const
        {
                dealloc( mem, p, sz, align );
        }

        void* ( *alloc )( void*, std::size_t const, std::size_t const )         = nullptr;
        void ( *dealloc )( void*, void*, std::size_t const, std::size_t const ) = nullptr;
        void* mem                                                               = nullptr;
};

struct get_task_core_t
{
        /// Not callable on a `T` without the query, so that `task_context< T >` is false for it.
        template < typename T >
        auto operator()( T& t ) const noexcept
            -> decltype( t.query( std::declval< get_task_core_t >() ) )
        {
                return t.query( get_task_core_t{} );
        }
};
/// CPO for getting the task core from the context argument.
inline constexpr get_task_core_t get_task_core{};

struct get_memory_resource_t
{
        /// Not callable on a `T` without the query, so that `task_context< T >` is false for it.
        template < typename T >
        auto operator()( T& t ) const noexcept
            -> decltype( t.query( std::declval< get_memory_resource_t >() ) )
        {
                return t.query( get_memory_resource_t{} );
        }
};
/// CPO for getting the memory resource from the context argument.
inline constexpr get_memory_resource_t get_memory_resource{};

/// Basic task context that provides the task with necessary resources: task_core and
/// task_memory_resource.
///
/// Users can customize the context by providing their own type that contains these resources and
/// implements the query functions.
///
struct task_ctx
{
        task_memory_resource alloc;
        task_core            core;

        task_ctx( auto& mem )
          : alloc( mem )
        {
        }

        auto& query( get_task_core_t /*tag*/ ) noexcept
        {
                return core;
        }

        auto& query( get_memory_resource_t /*tag*/ ) noexcept
        {
                return alloc;
        }
};

/// Concept for the task context. A type satisfies this concept if it provides a task core and a
/// task memory resource that can be accessed through the get_task_core and get_memory_resource
/// CPOs. The return types may be references to task_core / task_memory_resource or to any type
/// derived from them.
template < typename T >
concept task_context = requires( T t ) {
        { get_task_core( t ) } -> std::convertible_to< task_core& >;
        { get_memory_resource( t ) } -> std::convertible_to< task_memory_resource& >;
};

/// EXPERIMENTAL: the task tracing API (this type, the `trace_type` slot in `task_config`, and
/// every `on_*` hook below) is unstable and may change drastically between releases. Use at
/// your own risk; pin a version if you depend on the exact shape of these hooks.
///
/// User trace types must define every hook on this default type — the promise calls them
/// unconditionally. A user trace must not outlive the promise that owns it; hooks may store
/// the address of the promise but must not access it after the promise is destroyed.
///
/// Lifecycle of a single task call, in roughly the order the hooks fire:
///   on_alloc → on_promise_construct → on_op_start → on_resume → (await cycles) →
///   on_return → on_final_suspend → (on_set_value | on_set_error | on_set_stopped) →
///   on_dealloc.
///
/// Every hook receives the owning `promise` (or `op` / `awaiter`) by reference so a trace
/// can correlate events belonging to the same task instance by address.
struct task_default_trace
{
        /// Called from `_promise_type::operator new` right after the coroutine frame has been
        /// allocated from the task memory resource. `sz` is the frame size in bytes, `p` is the
        /// pointer that was just allocated (or null on failure). Use this to account for memory
        /// usage per task.
        ECOR_FORCE_INLINE static void
        on_alloc( auto& /*ctx*/, std::size_t const /*sz*/, void* /*p*/ ) noexcept
        {
        }

        /// Called from `_promise_type::operator delete` just before the coroutine frame is
        /// returned to the task memory resource. Pairs 1:1 with `on_alloc`.
        ECOR_FORCE_INLINE static void on_dealloc( void* /*p*/ ) noexcept
        {
        }

        /// Called from the promise constructor, after the task core and the trace member itself
        /// have been initialized but before the coroutine body has started running. The variadic
        /// pack contains the original arguments passed to the coroutine function (the same ones
        /// the coroutine body receives), giving you a chance to capture identifying parameters.
        ECOR_FORCE_INLINE void
        on_promise_construct( auto& /*promise*/, auto& /*ctx*/, auto&... /*args*/ ) noexcept
        {
        }

        /// Called from `_task_op::start()` — i.e. when a connected sender is started by its
        /// receiver. This marks the moment the task is first scheduled on the task core; it
        /// fires exactly once per operation state.
        ECOR_FORCE_INLINE void on_op_start( auto& /*op*/ ) noexcept
        {
        }

        /// Called every time the scheduler picks this task and is about to resume the coroutine
        /// handle. Fires once per scheduling tick — i.e. once after `on_op_start`, then again
        /// after each `co_await` that suspended the task.
        ECOR_FORCE_INLINE void on_resume( auto& /*promise*/ ) noexcept
        {
        }

        /// Called when the task's own completion is being delivered to its continuation
        /// (the receiver that connected this task) with `set_value`. Fires after
        /// `on_final_suspend` and just before the receiver's `set_value` is invoked. The pack holds
        /// the value(s).
        ECOR_FORCE_INLINE void on_set_value( auto& /*promise*/, auto&... /*value*/ ) noexcept
        {
        }

        /// Called when the task is completing its continuation with `set_error`. This happens
        /// either because an awaited child sender errored and the error was propagated, or
        /// because the coroutine body threw (see `on_unhandled_exception`). `promise` is the
        /// promise's `_promise_core`.
        ECOR_FORCE_INLINE void on_set_error( auto& /*promise*/, auto& /*error*/ ) noexcept
        {
        }

        /// Called when the task is completing its continuation with `set_stopped`, i.e. the
        /// task was cancelled (typically because an awaited child sender propagated stop).
        /// `promise` is the promise's `_promise_core`.
        ECOR_FORCE_INLINE void on_set_stopped( auto& /*promise*/ ) noexcept
        {
        }

        /// Called from `return_value` — the coroutine body executed `co_return <expr>`. Fires
        /// before the coroutine's locals are destroyed and before `on_set_value`, so a trace can
        /// observe the produced value at the point the coroutine emits it.
        ECOR_FORCE_INLINE void on_return( auto& /*promise*/, auto& /*value*/ ) noexcept
        {
        }

        /// Called from `return_void` — the `task<void>` coroutine body reached `co_return;` or
        /// fell off the end. Same role as the value overload, for void tasks.
        ECOR_FORCE_INLINE void on_return( auto& /*promise*/ ) noexcept
        {
        }

        /// Called when an exception escapes the coroutine body. The promise translates it into
        /// `set_error(task_error::task_unhandled_exception)` once the coroutine has suspended for
        /// the last time.
        ECOR_FORCE_INLINE void on_unhandled_exception( auto& /*promise*/ ) noexcept
        {
        }

        /// Called from `final_suspend()`, when the body has returned or an exception has escaped
        /// it. The completion is delivered once the coroutine has suspended, and the frame then
        /// waits to be destroyed (followed eventually by `on_dealloc`).
        ECOR_FORCE_INLINE void on_final_suspend( auto& /*promise*/ ) noexcept
        {
        }

        /// Called inside `_task_awaitable::await_resume` — the task is being resumed after a
        /// `co_await` on a child sender, and the child completed with a value. Fires just
        /// before the value is handed back to the coroutine body.
        ECOR_FORCE_INLINE void on_await_resume( auto& /*awaiter*/ ) noexcept
        {
        }

        /// Called inside `_task_awaitable::await_suspend` — the coroutine reached a
        /// `co_await` on a child sender and is about to suspend itself; the child sender's
        /// op_state will be started immediately after.
        ECOR_FORCE_INLINE void on_await_suspend( auto& /*awaiter*/ ) noexcept
        {
        }

        /// Called when the awaited child sender completed with `set_value`. Fires before the
        /// task is rescheduled to be resumed. The pack contains the value(s) produced by the
        /// child sender.
        ECOR_FORCE_INLINE void on_await_set_value( auto& /*awaiter*/, auto&... /*value*/ ) noexcept
        {
        }

        /// Called when the awaited child sender completed with `set_error`. The task will
        /// propagate this error to its own continuation (triggering `on_set_error`) instead of
        /// being resumed.
        ECOR_FORCE_INLINE void on_await_set_error( auto& /*awaiter*/, auto& /*error*/ ) noexcept
        {
        }

        /// Called when the awaited child sender completed with `set_stopped`. The task will
        /// propagate stop to its own continuation (triggering `on_set_stopped`) instead of
        /// being resumed.
        ECOR_FORCE_INLINE void on_await_set_stopped( auto& /*awaiter*/ ) noexcept
        {
        }
};

/// Errors that can be emitted by the task implementation.
enum class task_error : uint8_t
{
        none                     = 1,  ///< No error
        task_unfinished          = 2,  ///< Not reported by ecor itself.
        task_allocation_failure  = 3,  ///< Task memory allocation failed.
        task_already_started     = 4,  ///< Task was already started.
        task_unhandled_exception = 5,  ///< Task threw an exception that was not caught.
        task_missing             = 6,  ///< Coroutine task handle is empty.
};

/// Task can be configured by passing type with configuration information. This is default value.
struct task_default_cfg
{
        using error_signatures = completion_signatures< set_error_t( task_error ) >;
        using trace_type       = task_default_trace;

        static constexpr bool promise_owns_operations = false;
        static constexpr bool shared_await_suspend    = false;
        static constexpr bool debug_parent            = false;

        ECOR_FORCE_INLINE static task_error convert_error( task_error err ) noexcept
        {
                return err;
        }
};

template < typename CFG >
using _task_cfg_convert_error_t = decltype( CFG::convert_error( task_error{} ) );

template < typename CFG >
concept _task_cfg_promise_owns_operations = requires { requires CFG::promise_owns_operations; };

template < typename CFG >
concept _task_cfg_shared_await_suspend = requires { requires CFG::shared_await_suspend; };

template < typename CFG >
concept _task_cfg_debug_parent = requires { requires CFG::debug_parent; };

/// Concept for the task configuration. A type is task configuration if:
/// - It has a nested type `error_signatures` that is a `completion_signatures` type specifying the
///   full set of error signatures the task can complete with.
/// - It has a static `convert_error(task_error)` hook that maps internal task errors to one of the
///   declared error signature types. The default configuration uses identity conversion, while a
///   custom configuration can translate internal task errors before dispatch.
/// - It has a nested type `trace_type` (EXPERIMENTAL — see `task_default_trace`) used by the
///   promise to dispatch trace events. Use `task_default_trace` if you do not need tracing.
/// - It may have a `static constexpr bool promise_owns_operations`, false when absent. When true,
///   the promise owns the operation state of each `co_await`: less code at every `co_await` and in
///   every coroutine, for three more pointers of RAM per coroutine frame.
/// - It may have a `static constexpr bool shared_await_suspend`, false when absent. When true,
///   a `co_await` reaches one out-of-line function per awaitable type, shared by every task type
///   with this configuration's promise base, instead of a copy per awaitable and task type: less
///   code when many task types await the same things, a little more for one awaited only once.
/// - It may have a `static constexpr bool debug_parent`, false when absent. When true, a task
///   awaited by another task that sets it, directly or through adaptors such as `when_any`,
///   records that task's promise, so that `pprinter.py` prints the chain of awaiting tasks: one
///   more pointer of RAM per coroutine frame.
template < typename T >
concept task_config =
    requires() {
            typename T::error_signatures;
            typename T::trace_type;
            typename _task_cfg_convert_error_t< T >;
    } &&
    _vtable_can_call_error<
        _apply_to_sigs_t< _sig_vtable, typename T::error_signatures >,
        _task_cfg_convert_error_t< T > >;

template < typename T, task_config CFG = task_default_cfg >
struct task;

/// Base class for task promises. This implements the common functionality for all task promises,
/// such as memory allocation and deallocation.
struct _promise_base
{
        static constexpr std::size_t align   = alignof( std::max_align_t );
        static constexpr std::size_t spacing = align > 2 * sizeof( void* ) ? align :
                                                                             2 * sizeof( void* );

        /// Allocate memory for the task promise using the task memory resource, and store a pointer
        /// to the memory resource and the allocation's size in front of it for deallocation.
        static void* _alloc( std::size_t sz, task_memory_resource& mem )
        {
                sz += spacing;
                void* const vp = allocate( mem, sz, align );
                if ( !vp )
                        return nullptr;
                auto* pmem = &mem;
                std::memcpy(
                    std::assume_aligned< alignof( void* ) >( vp ),
                    reinterpret_cast< void const* >( &pmem ),
                    sizeof( void* ) );
                std::memcpy(
                    std::assume_aligned< alignof( void* ) >( (char*) vp + sizeof( void* ) ),
                    reinterpret_cast< void const* >( &sz ),
                    sizeof( std::size_t ) );
                return ( (char*) vp ) + spacing;
        }

        /// Deallocate memory for the task promise using the task memory resource. This retrieves
        /// the pointer to the memory resource and the size that were stored in front of the memory
        /// during allocation, and uses them to deallocate it.
        static void _dealloc( void* const ptr )
        {
                void*                 beg = ( (char*) ptr ) - spacing;
                task_memory_resource* mem = nullptr;
                std::size_t           sz  = 0;
                std::memcpy(
                    reinterpret_cast< void* >( &mem ),
                    std::assume_aligned< alignof( void* ) >( beg ),
                    sizeof( void* ) );
                std::memcpy(
                    reinterpret_cast< void* >( &sz ),
                    std::assume_aligned< alignof( void* ) >( (char*) beg + sizeof( void* ) ),
                    sizeof( std::size_t ) );
                deallocate( *mem, beg, sz, align );
        }

        _promise_base() noexcept                         = default;
        _promise_base( _promise_base const& )            = delete;
        _promise_base& operator=( _promise_base const& ) = delete;

        static std::suspend_always initial_suspend() noexcept
        {
                return {};
        }
};

template < typename ErrSigs >
using _task_cont_vtable_base =
    _apply_to_sigs_t< _sig_vtable, _sigs_append_t< ErrSigs, set_stopped_t() > >;

template < typename ErrSigs, typename ValueSig >
struct _task_cont_vtable : _task_cont_vtable_base< ErrSigs >, _sig_vtable_row< ValueSig >
{
        template < typename D, typename B >
        constexpr _task_cont_vtable( _tag< D > dt, _tag< B > bt ) noexcept
          : _task_cont_vtable_base< ErrSigs >( dt, bt )
          , _sig_vtable_row< ValueSig >( dt, bt )
        {
        }

        using _task_cont_vtable_base< ErrSigs >::invoke;
        using _sig_vtable_row< ValueSig >::invoke;
};

/// A ready-list node that knows its coroutine.
struct _promise_sched_node : _reschedulable
{
        _promise_sched_node(
            task_core&              core,
            resume_fn               resume,
            std::coroutine_handle<> coro ) noexcept
          : _reschedulable( core, resume )
          , _coro( coro )
        {
        }

        std::coroutine_handle<> _coro;
};

/// A promise's ready-list node in raw storage, built when the task starts, so that the promise
/// is trivially destructible.
struct _promise_lazy_node
{
        _promise_lazy_node( task_core& core, schedulable::resume_fn resume ) noexcept
        {
                ::new ( (void*) _node_buf ) _node_args{ &core, resume };
        }

        /// Called once, when the task starts.
        void _launch( std::coroutine_handle<> coro ) noexcept
        {
                // Read as scalars: GCC copies the struct through the stack.
                auto* const args = std::launder( reinterpret_cast< _node_args* >( _node_buf ) );
                task_core&  core = *args->core;
                schedulable::resume_fn const resume = args->resume;
                ::new ( (void*) _node_buf ) _promise_sched_node( core, resume, coro );
                _reschedule();
        }

        void _reschedule() noexcept
        {
                _node()._reschedule();
        }

        void _destroy_node() noexcept
        {
                _node().~_promise_sched_node();
        }

        /// Precondition: the task has started.
        [[nodiscard]] task_core& _task_core() const noexcept
        {
                return _node()._core;
        }

private:
        _promise_sched_node& _node() noexcept
        {
                return *std::launder( reinterpret_cast< _promise_sched_node* >( _node_buf ) );
        }

        [[nodiscard]] _promise_sched_node const& _node() const noexcept
        {
                return *std::launder( reinterpret_cast< _promise_sched_node const* >( _node_buf ) );
        }

        struct _node_args
        {
                task_core*             core;
                schedulable::resume_fn resume;
        };

        static_assert(
            std::is_trivially_destructible_v< _node_args >,
            "_launch() reuses the storage of the arguments without destroying them" );

        alignas( _promise_sched_node ) alignas( _node_args ) unsigned char _node_buf
            [std::max( sizeof( _promise_sched_node ), sizeof( _node_args ) )];
};

/// The operation state that a task's current `co_await` leaves to the promise, in tasks whose
/// configuration sets `promise_owns_operations`.
struct _promise_awaited_op
{
        /// Destroys `op`, the operation state of the `co_await` the coroutine is suspended on; null
        /// when there is none.
        void ( *cleanup )( void* ) = nullptr;
        void* op                   = nullptr;

        void _destroy() noexcept
        {
                if ( cleanup )
                        std::exchange( cleanup, nullptr )( op );
        }
};

/// The promise of the task awaiting this one, or null; it outlives this task's frame. Must stay the
/// first base of every promise that has it: `pprinter.py` finds the frame of the promise
/// `_debug_parent` points at from its address.
struct _promise_debug_link
{
        _promise_debug_link const* _debug_parent = nullptr;
};

struct _get_debug_parent_t
{
        template < typename Env >
        _promise_debug_link const* operator()( Env const& env ) const noexcept
        {
                if constexpr ( requires { env.query( _get_debug_parent_t{} ); } )
                        return env.query( _get_debug_parent_t{} );
                else
                        return nullptr;
        }
};

inline constexpr _get_debug_parent_t _get_debug_parent{};

template < bool DebugParent >
using _promise_debug_base_t =
    std::conditional_t< DebugParent, _promise_debug_link, _absent< _promise_debug_link > >;

/// Without `LazyNode` the promise is its own ready-list node; with it, `_node` holds the node.
template < bool LazyNode >
using _promise_node_base_t =
    std::conditional_t< LazyNode, _absent< _reschedulable >, _reschedulable >;

/// The part of a task's promise that every task type of one configuration shares, whatever its
/// value type. Its frame follows these rules:
/// 1. `_start_op()` starts a task at most once: it stores the task's receiver, `_cont_obj`, and
///    the receiver's completion rows, `_cont_vtable`, and schedules the coroutine. `_cont_obj`
///    stays set from then on, which tells `_destroy_frame()` that the node was built.
/// 2. The receiver completes at most once: `_cont_vtable` is cleared before a row is called.
///    Destroying a started frame does not complete it.
/// 3. Every resumption after a `co_await` of a sender goes through `_promise_type::_resume()`,
///    which first destroys the operation state of that `co_await`, when the promise owns it.
/// 4. A frame that a `_task_op` holds is destroyed only through `_destroy_coroutine()`, which
///    destroys the owned operation state and the node with it. `task` destroys a frame that was
///    never connected directly.
/// 5. An awaited operation starts in `await_suspend()`, once the coroutine is suspended.
///
/// One parameter per optimization:
/// - `LazyNode`: the ready-list node is built in `_node` when the task starts.
/// - `OwnsAwaitedOp`: the promise destroys the operation state of the current `co_await`.
/// - `DestructorFree`: no promise destructor; a started frame goes through `_destroy_frame()`.
/// - `SharedSuspend`: one out-of-line `await_suspend` per awaitable type.
/// - `DebugParent`: the promise records the promise of the task that awaits it.
template <
    typename Trace,
    typename ErrSigs,
    bool LazyNode,
    bool OwnsAwaitedOp,
    bool DestructorFree,
    bool SharedSuspend,
    bool DebugParent >
struct ECOR_EMPTY_BASES _promise_core : _promise_debug_base_t< DebugParent >,
                                        _promise_base,
                                        _promise_node_base_t< LazyNode >
{
        using trace_type     = Trace;
        using _cont_vtable_t = _task_cont_vtable_base< ErrSigs >;

        static constexpr bool _lazy_node            = LazyNode;
        static constexpr bool _owns_awaited_op      = OwnsAwaitedOp;
        static constexpr bool _destructor_free      = DestructorFree;
        static constexpr bool _shared_await_suspend = SharedSuspend;
        static constexpr bool _has_debug_parent     = DebugParent;

        static_assert(
            _lazy_node == _owns_awaited_op && _lazy_node == _destructor_free,
            "only all of LazyNode, OwnsAwaitedOp and DestructorFree, or none, are implemented" );

        using _node_base = _promise_node_base_t< _lazy_node >;

        _promise_core( task_core& core, schedulable::resume_fn resume ) noexcept
          : _node_base( core, resume )
          , _node( core, resume )
        {
        }

        /// Called once, when the task starts.
        ECOR_FORCE_INLINE void _launch( std::coroutine_handle<> h ) noexcept
        {
                if constexpr ( _lazy_node )
                        _node._launch( h );
                else
                        _node_base::_reschedule();
        }

        ECOR_FORCE_INLINE void _reschedule() noexcept
        {
                if constexpr ( _lazy_node )
                        _node._reschedule();
                else
                        _node_base::_reschedule();
        }

        ECOR_FORCE_INLINE void _destroy_await_op() noexcept
        {
                if constexpr ( _owns_awaited_op )
                        _awaited._destroy();
        }

        template < typename P >
        ECOR_FORCE_INLINE void _destroy_coroutine( std::coroutine_handle< P >& h ) noexcept
        {
                if constexpr ( _destructor_free )
                        _destroy_frame( h );
                else
                        h.destroy();
        }

        /// Destroys the pending operation state, the ready-list node and the frame, in this order.
        ECOR_NOINLINE void _destroy_frame( std::coroutine_handle<> h ) noexcept
                requires( _destructor_free )
        {
                this->_destroy_await_op();
                if constexpr ( _lazy_node )
                        if ( _cont_obj )
                                _node._destroy_node();
                h.destroy();
        }

        /// Starts the task whose coroutine is `h` and whose promise is `promise`, null when `h`
        /// is. When the task cannot start, it completes `cont` through `rows` with the error
        /// `CFG` converts; otherwise it attaches that continuation and schedules the coroutine.
        /// Returns whether it scheduled it. `rows` must be the full continuation vtable of the
        /// promise's value type.
        template < typename CFG >
        ECOR_NOCLONE static bool _start_op(
            unsigned char           null_error,
            std::coroutine_handle<> h,
            _promise_core*          promise,
            _cont_vtable_t const&   rows,
            void*                   cont )
        {
                auto setup_error = task_error::none;
                if ( !h )
                        setup_error = null_error == (unsigned char) task_error::none ?
                                          task_error::task_missing :
                                          task_error( null_error );
                else if ( h.done() )
                        setup_error = task_error::task_already_started;
                if ( setup_error != task_error::none ) {
                        rows.invoke( set_error_t{}, cont, CFG::convert_error( setup_error ) );
                        return false;
                }
                promise->_cont_vtable = &rows;
                promise->_cont_obj    = cont;
                promise->_launch( h );
                return true;
        }

        template < typename U >
        void invoke_set_error( U&& err )
        {
                trace.on_set_error( *this, err );
                ECOR_ASSERT( _cont_vtable );
                if ( _cont_vtable ) {
                        auto* r = std::exchange( _cont_vtable, nullptr );
                        r->invoke( set_error_t{}, _cont_obj, (U&&) err );
                }
        }

        void invoke_set_stopped()
        {
                trace.on_set_stopped( *this );
                ECOR_ASSERT( _cont_vtable );
                if ( _cont_vtable ) {
                        auto* r = std::exchange( _cont_vtable, nullptr );
                        r->invoke( set_stopped_t{}, _cont_obj );
                }
        }

        // Must stay out of line: without it every coroutine destroys the node in its own code,
        // which is larger at `-Og`.
        ECOR_NOINLINE ~_promise_core() noexcept
                requires( !_destructor_free )
        {
        }

#ifdef ECOR_DEFAULT_ASSERT
        // Every started frame is destroyed through `_destroy_frame()`.
        ~_promise_core() noexcept
                requires( _destructor_free )
        {
                ECOR_ASSERT( !_awaited.cleanup );
        }
#else
        ~_promise_core()
                requires( _destructor_free )
        = default;
#endif

private:
        ECOR_NO_UNIQUE_ADDRESS
        std::conditional_t< _lazy_node, _promise_lazy_node, _absent< _promise_lazy_node > > _node;

public:
        ECOR_NO_UNIQUE_ADDRESS
        std::conditional_t< _owns_awaited_op, _promise_awaited_op, _absent< _promise_awaited_op > >
            _awaited;

        inplace_stop_token token;

        /// Precondition: the task has started.
        [[nodiscard]] task_core_scheduler _scheduler() const noexcept
        {
                if constexpr ( _lazy_node )
                        return task_core_scheduler{ _node._task_core() };
                else
                        return task_core_scheduler{ _node_base::_core };
        }

        /// The environment of what a started task awaits. Valid as long as the promise.
        struct _env
        {
                _promise_core const* _promise;

                [[nodiscard]] inplace_stop_token query( get_stop_token_t /*tag*/ ) const noexcept
                {
                        return _promise->token;
                }

                [[nodiscard]] task_core_scheduler query( get_scheduler_t /*tag*/ ) const noexcept
                {
                        return _promise->_scheduler();
                }

                [[nodiscard]] task_core_scheduler
                query( get_start_scheduler_t /*tag*/ ) const noexcept
                {
                        return _promise->_scheduler();
                }

                [[nodiscard]] task_core_scheduler
                query( get_delegation_scheduler_t /*tag*/ ) const noexcept
                {
                        return _promise->_scheduler();
                }

                [[nodiscard]] _promise_debug_link const*
                query( _get_debug_parent_t /*tag*/ ) const noexcept
                        requires( DebugParent )
                {
                        return _promise;
                }
        };

        [[nodiscard]] _env get_env() const noexcept
        {
                return { this };
        }

        ECOR_NO_UNIQUE_ADDRESS trace_type trace;

protected:
        _cont_vtable_t const* _cont_vtable = nullptr;
        void*                 _cont_obj    = nullptr;
};

/// The `T`-independent promise of tasks with configuration `CFG`: `promise_owns_operations` turns
/// on all three of its optimizations.
template < typename CFG, typename ErrSigs >
using _promise_core_of = _promise_core<
    typename CFG::trace_type,
    ErrSigs,
    _task_cfg_promise_owns_operations< CFG >,
    _task_cfg_promise_owns_operations< CFG >,
    _task_cfg_promise_owns_operations< CFG >,
    _task_cfg_shared_await_suspend< CFG >,
    _task_cfg_debug_parent< CFG > >;

template < typename T >
struct _awaitable_expected
{
        _manual_slot< T > val;

        template < typename... Args >
        void set_value( Args&&... args ) noexcept( std::is_nothrow_constructible_v< T, Args... > )
        {
                val.reset();
                val.emplace( (Args&&) args... );
        }
};

template <>
struct _awaitable_expected< void >
{
        _awaitable_expected() noexcept = default;

        void set_value() noexcept
        {
        }
};

/// The type `co_await` returns for a sender that completes with values of the types in `Args`:
/// `void` for none, the type of a single one, and a `std::tuple` of them for more.
template < typename Args >
struct _awaitable_extract_type;

template < typename... Ts >
struct _awaitable_extract_type< _type_list< Ts... > >
{
        using type = std::tuple< Ts... >;
};

template < typename U >
struct _awaitable_extract_type< _type_list< U > >
{
        using type = U;
};

template <>
struct _awaitable_extract_type< _type_list<> >
{
        using type = void;
};

template < typename PromiseCore, typename ValueType >
struct _task_awaitable_base
{
        using value_type = ValueType;
        using _env       = env_type< PromiseCore >;

        /// Awaitable is never ready
        [[nodiscard]] constexpr bool await_ready() const noexcept
        {
                return false;
        }

        /// Resumes the coroutine when the operation completes. This assumes that the operation
        /// completed with a value, and returns the value if there is one. Undefined behavior if the
        /// operation completed with an error or was stopped.
        decltype( auto ) await_resume() noexcept
        {
                _promise->trace.on_await_resume( *this );
                if constexpr ( std::same_as< value_type, void > )
                        return;
                else
                        return static_cast< value_type&& >( *_exp.val );
        }

        void _bind( PromiseCore* p ) noexcept
        {
                this->_promise = p;
                this->_promise->trace.on_await_suspend( *this );
        }

        struct _receiver
        {
                using receiver_concept = receiver_t;

                _task_awaitable_base* _self;

                template < typename... Ts >
                void set_value( Ts&&... vals ) noexcept(
                    std::is_nothrow_constructible_v< value_type, Ts... > ||
                    std::same_as< value_type, void > )
                {
                        _self->_promise->trace.on_await_set_value( *_self, vals... );
                        _self->_exp.set_value( (Ts&&) vals... );
                        _self->_promise->_reschedule();
                }

                template < typename E >
                void set_error( E&& err )
                {
                        _self->_promise->trace.on_await_set_error( *_self, err );
                        _self->_promise->invoke_set_error( (E&&) err );
                }

                void set_stopped()
                {
                        _self->_promise->trace.on_await_set_stopped( *_self );
                        _self->_promise->invoke_set_stopped();
                }

                [[nodiscard]] _env get_env() const noexcept
                {
                        return _self->_promise->get_env();
                }
        };

protected:
        PromiseCore*           _promise = nullptr;
        ECOR_NO_UNIQUE_ADDRESS _awaitable_expected< value_type > _exp;
};

/// Awaitable type for co_awaiting on senders. This is the type returned by the operator co_await of
/// senders, and contains the state for the awaitable operation, including the expected result of
/// the operation and the operation state for the sender.
///
/// Awaitable resumes coroutine only on on_value signal.
///
template < typename PromiseCore, typename ValueType, typename Op >
struct _task_awaitable : _task_awaitable_base< PromiseCore, ValueType >
{
        using value_type = ValueType;
        using _base      = _task_awaitable_base< PromiseCore, ValueType >;

        template < typename S >
        _task_awaitable( S&& sender )
          : _base()
          , _op( ( (S&&) sender ).connect( typename _base::_receiver{ ._self = this } ) )
        {
                static_assert(
                    std::same_as< connect_type< S, typename _base::_receiver >, Op >,
                    "Awaitable op type must match the connected sender op" );
        }

        /// The operation state's receiver points at this object, so a returned awaitable must be
        /// built where it is used, never in a temporary. [class.temporary]/3 guarantees that for a
        /// class whose copy constructor is not trivial. Never defined, because nothing calls it.
        _task_awaitable( _task_awaitable const& ) noexcept;
        _task_awaitable& operator=( _task_awaitable const& ) = delete;

        using _base::await_ready;
        using _base::await_resume;

        /// Starts the operation state on awaiter suspension.
        template < typename P >
        void await_suspend( std::coroutine_handle< P > ch ) noexcept
        {
                if constexpr ( PromiseCore::_shared_await_suspend )
                        _suspend_shared( &ch.promise() );
                else
                        _suspend( &ch.promise() );
        }

        ECOR_NOINLINE void _suspend_shared( PromiseCore* p ) noexcept
        {
                _suspend( p );
        }

        template < typename Promise >
        void _suspend( Promise* p ) noexcept
        {
                _base::_bind( p );
                _op.start();
        }

        Op _op;
};

/// Awaitable of a task whose configuration sets `promise_owns_operations`. It keeps the operation
/// state in raw storage, so that it is trivially destructible; `await_suspend` starts the
/// operation state and leaves it to the promise, which destroys it when the coroutine resumes.
template < typename PromiseCore, typename ValueType, typename Op >
        requires( PromiseCore::_owns_awaited_op )
struct _task_awaitable< PromiseCore, ValueType, Op >
  : _task_awaitable_base< PromiseCore, ValueType >
{
        using value_type = ValueType;
        using _base      = _task_awaitable_base< PromiseCore, ValueType >;

        template < typename S >
        _task_awaitable( S&& sender )
        {
                static_assert(
                    std::same_as< connect_type< S, typename _base::_receiver >, Op >,
                    "Awaitable op type must match the connected sender op" );
                ::new ( (void*) _buf )
                    Op( ( (S&&) sender ).connect( typename _base::_receiver{ ._self = this } ) );
        }

        /// Not trivial, so that a returned awaitable is never built in a temporary: the operation
        /// state's receiver points at this object. Never defined, because nothing calls it.
        _task_awaitable( _task_awaitable const& ) noexcept;
        _task_awaitable& operator=( _task_awaitable const& ) = delete;

        using _base::await_ready;
        using _base::await_resume;

        /// Starts the operation state on awaiter suspension.
        template < typename P >
        void await_suspend( std::coroutine_handle< P > ch ) noexcept
        {
                if constexpr ( PromiseCore::_shared_await_suspend )
                        _suspend_shared( &ch.promise() );
                else
                        _suspend( &ch.promise() );
        }

        ECOR_NOINLINE void _suspend_shared( PromiseCore* p ) noexcept
        {
                _suspend( p );
        }

        template < typename Promise >
        void _suspend( Promise* p ) noexcept
        {
                _base::_bind( p );
                Op* op                           = std::launder( reinterpret_cast< Op* >( _buf ) );
                this->_promise->_awaited.cleanup = &_destroy;
                this->_promise->_awaited.op      = op;
                op->start();
        }

private:
        static void _destroy( void* op ) noexcept
        {
                static_cast< Op* >( op )->~Op();
        }

        alignas( Op ) unsigned char _buf[sizeof( Op )];
};

/// Awaiter used by ecor::suspend. Suspends the current task coroutine and re-queues it at the back
/// of the task_core's ready list, allowing other ready tasks to run first.
///
/// If the stop token in the task promise is already triggered at suspension time, the task
/// completes with set_stopped() and does not resume. No callbacks or allocations are involved;
/// code that never uses this type incurs zero overhead.
struct _suspend_awaiter
{
        [[nodiscard]] static bool await_ready() noexcept
        {
                return false;
        }

        template < typename Promise >
        void await_suspend( std::coroutine_handle< Promise > h ) const noexcept
        {
                auto& p = h.promise();
                if ( p.token.stop_requested() ) {
                        p.invoke_set_stopped();
                        return;
                }
                p._reschedule();
        }

        void await_resume() const noexcept
        {
        }
};

/// Yields the current task to the scheduler, placing it at the back of the ready queue so
/// that other tasks get a chance to run before this one resumes.
///
/// If a stop has already been requested (via the stop token propagated from the receiver)
/// at the point of suspension, the task completes with set_stopped() and does not resume.
///
/// Usage inside a task coroutine:
///   co_await ecor::suspend;
///
/// Zero overhead when not used: no callbacks, no allocations, no extra per-task state.
inline constexpr _suspend_awaiter suspend{};

/// The `return_value` or `return_void` of `Promise`, whichever its value type `Val` calls for: a
/// promise may declare only one of them. `co_return` only records its outcome; the receiver is
/// completed with it from the final awaiter's `await_suspend()`, once the coroutine is suspended.
template < typename Promise, typename Val >
struct _promise_return_mixin
{
        /// A body that catches an exception thrown after `co_return` may return again: the later
        /// value replaces the earlier one.
        void return_value( Val v )
        {
                auto* p = static_cast< Promise* >( this );
                p->trace.on_return( *p, v );
                _result.reset();
                _result.emplace( (Val&&) v );
        }

        /// Empties the slot, then hands its value to `deliver` as an rvalue.
        template < typename F >
        ECOR_FORCE_INLINE void _take_result( F&& deliver )
        {
                Val v = (Val&&) *_result;
                _result.reset();
                deliver( (Val&&) v );
        }

private:
        _manual_slot< Val > _result;
};

template < typename Promise >
struct _promise_return_mixin< Promise, void >
{
        void return_void()
        {
                auto* p = static_cast< Promise* >( this );
                p->trace.on_return( *p );
        }

        template < typename F >
        ECOR_FORCE_INLINE void _take_result( F&& deliver )
        {
                deliver();
        }
};

/// Whether an exception escaped a task's body. Without exceptions it is empty and always unset.
template < bool Exceptions >
struct _exception_flag
{
        void set() noexcept
        {
                _set = true;
        }

        [[nodiscard]] bool is_set() const noexcept
        {
                return _set;
        }

private:
        bool _set = false;
};

template <>
struct _exception_flag< false >
{
        static void set() noexcept
        {
        }

        [[nodiscard]] static constexpr bool is_set() noexcept
        {
                return false;
        }
};

/// Promise type for the task. This implements the promise interface required for C++ coroutines,
/// and inherits from `_promise_core` and the value mixin to provide the necessary
/// functionality for the task promise.
///
/// - Suspends on initial_suspend, is expected to run after start() is called on the operation state
///   returned by connect().
/// - Provides API for library to signal sender completions to the task's receiver, by invoking the
///   appropriate set_value, set_error, or set_stopped signals on the stored continuable object.
/// - Allows yielding errors that are compatible with the task's error signatures, by implementing
///   yield_value that forwards to the awaitable transformation of just_error sender.
/// - Provides the await_transform function that wraps any sender into _task_awaitable, which allows
///   co_awaiting on senders from the task coroutine.
///
/// `Exceptions` keeps the functions of files built with and without exceptions apart when both are
/// linked into one program.
template < typename Task, bool Exceptions = _has_exceptions >
struct _promise_type
  : _promise_core_of< typename Task::config_type, typename Task::_error_completions >,
    _promise_return_mixin< _promise_type< Task, Exceptions >, typename Task::value_type >
{
        using value_type = typename Task::value_type;
        using cfg_type   = typename Task::config_type;
        using trace_type = typename cfg_type::trace_type;
        using _base      = _promise_core_of< cfg_type, typename Task::_error_completions >;
        using vtable     = _task_cont_vtable<
            typename Task::_error_completions,
            set_value_signature< value_type > >;

        static_assert(
            std::is_same_v< value_type, std::remove_cv_t< value_type > >,
            "a task's value type must not be const or volatile" );
        static_assert(
            std::is_void_v< value_type > || std::is_nothrow_move_constructible_v< value_type >,
            "a task's value type must be nothrow move constructible" );

        _promise_type( _promise_type const& )            = delete;
        _promise_type& operator=( _promise_type const& ) = delete;

        void* operator new( std::size_t const sz, auto&& ctx, auto&&... /*args*/ ) noexcept
        {
                static_assert(
                    task_context< decltype( ctx ) >,
                    "the first argument of a task's coroutine must satisfy ecor::task_context; for a member function, that is the object" );
                static_assert(
                    alignof( _promise_type ) <= alignof( std::max_align_t ),
                    "Unsupported alignment" );
                /// XXX: we can't guarantee noexcept of the subcalls - try/catch?
                task_memory_resource& a = get_memory_resource( ctx );
                void*                 p = _promise_base::_alloc( sz, a );
                trace_type::on_alloc( ctx, sz, p );
                return p;
        }

        void operator delete( void* const ptr ) noexcept
        {
                /// XXX: we can't guarantee noexcept of the subcalls - try/catch?
                trace_type::on_dealloc( ptr );
                _promise_base::_dealloc( ptr );
        }

        /// Construct the promise base by extracting the task core from the context argument and
        /// initializing the token. `operator new` checks that `ctx` is a context. Without the cast,
        /// a query result that has to be converted to `task_core&` would select this constructor
        /// again.
        _promise_type( auto&& ctx, auto&&... s )
          : _promise_type( _tag< task_core >{}, static_cast< task_core& >( get_task_core( ctx ) ) )
        {
                this->trace.on_promise_construct( *this, ctx, s... );
        }

        /// Must stay out of line and apart from the coroutine's parameters: every coroutine's ramp
        /// calls it, and the coroutines of one task type share one copy.
        ECOR_NOINLINE _promise_type( _tag< task_core > /*tag*/, task_core& core )
          : _base( core, _node_resume() )
        {
        }

        static constexpr schedulable::resume_fn _node_resume() noexcept
        {
                if constexpr ( _base::_lazy_node )
                        return &_resume_from_node;
                else
                        return &schedulable::_resume_of< _promise_type >;
        }

        static void _resume_from_node( schedulable::node_t& node )
        {
                std::coroutine_handle< _promise_type >::from_address(
                    static_cast< _promise_sched_node& >( node )._coro.address() )
                    .promise()
                    ._resume();
        }

        static Task get_return_object_on_allocation_failure()
        {
                return { nullptr, task_error::task_allocation_failure };
        }

        Task get_return_object()
        {
                return { std::coroutine_handle< _promise_type >::from_promise( *this ) };
        }

        template < typename E >
                requires( _vtable_can_call_error< vtable, E > )
        auto yield_value( with_error< E > error )
        {
                // Bypass await_transform's exact-type signature check: _vtable_can_call_error
                // already guarantees dispatch works (including implicit conversions). Build the
                // _task_awaitable directly so the static_assert in await_transform is not hit.
                using S      = _just_error< E >;
                using recv_t = typename _task_awaitable_base< _base, void >::_receiver;
                using op_t   = connect_type< S, recv_t >;
                return _task_awaitable< _base, void, op_t >{
                    just_error( std::move( error.error ) ) };
        }

        template < typename T >
        decltype( auto ) await_transform( T&& x ) noexcept
        {
                using U = std::remove_cvref_t< T >;
                if constexpr ( sender< U > ) {
                        using compls = _sender_completions_t< U, typename _base::_env >;
                        using errs   = _filter_errors_of_t< compls >;
                        static_assert(
                            _sig_is_underset_of< errs, typename Task::_error_completions >,
                            "Error signatures are not compatible" );
                        using vals = _value_completion< compls >;
                        static_assert(
                            vals::count <= 1,
                            "Sender used in co_await must only complete with a single set_value signature" );
                        using value_type =
                            typename _awaitable_extract_type< typename vals::args >::type;
                        using recv_t =
                            typename _task_awaitable_base< _base, value_type >::_receiver;
                        using op_t = connect_type< T, recv_t >;
                        return _task_awaitable< _base, value_type, op_t >{ (T&&) x };
                } else {
                        return (T&&) x;
                }
        }

        /// Only records that the body threw; `_complete()` delivers the error.
        void unhandled_exception() noexcept
        {
                this->trace.on_unhandled_exception( *this );
                _threw.set();
        }

        void _resume()
        {
                this->_destroy_await_op();
                this->trace.on_resume( *this );
                std::coroutine_handle<> const h =
                    std::coroutine_handle< _promise_type >::from_promise( *this );
                h.resume();
        }

        template < typename... U >
        void invoke_set_value( U&&... v )
        {
                this->trace.on_set_value( *this, v... );
                ECOR_ASSERT( this->_cont_vtable );
                if ( this->_cont_vtable ) {
                        auto* r = std::exchange( this->_cont_vtable, nullptr );
                        static_cast< vtable const* >( r )->invoke(
                            set_value_t{}, this->_cont_obj, (U&&) v... );
                }
        }

        /// Completes the receiver from `await_suspend()`, where the coroutine is suspended, so
        /// that the receiver may destroy the operation state, and with it the frame.
        struct _final_awaiter
        {
                [[nodiscard]] constexpr bool await_ready() const noexcept
                {
                        return false;
                }

                void await_suspend( std::coroutine_handle< _promise_type > h ) noexcept
                {
                        h.promise()._complete();
                }

                void await_resume() const noexcept
                {
                }
        };

        _final_awaiter final_suspend() noexcept
        {
                this->trace.on_final_suspend( *this );
                return {};
        }

        /// Completes the receiver with the task's result, or with
        /// `task_error::task_unhandled_exception` when an exception escaped the body. The receiver
        /// may destroy the coroutine, so nothing may touch `*this` afterwards.
        ECOR_NOINLINE void _complete() noexcept
        {
                if ( _threw.is_set() ) {
                        this->invoke_set_error(
                            cfg_type::convert_error( task_error::task_unhandled_exception ) );
                        return;
                }
                this->_take_result( [this]< typename... V >( V&&... v ) {
                        this->invoke_set_value( (V&&) v... );
                } );
        }

private:
        /// Must stay the last member: files built with and without exceptions pass each other's
        /// tasks around, so the rest of the layout must not depend on `Exceptions`.
        ECOR_NO_UNIQUE_ADDRESS _exception_flag< Exceptions > _threw;
};

/// Operation state for the task sender. This is the type returned by the connect() function of the
/// task sender, and it contains the state for the operation of starting the task, including the
/// coroutine handle for the task promise, the receiver to which the task will send its completion
/// signals, and any error that occurred during the setup of the operation. The start() function of
/// this type is called to start the task, which will resume the task coroutine and begin its
/// execution.
template < typename T, task_config CFG, typename R >
struct _task_op
{
        using promise_type            = _promise_type< task< T, CFG > >;
        using operation_state_concept = operation_state_t;

        _task_op() noexcept = default;
        _task_op( unsigned char err, std::coroutine_handle< promise_type > h, R r ) noexcept(
            std::is_nothrow_move_constructible_v< R > )
          : _h( h )
          , _recv( std::move( r ) )
          , _error( err )
        {
        }

        _task_op( _task_op const& )            = delete;
        _task_op& operator=( _task_op const& ) = delete;
        _task_op( _task_op&& other ) noexcept
          : _h( std::exchange( other._h, nullptr ) )
          , _recv( std::move( other._recv ) )
          , _error( std::exchange( other._error, (unsigned char) task_error::none ) )
        {
        }

        _task_op& operator=( _task_op&& other ) noexcept
        {
                if ( this == &other )
                        return *this;
                _task_op cpy{ std::move( other ) };
                std::swap( _h, cpy._h );
                std::swap( _recv, cpy._recv );
                std::swap( _error, cpy._error );
                return *this;
        }

        /// Start the task by resuming the task coroutine. If there was an error during the setup of
        /// the operation, such as an allocation failure or the task being already started, then the
        /// error is sent to the receiver instead of starting the task.
        ///
        /// If the task was successfully started, then the task coroutine will be resumed and will
        /// begin its execution, and the completion signals from the task will be sent to the
        /// receiver when the task completes.
        ///
        /// Coroutine is not resumed in this call, but rather scheduled to be resumed by the task
        /// core.
        ///
        void start()
        {
                if constexpr ( !unstoppable_token< _stop_token_of_t< env_type< R > > > )
                        if ( _h )
                                _h.promise().token = ecor::get_stop_token( ecor::get_env( _recv ) );
                if constexpr ( promise_type::_has_debug_parent )
                        if ( _h )
                                _h.promise()._debug_parent =
                                    _get_debug_parent( ecor::get_env( _recv ) );
                if ( promise_type::_base::template _start_op< CFG >(
                         _error,
                         _h,
                         _h ? &_h.promise() : nullptr,
                         _vtable_of< R, R, typename promise_type::vtable >,
                         &_recv ) )
                        _h.promise().trace.on_op_start( *this );
        }

        void clear()
        {
                if ( _h )
                        _h.promise()._destroy_coroutine( _h );
                _h     = {};
                _recv  = {};
                _error = (unsigned char) task_error::none;
        }

        operator bool()
        {
                return this->_h && !this->_h.done();
        }

        /// Destroy the task operation. Destroys the coroutine handle if valid, covering both
        /// coroutines still suspended mid-execution and coroutines parked at final_suspend
        /// (done() == true). The final awaiter leaves the coroutine suspended, so the runtime does
        /// not free the frame automatically — the holder of the handle is responsible in all cases.
        /// Destroying an unfinished task does not complete its receiver.
        ///
        ~_task_op()
        {
                if ( this->_h )
                        this->_h.promise()._destroy_coroutine( this->_h );
        }

        std::coroutine_handle< promise_type > _h;
        R                                     _recv;
        /// Meaningful only while `_h` is null, indeterminate otherwise: an `unsigned char`, the one
        /// type whose indeterminate value may be copied.
        unsigned char _error = (unsigned char) task_error::none;
};

/// Task type that represents an asynchronous operation that is implemented as a coroutine and is a
/// sender.
///
/// The task type is parameterized by the value type it provides, and an optional configuration type
/// that specifies additional behavior during compilation.
///
/// Task expectes argument satisfying task_context concept to be passed to the coroutine as first
/// argument. This is used to provide the task with necessary runtime resources, such as the task
/// core for scheduling and the task memory resource for dynamic memory allocation.
///
/// Task can be scheduled and processed as normal sender in the sender/receiver framework. The task
/// has capability to co_await any sender as long as:
///  - The sender has at most one set_value completion_signature.
///  - The sender has only set_error completions that are compatible with the current task.
///  - Note: The sender can have set_stopped completion signature.
/// As a consequence of task being a sender and being able to await sender - tasks can await other
/// tasks.
///
/// Task always starts suspended and only starts execution after start() was called on the operation
/// state returned by connect().
///
/// When co_awaiting on a sender, the task will suspend until the sender completes, value signal
/// of sender does not immediately resume the task, but instead the task is scheduled to be resumed
/// by the task core. In case of an error or stop signal from the sender, the task will not be
/// resumed, but instead the error or stop signal will be immediately propagated to the task's
/// receiver, and the task will be considered completed and will be destructed.
///
/// Task completion signature is always fixed and independent of the content of the coroutine
/// itself, or the receiver environment:
///   - set_value_t( value_type ) where value_type is the type specified by the user as the first
///     template parameter of the task. If the value type is void, then the set_value signature is
///     set_value_t().
///   - set_error_t( task_error ) - This is the default error signature that all tasks have, and it
///     is used to report internal task errors such as allocation failures or a task started twice.
///     Custom task configurations map these internal errors to their own declared error type via
///     `convert_error(task_error)`.
///   - Additional error signatures specified by the user in the task configuration.
///   - set_stopped_t() - This is used to report that the task was stopped before it could complete,
///     either by the user or by the library.
///
/// The value type must be nothrow move constructible, not `const` or `volatile`, and aligned to no
/// more than `std::max_align_t`. The receiver gets the task's result from a `noexcept` context, so
/// a completion that throws terminates.
///
/// A task may return a reference. It must not refer to a local of the coroutine: those are
/// destroyed before the receiver gets it.
///
template < typename T, task_config CFG >
struct task
{
        using sender_concept = sender_t;
        using value_type     = T;
        using config_type    = CFG;
        using promise_type   = _promise_type< task >;

        using _error_completions = typename CFG::error_signatures;

        using completion_signatures =
            _sigs_append_t< _error_completions, set_value_signature< T >, set_stopped_t() >;

        /// Constructor used by promise_type for coroutine creation.
        task( std::coroutine_handle< promise_type > handle ) noexcept
          : _h( handle )
        {
        }

        task( std::nullptr_t /*handle*/, task_error error ) noexcept
          : _error( (unsigned char) error )
        {
        }

        task( task const& )            = delete;
        task& operator=( task const& ) = delete;
        task( task&& other ) noexcept
          : _h( std::exchange( other._h, nullptr ) )
          , _error( std::exchange( other._error, (unsigned char) task_error::none ) )
        {
        }

        task& operator=( task&& other ) noexcept
        {
                if ( this != &other ) {
                        task tmp = std::move( other );
                        std::swap( _h, tmp._h );
                        std::swap( _error, tmp._error );
                }
                return *this;
        }

        /// Connect the task to a receiver. This returns an operation state that can be started to
        /// begin the execution of the task.
        ///
        /// The operation is expected to be destructive, the task can't be connected again after
        /// connect call.
        ///
        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, task< T, CFG > >,
                    "Receiver does not satisfy the requirements for the task's completion signatures" );
                auto tmp = _h;
                _h       = nullptr;
                return _task_op< T, CFG, R >{ _error, std::move( tmp ), std::move( receiver ) };
        }

        ~task()
        {
                if ( _h )
                        _h.destroy();
        }

private:
        std::coroutine_handle< promise_type > _h;
        /// Meaningful only while `_h` is null, indeterminate otherwise: an `unsigned char`, the one
        /// type whose indeterminate value may be copied.
        unsigned char _error;
};

/// -------------------------------------------------------------------------------

/// `Count` holds the number of operands plus one.
template < typename Count >
struct _when_core
{
        using finish_fn = void ( * )( _when_core&, bool destroy ) noexcept;

        explicit _when_core( Count pending ) noexcept
          : _pending( pending )
        {
        }

        /// Arrives after the stop request, so that no completion inside it is the last one,
        /// which may destroy this object.
        ECOR_NOINLINE void _finish_with( finish_fn finish ) noexcept
        {
                _finish = finish;
                _stop.request_stop();
                _arrive();
        }

        ECOR_NOINLINE void _arrive() noexcept
        {
                if ( --_pending == 0 )
                        _finish( *this, false );
        }

        /// The stop request counts as a completion in flight, so that no completion inside it is
        /// the last one.
        ECOR_NOINLINE void _stop_all() noexcept
        {
                ++_pending;
                _stop.request_stop();
                _arrive();
        }

        inplace_stop_source _stop;
        finish_fn           _finish = nullptr;
        Count               _pending;
};

template < typename Count >
struct _when_on_stop
{
        _when_core< Count >* _op;

        void operator()() noexcept
        {
                _op->_stop_all();
        }
};

/// The completion `Tag( A... )`, holding its arguments until `deliver()`.
template < typename Sig >
struct _kept_completion;

template < typename Tag, typename... A >
struct _kept_completion< Tag( A... ) >
{
        template < typename... Args >
                requires( std::constructible_from< std::tuple< A... >, Args... > )
        explicit _kept_completion( Args&&... args )
          : _args( (Args&&) args... )
        {
        }

        /// `r` may destroy this object.
        template < typename R >
        void deliver( R& r )
        {
                std::apply(
                    [&]( A&... a ) {
                            if constexpr ( std::same_as< Tag, set_value_t > )
                                    r.set_value( std::move( a )... );
                            else if constexpr ( std::same_as< Tag, set_error_t > )
                                    r.set_error( std::move( a )... );
                            else
                                    r.set_stopped();
                    },
                    _args );
        }

private:
        std::tuple< A... > _args;
};

template < typename Env >
struct _when_env
{
        inplace_stop_token         _token;
        ECOR_NO_UNIQUE_ADDRESS Env _env;

        [[nodiscard]] inplace_stop_token query( get_stop_token_t /*tag*/ ) const noexcept
        {
                return _token;
        }

        template < typename Tag >
                requires(
                    !std::same_as< Tag, get_stop_token_t > &&
                    requires( Env const& e, Tag t ) { e.query( t ); } )
        [[nodiscard]] decltype( auto ) query( Tag t ) const noexcept
        {
                return _env.query( t );
        }
};

template < typename R, typename Sigs, typename Count >
struct _when_any_op_base;

template < typename R, typename... Sigs, typename Count >
struct _when_any_op_base< R, completion_signatures< Sigs... >, Count > : _when_core< Count >
{
        template < typename Sig >
        using _stored_t = _kept_completion< Sig >;

        using _env_t    = std::remove_cvref_t< env_type< R > >;
        using _rtoken_t = _stop_token_of_t< _env_t >;

        static constexpr bool _stoppable = !unstoppable_token< _rtoken_t >;
        static constexpr bool _trivial =
            ( std::is_trivially_destructible_v< _stored_t< Sigs > > && ... );
        static constexpr std::size_t _result_size = std::max( { sizeof( _stored_t< Sigs > )... } );
        static constexpr std::size_t _result_align =
            std::max( { alignof( _stored_t< Sigs > )... } );

        using _callback_t = typename _rtoken_t::template callback_type< _when_on_stop< Count > >;

        struct _r
        {
                using receiver_concept = receiver_t;

                _when_any_op_base* _op;

                template < typename... Args >
                void set_value( Args&&... args ) noexcept
                {
                        _op->template _complete< set_value_t( std::decay_t< Args >... ) >(
                            (Args&&) args... );
                }

                template < typename E >
                void set_error( E&& e ) noexcept
                {
                        _op->template _complete< set_error_t( std::decay_t< E > ) >( (E&&) e );
                }

                void set_stopped() noexcept
                {
                        _op->template _complete< set_stopped_t() >();
                }

                [[nodiscard]] _when_env< _env_t > get_env() const noexcept
                {
                        return { _op->_stop.get_token(), ecor::get_env( _op->_recv ) };
                }
        };

        _when_any_op_base( R r, Count pending ) noexcept(
            std::is_nothrow_move_constructible_v< R > )
          : _when_core< Count >( pending )
          , _recv( std::move( r ) )
        {
        }

        ~_when_any_op_base()
                requires( _trivial )
        = default;

        ~_when_any_op_base()
                requires( !_trivial )
        {
                if ( this->_finish )
                        this->_finish( *this, true );
        }

        template < typename Sig, typename... Args >
        void _complete( Args&&... args ) noexcept
        {
                static_assert(
                    _contains_type< Sig, Sigs... >::value,
                    "an operand completed with a signature its completion signatures do not list" );
                if ( this->_finish ) {
                        this->_arrive();
                        return;
                }
                ::new ( static_cast< void* >( _result ) ) _stored_t< Sig >( (Args&&) args... );
                this->_finish_with( &_finish_of< Sig > );
        }

        bool _finish_stopped() noexcept
        {
                if constexpr ( _stoppable ) {
                        _rcb.reset();
                        if ( get_stop_token( ecor::get_env( _recv ) ).stop_requested() ) {
                                _recv.set_stopped();
                                return true;
                        }
                }
                return false;
        }

        template < typename Sig >
        static void _finish_of( _when_core< Count >& core, bool destroy ) noexcept
        {
                auto& op     = static_cast< _when_any_op_base& >( core );
                auto& stored = *std::launder( reinterpret_cast< _stored_t< Sig >* >( op._result ) );
                if ( destroy ) {
                        std::destroy_at( &stored );
                        return;
                }
                if ( op._finish_stopped() )
                        return;
                stored.deliver( op._recv );
        }

        R _recv;
        /// Holds the first completion's `_stored_t` whenever `_finish` is set.
        alignas( _result_align ) unsigned char _result[_result_size];
        ECOR_NO_UNIQUE_ADDRESS std::conditional_t< _stoppable, std::optional< _callback_t >, unit >
                               _rcb;
};

template < typename R, typename... Ss >
struct _when_any_ops
{
        explicit _when_any_ops( R /*r*/ ) noexcept
        {
        }

        static void start() noexcept
        {
        }
};

template < typename R, typename S, typename... Ss >
struct _when_any_ops< R, S, Ss... > : _when_any_ops< R, Ss... >
{
        _when_any_ops( R r, S& s, Ss&... ss )
          : _when_any_ops< R, Ss... >( r, ss... )
          , _op( std::move( s ).connect( r ) )
        {
        }

        void start()
        {
                _op.start();
                _when_any_ops< R, Ss... >::start();
        }

        connect_type< S, R > _op;
};

template < typename R, typename Sigs, typename... Ss >
struct _when_any_op : _when_any_op_base< R, Sigs, _uint_for_t< sizeof...( Ss ) + 1 > >
{
        using operation_state_concept = operation_state_t;
        using _count_t                = _uint_for_t< sizeof...( Ss ) + 1 >;
        using _base                   = _when_any_op_base< R, Sigs, _count_t >;
        using _r                      = typename _base::_r;

        _when_any_op( R r, Ss&... ss )
          : _base( std::move( r ), sizeof...( Ss ) )
          , _ops( _r{ this }, ss... )
        {
        }

        /// Touches nothing after the operands' `start()`: the last may destroy this object.
        void start() noexcept
        {
                if constexpr ( _base::_stoppable )
                        this->_rcb.emplace(
                            get_stop_token( ecor::get_env( this->_recv ) ),
                            _when_on_stop< _count_t >{ this } );
                _ops.start();
        }

        _when_any_ops< _r, Ss... > _ops;
};

template < typename... Ss >
struct _when_any_sender
{
        using sender_concept = sender_t;

        _when_any_sender( Ss... ss )
          : _ss( std::move( ss )... )
        {
        }

        template < typename S, typename Env >
        using _operand_completions = _decay_sigs_t< _sender_completions_t< S, _when_env< Env > > >;

        template < typename Env >
        using _stopped = std::conditional_t<
            unstoppable_token< _stop_token_of_t< Env > >,
            completion_signatures<>,
            completion_signatures< set_stopped_t() > >;

        template < typename Env >
        using _completions = _sigs_merge_t< _operand_completions< Ss, Env >..., _stopped< Env > >;

        template < typename R >
        using _op_t =
            _when_any_op< R, _completions< std::remove_cvref_t< env_type< R > > >, Ss... >;

        template < typename Env >
        _completions< std::remove_cvref_t< Env > >
        get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        template < receiver R >
        _op_t< R > connect( R receiver )
        {
                static_assert(
                    receiver_for< R, _when_any_sender >,
                    "Receiver does not satisfy the requirements for the combined completion signatures of the senders" );
                return std::apply(
                    [&]( Ss&... ss ) {
                            return _op_t< R >( std::move( receiver ), ss... );
                    },
                    _ss );
        }

        template < sender S >
        _when_any_sender< Ss..., S > _append( S s ) &&
        {
                return std::apply(
                    [&]( Ss&... ss ) {
                            return _when_any_sender< Ss..., S >(
                                std::move( ss )..., std::move( s ) );
                    },
                    _ss );
        }

private:
        std::tuple< Ss... > _ss;
};

/// Starts every sender and, once all have completed, completes with the first completion,
/// value, error or stopped; the others are asked to stop and their completions dropped. A
/// receiver whose stop was requested gets `set_stopped()`. `a || b` builds the same sender.
///
/// Usage: `auto v = co_await ecor::when_any( a.schedule(), b.schedule() );`
struct _when_any_t
{
        template < sender... Ss >
                requires( sizeof...( Ss ) > 0 )
        _when_any_sender< Ss... > operator()( Ss... ss ) const
        {
                return { std::move( ss )... };
        }
};

inline constexpr _when_any_t when_any{};

template < sender S1, sender S2 >
_when_any_sender< S1, S2 > operator||( S1 s1, S2 s2 )
{
        return { std::move( s1 ), std::move( s2 ) };
}

template < sender... Ss, sender S >
_when_any_sender< Ss..., S > operator||( _when_any_sender< Ss... > o, S s )
{
        return std::move( o )._append( std::move( s ) );
}

/// -------------------------------------------------------------------------------

/// Where `when_all` keeps one operand's values, of the types in `Args`, until every operand has
/// completed.
template < typename Args >
struct _when_all_slot;

template < typename... Ts >
struct _when_all_slot< _type_list< Ts... > >
{
        _manual_slot< std::tuple< Ts... > > _v;

        template < typename... Args >
        void store( Args&&... args )
        {
                _v.emplace( (Args&&) args... );
        }

        [[nodiscard]] auto refs() noexcept
        {
                return std::apply(
                    []( auto&... a ) {
                            return std::forward_as_tuple( a... );
                    },
                    *_v );
        }
};

template <>
struct _when_all_slot< _type_list<> >
{
        void store() noexcept
        {
        }

        [[nodiscard]] static std::tuple<> refs() noexcept
        {
                return {};
        }
};

template < typename R, typename Sigs, typename Count, typename... Slots >
struct _when_all_op_base;

/// The part of `when_all`'s operation state that its operands' receivers reach: the counting
/// core shared with `when_any`, the values of each operand, and the first error.
template < typename R, typename... Sigs, typename Count, typename... Slots >
struct _when_all_op_base< R, completion_signatures< Sigs... >, Count, Slots... >
  : _when_core< Count >
{
        using _core_t   = _when_core< Count >;
        using _env_t    = std::remove_cvref_t< env_type< R > >;
        using _rtoken_t = _stop_token_of_t< _env_t >;

        template < typename Sig >
        struct _error_of
        {
                using type = std::tuple<>;
        };

        template < typename E >
        struct _error_of< set_error_t( E ) >
        {
                using type = std::tuple< E >;
        };

        static constexpr bool _has_values = ( _is_sig_of< set_value_t, Sigs > || ... );
        static constexpr bool _stoppable  = !unstoppable_token< _rtoken_t >;
        static constexpr bool _trivial =
            ( std::is_trivially_destructible_v< typename _error_of< Sigs >::type > && ... );
        static constexpr std::size_t _error_size =
            std::max( { std::size_t{ 1 }, sizeof( typename _error_of< Sigs >::type )... } );
        static constexpr std::size_t _error_align =
            std::max( { std::size_t{ 1 }, alignof( typename _error_of< Sigs >::type )... } );

        using _callback_t = typename _rtoken_t::template callback_type< _when_on_stop< Count > >;

        template < std::size_t I >
        struct _r
        {
                using receiver_concept = receiver_t;

                _when_all_op_base* _op;

                template < typename... Args >
                void set_value( Args&&... args ) noexcept
                {
                        _op->template _value< I >( (Args&&) args... );
                }

                template < typename E >
                void set_error( E&& e ) noexcept
                {
                        _op->_error( (E&&) e );
                }

                void set_stopped() noexcept
                {
                        _op->_stopped();
                }

                [[nodiscard]] _when_env< _env_t > get_env() const noexcept
                {
                        return { _op->_stop.get_token(), ecor::get_env( _op->_recv ) };
                }
        };

        _when_all_op_base( R r, Count pending ) noexcept(
            std::is_nothrow_move_constructible_v< R > )
          : _core_t( pending )
          , _recv( std::move( r ) )
        {
        }

        ~_when_all_op_base()
                requires( _trivial )
        = default;

        ~_when_all_op_base()
                requires( !_trivial )
        {
                if ( this->_finish )
                        this->_finish( *this, true );
        }

        /// Values are kept only while nothing has failed.
        template < std::size_t I, typename... Args >
        void _value( Args&&... args ) noexcept
        {
                if ( this->_finish == &_finish_values )
                        std::get< I >( _slots ).store( (Args&&) args... );
                this->_arrive();
        }

        /// The first error wins, even over an earlier stop; later errors are dropped.
        template < typename E >
        void _error( E&& e ) noexcept
        {
                using sig_t = set_error_t( std::decay_t< E > );
                static_assert(
                    _contains_type< sig_t, Sigs... >::value,
                    "an operand completed with an error its completion signatures do not list" );
                if ( this->_finish != &_finish_values && this->_finish != &_finish_stopped ) {
                        this->_arrive();
                        return;
                }
                ::new ( static_cast< void* >( _error_buf ) )
                    std::tuple< std::decay_t< E > >( (E&&) e );
                this->_finish_with( &_finish_error< std::decay_t< E > > );
        }

        void _stopped() noexcept
        {
                if ( this->_finish == &_finish_values )
                        this->_finish_with( &_finish_stopped );
                else
                        this->_arrive();
        }

        void _forget_receiver_stop() noexcept
        {
                if constexpr ( _stoppable )
                        _rcb.reset();
        }

        static void _finish_values( _core_t& core, bool destroy ) noexcept
        {
                if ( destroy )
                        return;
                auto& op = static_cast< _when_all_op_base& >( core );
                op._forget_receiver_stop();
                if constexpr ( _has_values )
                        std::apply(
                            [&]( auto&&... v ) {
                                    op._recv.set_value( std::move( v )... );
                            },
                            std::apply(
                                []( auto&... slot ) {
                                        return std::tuple_cat( slot.refs()... );
                                },
                                op._slots ) );
        }

        static void _finish_stopped( _core_t& core, bool destroy ) noexcept
        {
                if ( destroy )
                        return;
                auto& op = static_cast< _when_all_op_base& >( core );
                op._forget_receiver_stop();
                if constexpr ( _contains_type< set_stopped_t(), Sigs... >::value )
                        op._recv.set_stopped();
        }

        template < typename E >
        static void _finish_error( _core_t& core, bool destroy ) noexcept
        {
                auto& op = static_cast< _when_all_op_base& >( core );
                auto& stored =
                    *std::launder( reinterpret_cast< std::tuple< E >* >( op._error_buf ) );
                if ( destroy ) {
                        std::destroy_at( &stored );
                        return;
                }
                op._forget_receiver_stop();
                op._recv.set_error( std::move( std::get< 0 >( stored ) ) );
        }

        R                      _recv;
        std::tuple< Slots... > _slots;
        /// Holds the first error, as a `std::tuple< E >`, whenever `_finish` is an error's.
        alignas( _error_align ) unsigned char _error_buf[_error_size];
        ECOR_NO_UNIQUE_ADDRESS std::conditional_t< _stoppable, std::optional< _callback_t >, unit >
                               _rcb;
};

template < typename Base, std::size_t I, typename... Ss >
struct _when_all_ops
{
        explicit _when_all_ops( Base* /*op*/ ) noexcept
        {
        }

        static void start() noexcept
        {
        }
};

template < typename Base, std::size_t I, typename S, typename... Ss >
struct _when_all_ops< Base, I, S, Ss... > : _when_all_ops< Base, I + 1, Ss... >
{
        using _r = typename Base::template _r< I >;

        _when_all_ops( Base* op, S& s, Ss&... ss )
          : _when_all_ops< Base, I + 1, Ss... >( op, ss... )
          , _op( std::move( s ).connect( _r{ op } ) )
        {
        }

        void start()
        {
                _op.start();
                _when_all_ops< Base, I + 1, Ss... >::start();
        }

        connect_type< S, _r > _op;
};

template < typename R, typename Sigs, typename Slots, typename... Ss >
struct _when_all_op;

template < typename R, typename Sigs, typename... Slots, typename... Ss >
struct _when_all_op< R, Sigs, std::tuple< Slots... >, Ss... >
  : _when_all_op_base< R, Sigs, _uint_for_t< sizeof...( Ss ) + 1 >, Slots... >
{
        using operation_state_concept = operation_state_t;
        using _count_t                = _uint_for_t< sizeof...( Ss ) + 1 >;
        using _base                   = _when_all_op_base< R, Sigs, _count_t, Slots... >;

        explicit _when_all_op( R r, Ss&... ss )
          : _base( std::move( r ), sizeof...( Ss ) )
          , _ops( this, ss... )
        {
        }

        /// Touches nothing after the operands' `start()`: the last may destroy this object.
        void start() noexcept
        {
                this->_finish = &_base::_finish_values;
                if constexpr ( _base::_stoppable )
                        this->_rcb.emplace(
                            get_stop_token( ecor::get_env( this->_recv ) ),
                            _when_on_stop< _count_t >{ this } );
                _ops.start();
        }

        _when_all_ops< _base, 0, Ss... > _ops;
};

/// What `when_all` over the senders `Ss...` completes with when its receiver's environment is
/// `Env`.
template < typename Env, typename... Ss >
struct _when_all_traits
{
        template < typename S >
        using _sigs = _decay_sigs_t< _sender_completions_t< S, _when_env< Env > > >;

        template < typename S >
        using _value = _value_completion< _sigs< S > >;

        static_assert(
            ( ( _value< Ss >::count <= 1 ) && ... ),
            "when_all takes senders that each complete with at most one kind of value" );

        static constexpr bool _all_have_value = ( ( _value< Ss >::count == 1 ) && ... );

        using _all_values = _type_list_cat_t< typename _value< Ss >::args... >;
        using _value_sigs = std::conditional_t<
            _all_have_value,
            _set_value_of_t< _all_values >,
            completion_signatures<> >;

        using completions =
            _sigs_merge_t< _value_sigs, _filter_out_t< set_value_t, _sigs< Ss > >... >;

        using slots = std::tuple< _when_all_slot< typename _value< Ss >::args >... >;
};

template < typename... Ss >
struct _when_all_sender
{
        using sender_concept = sender_t;

        explicit _when_all_sender( Ss... ss )
          : _ss( std::move( ss )... )
        {
        }

        template < typename Env >
        using _traits = _when_all_traits< std::remove_cvref_t< Env >, Ss... >;

        template < typename R >
        using _op_t = _when_all_op<
            R,
            typename _traits< env_type< R > >::completions,
            typename _traits< env_type< R > >::slots,
            Ss... >;

        template < typename Env >
        typename _traits< Env >::completions get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        template < receiver R >
        _op_t< R > connect( R receiver )
        {
                static_assert(
                    receiver_for< R, _when_all_sender >,
                    "Receiver does not satisfy the requirements for the combined completion signatures of the senders" );
                return std::apply(
                    [&]( Ss&... ss ) {
                            return _op_t< R >( std::move( receiver ), ss... );
                    },
                    _ss );
        }

private:
        std::tuple< Ss... > _ss;
};

/// Starts every sender and, once all have completed with a value, completes with all their values
/// in operand order. The first error or stop asks the others to stop; once every operand has
/// completed, the first error is delivered, or `set_stopped()`. An error outranks an earlier stop.
/// A stop requested by the receiver reaches every operand; values that all operands still
/// deliver are passed on. Each operand completes with at most one kind of value.
///
/// Usage: `auto [t, p] = co_await ecor::when_all( read_temperature( bus ), read_pressure( bus ) );`
struct _when_all_t
{
        template < sender... Ss >
                requires( sizeof...( Ss ) > 0 )
        _when_all_sender< Ss... > operator()( Ss... ss ) const
        {
                return _when_all_sender< Ss... >( std::move( ss )... );
        }
};

inline constexpr _when_all_t when_all{};

/// -------------------------------------------------------------------------------

template < sender S >
struct _as_variant
{
        using sender_concept = sender_t;

        template < typename Env >
        using _s_completions = _sender_completions_t< S, Env >;

        /// All set_value completions of the sender, with their value types decayed and wrapped
        /// in a `std::variant`. Decaying is what makes this usable over a sender that completes
        /// with a reference: the variant takes its own copy while the reference is still valid.
        template < typename Env >
        using _values = typename _filter_map_tag<
            std::variant<>,
            set_value_t,
            _s_completions< Env >,
            _decay_t >::type;

        template < typename Env >
        using _completions = _sigs_concat_t<
            completion_signatures< set_value_t( _values< Env > ) >,
            _filter_out_t< set_value_t, _s_completions< Env > > >;

        _as_variant( S s )
          : _s( std::move( s ) )
        {
        }

        template < typename Env >
        _completions< Env > get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }


        template < typename R >
        struct _recv : R
        {
                using receiver_concept = receiver_t;

                _recv( R r )
                  : R( std::move( r ) )
                {
                }

                using _env       = env_type< R >;
                using value_type = _values< _env >;

                template < typename T >
                void set_value( T&& val ) noexcept
                {
                        R::set_value( value_type{ (T&&) val } );
                }
        };

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    is_all_singular_v< _s_completions< env_type< R > > >,
                    "All set_value signatures of sender must be singular (exactly one argument) to use as_variant" );
                return std::move( _s ).connect( _recv< R >{ std::move( receiver ) } );
        }

        /// Completes where `S` does.
        [[nodiscard]] env_type< S > get_env() const noexcept
        {
                return ecor::get_env( _s );
        }

private:
        S _s;
};

/// CPO for transforming a sender to have its set_value completions wrapped in a std::variant. This
/// is useful for cases where a sender has multiple set_value completions with different value
/// types, and the user wants to unify them into a single set_value completion with a std::variant
/// of the value types.
///
/// Expects that all set_value completions of the sender have exactly one argument, and the
/// resulting set_value completion of the transformed sender will have a single argument of type
/// std::variant of the original value types.
///
inline constexpr struct as_variant_t : sender_adaptor_closure< as_variant_t >
{
        template < sender S >
        auto operator()( S s ) const
        {
                return _as_variant< S >{ std::move( s ) };
        }

} as_variant{};

/// -------------------------------------------------------------------------------

template < sender S >
struct _err_to_val
{
        using sender_concept = sender_t;

        template < typename Env >
        using _s_completions = _sender_completions_t< S, Env >;

        template < typename Env >
        using _s_errors_as_val = typename _filter_map_tag<
            completion_signatures<>,
            set_error_t,
            _s_completions< Env >,
            _sig_generator_t< set_value_t >::type >::type;

        template < typename Env >
        using _completions = _sigs_concat_t<
            _filter_out_t< set_error_t, _s_completions< Env > >,
            _s_errors_as_val< Env > >;

        template < typename Env >
        _completions< Env > get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        _err_to_val( S s )
          : _s( std::move( s ) )
        {
        }

        template < typename R >
        struct _recv : R
        {
                using receiver_concept = receiver_t;

                _recv( R r )
                  : R( std::move( r ) )
                {
                }

                template < typename... Ts >
                void set_error( Ts&&... errs )
                {
                        R::set_value( (Ts&&) errs... );
                }
        };

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, _err_to_val >,
                    "Receiver does not satisfy the requirements for the err_to_val transformation" );
                return std::move( _s ).connect( _recv< R >{ std::move( receiver ) } );
        }

private:
        S _s;
};

/// CPO for transforming a sender to convert all its set_error completions into set_value
/// completions.
inline constexpr struct err_to_val_t : sender_adaptor_closure< err_to_val_t >
{
        template < sender S >
        auto operator()( S s ) const
        {
                return _err_to_val< S >{ std::move( s ) };
        }

} err_to_val{};

/// -------------------------------------------------------------------------------

template < sender S >
struct _sink_err
{
        using sender_concept = sender_t;

        template < typename Env >
        using _s_completions = _sender_completions_t< S, Env >;

        template < typename Env >
        using _s_errors = _filter_errors_as_variant_t< _s_completions< Env > >;

        template < typename Env >
        using _s_errors_as_val = std::optional< _s_errors< Env > >;

        template < typename Env >
        using _s_values = _filter_values_of_t< _s_completions< Env > >;

        template < typename Env >
        using _s_stopped = _filter_stopped_of_t< _s_completions< Env > >;

        template < typename Env >
        using _completions = _sigs_merge_t<
            completion_signatures< set_value_t( _s_errors_as_val< Env > ) >,
            _s_stopped< Env > >;

        template < typename Env >
        _completions< Env > get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        template < typename R >
        struct _recv : R
        {
                using receiver_concept = receiver_t;

                _recv( R r )
                  : R( std::move( r ) )
                {
                }

                using _env    = env_type< R >;
                using value_t = _s_errors_as_val< _env >;

                void set_value() noexcept
                {
                        R::set_value( value_t{} );
                }

                template < typename T >
                void set_error( T&& err ) noexcept
                {
                        R::set_value( value_t{ (T&&) err } );
                }
        };

        template < receiver R >
        auto connect( R receiver ) &&
        {
                using _env = env_type< R >;
                static_assert(
                    !std::same_as<
                        _filter_errors_of_t< _s_completions< _env > >,
                        completion_signatures<> >,
                    "Sender used with sink_err must have at least one error type" );
                static_assert(
                    std::same_as< _s_values< _env >, completion_signatures<> > ||
                        std::same_as< _s_values< _env >, completion_signatures< set_value_t() > >,
                    "Sender used with sink_err must not complete with set_value, or there has to be only one set_value of shape set_value_t()" );
                static_assert(
                    receiver_for< R, _sink_err< S > >,
                    "Receiver does not satisfy the requirements for the sink_err sender's completion signatures" );
                return std::move( _s ).connect( _recv< R >{ std::move( receiver ) } );
        }

        S _s;
};

/// CPO for transforming a sender to convert all its set_error completions into set_value
/// completion, that returns std::optional of std::variant of errors. It expects that the sender
/// does not have any set_value completions, or it has only one set_value completion with no
/// arguments.
///
inline constexpr struct sink_err_t : sender_adaptor_closure< sink_err_t >
{
        template < sender S >
        auto operator()( S s ) const noexcept
        {
                return _sink_err< S >{ std::move( s ) };
        }

} sink_err{};

/// -------------------------------------------------------------------------------

/// Helper for then: maps a set_value_t(Args...) signature through callable F.
/// Produces set_value_t() if F returns void, otherwise set_value_t(invoke_result_t<F, Args...>).
template < typename Ret >
struct _then_value_sig_ret
{
        using type = set_value_t( Ret );
};

template <>
struct _then_value_sig_ret< void >
{
        using type = set_value_t();
};

template < typename F >
struct _then_value_sig
{
        template < typename... Args >
        using type = typename _then_value_sig_ret< std::invoke_result_t< F, Args... > >::type;
};

template < sender S, typename F >
struct _then
{
        using sender_concept = sender_t;

        template < typename Env >
        using _s_completions = _sender_completions_t< S, Env >;

        template < typename Env >
        using _s_mapped_values = typename _filter_map_tag<
            completion_signatures<>,
            set_value_t,
            _s_completions< Env >,
            _then_value_sig< F >::template type >::type;

        template < typename Env >
        using _completions = _sigs_merge_t<
            _s_mapped_values< Env >,
            _filter_out_t< set_value_t, _s_completions< Env > > >;

        template < typename Env >
        _completions< Env > get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        template < typename R >
        struct _recv : R
        {
                using receiver_concept = receiver_t;

                F _f;

                _recv( R r, F f )
                  : R( std::move( r ) )
                  , _f( std::move( f ) )
                {
                }

                template < typename... Args >
                void set_value( Args&&... args )
                {
                        if constexpr ( std::is_void_v< std::invoke_result_t< F, Args... > > ) {
                                std::move( _f )( (Args&&) args... );
                                R::set_value();
                        } else {
                                R::set_value( std::move( _f )( (Args&&) args... ) );
                        }
                }
        };

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, _then >,
                    "Receiver does not satisfy the requirements for the then sender's completion signatures" );
                return std::move( _s ).connect(
                    _recv< R >{ std::move( receiver ), std::move( _f ) } );
        }

        /// Completes where `S` does.
        [[nodiscard]] env_type< S > get_env() const noexcept
        {
                return ecor::get_env( _s );
        }

        S _s;
        F _f;
};

/// The adaptor `then( f )` returns.
template < typename F >
struct _then_closure : sender_adaptor_closure< _then_closure< F > >
{
        F _f;

        template < typename Self, sender S >
        ECOR_FORCE_INLINE auto operator()( this Self&& self, S&& s )
        {
                using result_t = _then< std::remove_cvref_t< S >, F >;
                return result_t{ (S&&) s, ( (Self&&) self )._f };
        }
};

/// CPO for applying a callable transformation to each set_value signal. Errors and stopped
/// signals pass through unchanged. The callable is invoked with the value arguments of each
/// set_value completion. If the callable returns void, the output sender emits set_value_t().
/// Otherwise it emits set_value_t( result ).
///
inline constexpr struct then_t
{
        template < typename F >
        constexpr auto operator()( F f ) const
        {
                return _then_closure< F >{ {}, std::move( f ) };
        }

        template < sender S, typename F >
        auto operator()( S s, F f ) const
        {
                return _then< S, F >{ std::move( s ), std::move( f ) };
        }

} then{};

/// -------------------------------------------------------------------------------

template < typename... Ts >
struct inplace_variant;

/// The completions of every sender that `F` returns for the arguments in `ArgTuples`.
template < typename F, typename Env, typename ArgTuples >
struct _let_returned_sigs;

template < typename F, typename Env, typename... Tuples >
struct _let_returned_sigs< F, Env, _type_list< Tuples... > >
{
        static_assert(
            ( sender< _apply_result_t< F, Tuples& > > && ... ),
            "the function given to let_value, let_error or let_stopped must return a sender" );

        using type =
            _sigs_merge_t< _sender_completions_t< _apply_result_t< F, Tuples& >, Env >... >;
};

/// Runs the predecessor `S`, then the sender `F` returns for its completion on `Tag`'s channel.
/// `ArgTuples` is the `_decayed_args_of_t` of that channel.
///
/// The two operations share `_ops`: the predecessor's is destroyed inside its own completion,
/// once the arguments are copied out of it, and the next one is built in its place. The
/// arguments stay until this operation is destroyed. `_continue()` runs inside the
/// predecessor's completion and touches nothing after the next operation's `start()`.
template < typename Tag, typename S, typename F, typename R, typename ArgTuples >
struct _let_op;

/// `S` never completes on `Tag`'s channel, so `F` is never called. It is kept because `S` may use
/// what it captured.
template < typename Tag, typename S, typename F, typename R >
struct _let_op< Tag, S, F, R, _type_list<> >
{
        using operation_state_concept = operation_state_t;

        _let_op( S&& s, F f, R r )
          : _f( std::move( f ) )
          , _op( ecor::connect( std::move( s ), std::move( r ) ) )
        {
        }

        _let_op( _let_op const& )            = delete;
        _let_op& operator=( _let_op const& ) = delete;

        void start()
        {
                _op.start();
        }

        ECOR_NO_UNIQUE_ADDRESS F _f;
        connect_type< S, R >     _op;
};

template < typename S, typename F, typename R, typename... Tuples >
        requires( sizeof...( Tuples ) > 0 )
struct _let_op< set_value_t, S, F, R, _type_list< Tuples... > >
{
        using operation_state_concept = operation_state_t;

        struct _pred_r
        {
                using receiver_concept = receiver_t;

                _let_op* _op;

                template < typename... A >
                void set_value( A&&... a )
                {
                        _op->_continue( (A&&) a... );
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->_r.set_error( (E&&) e );
                }

                void set_stopped()
                {
                        _op->_r.set_stopped();
                }

                [[nodiscard]] env_type< R > get_env() const noexcept
                {
                        return ecor::get_env( _op->_r );
                }
        };

        using _pred_op_t = connect_type< S, _pred_r >;

        template < typename Tuple >
        using _next_op_t = connect_type< _apply_result_t< F, Tuple& >, _receiver_ref< R > >;

        _let_op( S&& s, F f, R r )
          : _r( std::move( r ) )
          , _f( std::move( f ) )
        {
                _ops.template emplace_empty_from< _pred_op_t >( [&] {
                        return ecor::connect( std::move( s ), _pred_r{ this } );
                } );
        }

        _let_op( _let_op const& )            = delete;
        _let_op& operator=( _let_op const& ) = delete;

        void start()
        {
                _ops.template get< _pred_op_t >().start();
        }

        template < typename... A >
        void _continue( A&&... a )
        {
                using values_t = std::tuple< std::decay_t< A >... >;

                values_t& values = _values.template emplace_empty< values_t >( (A&&) a... );
                _ops.reset();
                auto& next = _ops.template emplace_empty_from< _next_op_t< values_t > >( [&] {
                        return ecor::connect(
                            std::apply( std::move( _f ), values ), _receiver_ref< R >{ &_r } );
                } );
                next.start();
        }

        R _r;
        F _f;

        inplace_variant< Tuples... >                                           _values;
        _unique_into_t< inplace_variant, _pred_op_t, _next_op_t< Tuples >... > _ops;
};

template < typename S, typename F, typename R, typename... Errors >
        requires( sizeof...( Errors ) > 0 )
struct _let_op< set_error_t, S, F, R, _type_list< std::tuple< Errors >... > >
{
        using operation_state_concept = operation_state_t;

        struct _pred_r
        {
                using receiver_concept = receiver_t;

                _let_op* _op;

                template < typename... A >
                void set_value( A&&... a )
                {
                        _op->_r.set_value( (A&&) a... );
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->_continue( (E&&) e );
                }

                void set_stopped()
                {
                        _op->_r.set_stopped();
                }

                [[nodiscard]] env_type< R > get_env() const noexcept
                {
                        return ecor::get_env( _op->_r );
                }
        };

        using _pred_op_t = connect_type< S, _pred_r >;

        template < typename Error >
        using _next_op_t = connect_type< std::invoke_result_t< F, Error& >, _receiver_ref< R > >;

        _let_op( S&& s, F f, R r )
          : _r( std::move( r ) )
          , _f( std::move( f ) )
        {
                _ops.template emplace_empty_from< _pred_op_t >( [&] {
                        return ecor::connect( std::move( s ), _pred_r{ this } );
                } );
        }

        _let_op( _let_op const& )            = delete;
        _let_op& operator=( _let_op const& ) = delete;

        void start()
        {
                _ops.template get< _pred_op_t >().start();
        }

        template < typename E >
        void _continue( E&& e )
        {
                using error_t = std::decay_t< E >;

                error_t& error = _error.template emplace_empty< error_t >( (E&&) e );
                _ops.reset();
                auto& next = _ops.template emplace_empty_from< _next_op_t< error_t > >( [&] {
                        return ecor::connect(
                            std::invoke( std::move( _f ), error ), _receiver_ref< R >{ &_r } );
                } );
                next.start();
        }

        R _r;
        F _f;

        inplace_variant< Errors... >                                           _error;
        _unique_into_t< inplace_variant, _pred_op_t, _next_op_t< Errors >... > _ops;
};

template < typename S, typename F, typename R >
struct _let_op< set_stopped_t, S, F, R, _type_list< std::tuple<> > >
{
        using operation_state_concept = operation_state_t;

        struct _pred_r
        {
                using receiver_concept = receiver_t;

                _let_op* _op;

                template < typename... A >
                void set_value( A&&... a )
                {
                        _op->_r.set_value( (A&&) a... );
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->_r.set_error( (E&&) e );
                }

                void set_stopped()
                {
                        _op->_continue();
                }

                [[nodiscard]] env_type< R > get_env() const noexcept
                {
                        return ecor::get_env( _op->_r );
                }
        };

        using _pred_op_t = connect_type< S, _pred_r >;
        using _next_op_t = connect_type< std::invoke_result_t< F >, _receiver_ref< R > >;

        _let_op( S&& s, F f, R r )
          : _r( std::move( r ) )
          , _f( std::move( f ) )
        {
                _ops.template emplace_empty_from< _pred_op_t >( [&] {
                        return ecor::connect( std::move( s ), _pred_r{ this } );
                } );
        }

        _let_op( _let_op const& )            = delete;
        _let_op& operator=( _let_op const& ) = delete;

        void start()
        {
                _ops.template get< _pred_op_t >().start();
        }

        void _continue()
        {
                _ops.reset();
                auto& next = _ops.template emplace_empty_from< _next_op_t >( [&] {
                        return ecor::connect(
                            std::invoke( std::move( _f ) ), _receiver_ref< R >{ &_r } );
                } );
                next.start();
        }

        R _r;
        F _f;

        _unique_into_t< inplace_variant, _pred_op_t, _next_op_t > _ops;
};

/// Runs `F` on the arguments of `S`'s completion on `Tag`'s channel, and continues with the sender
/// `F` returns; the other channels pass through. `F` gets lvalues of decayed copies of the
/// arguments, kept until the returned sender has completed. `S` may complete on the channel in
/// several ways, or in none, in which case `F` is never called. An exception from copying the
/// arguments, from `F` or from connecting the sender it returns escapes from `S`'s completion,
/// and the receiver is never completed.
template < typename Tag, sender S, typename F >
struct _let_sender
{
        using sender_concept = sender_t;

        template < typename Env >
        using _pred_sigs_t = _sender_completions_t< S, std::remove_cvref_t< Env > >;

        template < typename Env >
        using _arg_tuples_t = _decayed_args_of_t< Tag, _pred_sigs_t< Env > >;

        template < typename Env >
        using _completions = _sigs_merge_t<
            _filter_out_t< Tag, _pred_sigs_t< Env > >,
            typename _let_returned_sigs< F, std::remove_cvref_t< Env >, _arg_tuples_t< Env > >::
                type >;

        template < typename Env >
        _completions< Env > get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, _let_sender >,
                    "Receiver does not satisfy the requirements for the let adaptor's completion signatures" );
                return _let_op< Tag, S, F, R, _arg_tuples_t< env_type< R > > >(
                    std::move( _s ), std::move( _f ), std::move( receiver ) );
        }

        S _s;
        F _f;
};

/// The adaptor that `let_value( f )`, `let_error( f )` or `let_stopped( f )` returns.
template < typename Tag, typename F >
struct _let_closure : sender_adaptor_closure< _let_closure< Tag, F > >
{
        F _f;

        template < typename Self, sender S >
        ECOR_FORCE_INLINE auto operator()( this Self&& self, S&& s )
        {
                using result_t = _let_sender< Tag, std::remove_cvref_t< S >, F >;
                return result_t{ (S&&) s, ( (Self&&) self )._f };
        }
};

template < typename Tag >
struct _let_t
{
        template < typename F >
        constexpr auto operator()( F f ) const
        {
                return _let_closure< Tag, F >{ {}, std::move( f ) };
        }

        template < sender S, typename F >
        auto operator()( S s, F f ) const
        {
                return _let_sender< Tag, S, F >{ std::move( s ), std::move( f ) };
        }
};

/// P2300's `let_value`: when the predecessor completes with values, calls `f` with them and runs
/// the sender `f` returns, whose completion becomes the result. An error or a stop of the
/// predecessor goes straight to the receiver, without calling `f`.
///
/// `f` gets each value as an lvalue reference to a copy that lives until the returned sender has
/// completed, so that sender may refer to it.
///
/// Unlike in P2300, nothing turns an exception into an error: `f` must not throw.
///
/// Usage: `read_header( dev ) | ecor::let_value( []( header& h ) { return read_body( h ); } )`
inline constexpr _let_t< set_value_t > let_value{};

/// P2300's `let_error`: when the predecessor completes with an error, calls `f` with it and runs
/// the sender `f` returns, whose completion becomes the result. A value or a stop of the
/// predecessor goes straight to the receiver, without calling `f`.
///
/// `f` gets the error as an lvalue reference to a copy that lives until the returned sender has
/// completed. It must accept every error type the predecessor can complete with.
///
/// Unlike in P2300, nothing turns an exception into an error: `f` must not throw.
///
/// Usage: `connect_to( peer ) | ecor::let_error( []( net_error& e ) { return reconnect( e ); } )`
inline constexpr _let_t< set_error_t > let_error{};

/// P2300's `let_stopped`: when the predecessor completes as stopped, calls `f` without arguments
/// and runs the sender `f` returns, whose completion becomes the result. A value or an error of
/// the predecessor goes straight to the receiver, without calling `f`.
///
/// The returned sender sees the same stop token as the predecessor: when the receiver requested
/// the stop, it starts with the stop already requested.
///
/// Unlike in P2300, nothing turns an exception into an error: `f` must not throw.
///
/// Usage: `fetch( url ) | ecor::let_stopped( [] { return ecor::just( cached_page() ); } )`
inline constexpr _let_t< set_stopped_t > let_stopped{};

/// -------------------------------------------------------------------------------

/// `Env` with a stop token that can never be stopped; every other query goes to `Env`.
template < typename Env >
struct _unstoppable_env
{
        ECOR_NO_UNIQUE_ADDRESS Env _env;

        [[nodiscard]] never_stop_token query( get_stop_token_t /*tag*/ ) const noexcept
        {
                return {};
        }

        template < typename Tag >
                requires(
                    !std::same_as< Tag, get_stop_token_t > &&
                    requires( Env const& e, Tag t ) { e.query( t ); } )
        [[nodiscard]] decltype( auto ) query( Tag t ) const noexcept
        {
                return _env.query( t );
        }
};

/// Runs `S` with a stop token that can never be stopped, so that no stop request of the
/// receiver reaches it. Its completions are those of `S` in that environment, stopped included
/// when `S` can stop by itself.
///
/// Usage: `co_await ( cleanup( ctx ) | ecor::unstoppable );`
///
/// It holds nothing beyond `S` and the receiver, and registers no stop callback.
template < sender S >
struct _unstoppable
{
        using sender_concept = sender_t;

        template < typename Env >
        using _env_t = _unstoppable_env< std::remove_cvref_t< Env > >;

        template < typename Env >
        _sender_completions_t< S, _env_t< Env > >
        get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        template < typename R >
        struct _recv : R
        {
                using receiver_concept = receiver_t;

                _recv( R r )
                  : R( std::move( r ) )
                {
                }

                [[nodiscard]] _env_t< env_type< R > > get_env() const noexcept
                {
                        return { ecor::get_env( static_cast< R const& >( *this ) ) };
                }
        };

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, _unstoppable >,
                    "Receiver does not satisfy the requirements for the unstoppable sender's completion signatures" );
                return std::move( _s ).connect( _recv< R >{ std::move( receiver ) } );
        }

        /// Completes where `S` does.
        [[nodiscard]] env_type< S > get_env() const noexcept
        {
                return ecor::get_env( _s );
        }

        S _s;
};

/// CPO wrapping a sender in `_unstoppable`, P2300's `unstoppable`: the sender runs to its own
/// completion whatever stop the awaiting task or receiver requests.
inline constexpr struct unstoppable_t : sender_adaptor_closure< unstoppable_t >
{
        template < sender S >
        auto operator()( S s ) const
        {
                return _unstoppable< S >{ std::move( s ) };
        }

} unstoppable{};

/// The destination of `continues_on`: the scheduler it was given.
template < typename Sch >
struct _to_given
{
        ECOR_NO_UNIQUE_ADDRESS Sch _sch;

        template < typename Env >
        static consteval void _check()
        {
        }

        Sch operator()( auto const&... /*env*/ ) const noexcept
        {
                return _sch;
        }
};

/// The ways `schedule()` on `Sch` can end other than with its value.
template < typename Sch, typename Env >
using _schedule_failures_t =
    _filter_out_t< set_value_t, _sender_completions_t< _schedule_type< Sch >, Env > >;

/// The scheduler that `To` names for a receiver with the environment `Env`.
template < typename To, typename Env >
using _destination_t = std::invoke_result_t< To const&, std::remove_cvref_t< Env > const& >;

/// Runs `S`, keeps its completion, and delivers it from an operation of `schedule()` on the
/// scheduler that `_to` names for the receiver's environment. That environment is not read before
/// `start()`.
///
/// The two operations share `_ops`: the predecessor's is destroyed inside its own completion,
/// once the arguments are copied out of it, and the scheduling one is built in its place.
/// `_keep()` and `_move_on()` run inside the predecessor's completion and touch nothing after the
/// scheduling operation's `start()`.
template < typename S, typename To, typename R, typename Sigs >
struct _continues_on_op;

template < typename S, typename To, typename R, typename... Sigs >
struct _continues_on_op< S, To, R, completion_signatures< Sigs... > >
{
        using operation_state_concept = operation_state_t;

        struct _pred_r
        {
                using receiver_concept = receiver_t;

                _continues_on_op* _op;

                template < typename... A >
                void set_value( A&&... a )
                {
                        _op->template _keep< set_value_t( std::decay_t< A >... ) >( (A&&) a... );
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->template _keep< set_error_t( std::decay_t< E > ) >( (E&&) e );
                }

                void set_stopped()
                {
                        _op->template _keep< set_stopped_t() >();
                }

                [[nodiscard]] env_type< R > get_env() const noexcept
                {
                        return ecor::get_env( _op->_r );
                }
        };

        struct _sch_r
        {
                using receiver_concept = receiver_t;

                _continues_on_op* _op;

                void set_value()
                {
                        _op->_kept.visit( [op = _op]( auto& kept ) {
                                kept.deliver( op->_r );
                        } );
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->_r.set_error( (E&&) e );
                }

                void set_stopped()
                {
                        _op->_r.set_stopped();
                }

                [[nodiscard]] env_type< R > get_env() const noexcept
                {
                        return ecor::get_env( _op->_r );
                }
        };

        using _pred_op_t = connect_type< S, _pred_r >;
        using _sch_op_t =
            connect_type< _schedule_type< _destination_t< To, env_type< R > > >, _sch_r >;

        _continues_on_op( S&& s, To to, R r )
          : _r( std::move( r ) )
          , _to( std::move( to ) )
        {
                _ops.template emplace_empty_from< _pred_op_t >( [&] {
                        return ecor::connect( std::move( s ), _pred_r{ this } );
                } );
        }

        _continues_on_op( _continues_on_op const& )            = delete;
        _continues_on_op& operator=( _continues_on_op const& ) = delete;

        void start()
        {
                _ops.template get< _pred_op_t >().start();
        }

        template < typename Sig, typename... A >
        void _keep( A&&... a )
        {
                _kept.template emplace_empty< _kept_completion< Sig > >( (A&&) a... );
                _move_on();
        }

        /// Shared by the completions of all signatures.
        void _move_on()
        {
                _ops.reset();
                auto& next = _ops.template emplace_empty_from< _sch_op_t >( [&] {
                        auto sch = _to( ecor::get_env( _r ) );
                        return ecor::connect( ecor::schedule( sch ), _sch_r{ this } );
                } );
                next.start();
        }

        R                         _r;
        ECOR_NO_UNIQUE_ADDRESS To _to;

        inplace_variant< _kept_completion< Sigs >... >           _kept;
        _unique_into_t< inplace_variant, _pred_op_t, _sch_op_t > _ops;
};

/// The attributes of `continues_on`: values come on the scheduler `_to` names. Errors and stops
/// have no answer: the scheduling operation may fail or stop elsewhere.
template < typename To >
struct _continues_on_attrs
{
        ECOR_NO_UNIQUE_ADDRESS To _to;

        template < typename... Env >
                requires std::invocable< To const&, Env const&... > &&
                         std::invocable<
                             get_completion_scheduler_t< set_value_t >,
                             std::invoke_result_t< To const&, Env const&... >,
                             Env const&... >
        [[nodiscard]] auto
        query( get_completion_scheduler_t< set_value_t > tag, Env const&... env ) const noexcept
        {
                return tag( _to( env... ), env... );
        }
};

/// Completes as `S` does, but on the scheduler `To` names. The arguments of the completion are
/// decayed copies.
template < sender S, typename To >
struct _continues_on
{
        using sender_concept = sender_t;

        template < typename Env >
        using _pred_sigs_t = _sigs_merge_t<
            _decay_sigs_t< _sender_completions_t< S, std::remove_cvref_t< Env > > > >;

        template < typename Env >
        using _completions = _sigs_merge_t<
            _pred_sigs_t< Env >,
            _schedule_failures_t< _destination_t< To, Env >, std::remove_cvref_t< Env > > >;

        template < typename Env >
        auto get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                To::template _check< std::remove_cvref_t< Env > >();
                return _completions< Env >{};
        }

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    !std::same_as< _pred_sigs_t< env_type< R > >, completion_signatures<> >,
                    "continues_on, on and affine need a sender that can complete" );
                static_assert(
                    receiver_for< R, _continues_on >,
                    "Receiver does not satisfy the requirements for the continues_on sender's completion signatures" );
                return _continues_on_op< S, To, R, _pred_sigs_t< env_type< R > > >(
                    std::move( _s ), std::move( _to ), std::move( receiver ) );
        }

        [[nodiscard]] _continues_on_attrs< To > get_env() const noexcept
        {
                return { _to };
        }

        S                         _s;
        ECOR_NO_UNIQUE_ADDRESS To _to;
};

/// The adaptor `continues_on( sch )` returns.
template < typename Sch >
struct _continues_on_closure : sender_adaptor_closure< _continues_on_closure< Sch > >
{
        Sch _sch;

        template < typename Self, sender S >
        ECOR_FORCE_INLINE auto operator()( this Self&& self, S&& s )
        {
                using result_t = _continues_on< std::remove_cvref_t< S >, _to_given< Sch > >;
                return result_t{ (S&&) s, { ( (Self&&) self )._sch } };
        }
};

/// P2300's `continues_on`: the sender before it runs where it is started, and what follows runs on
/// the scheduler `sch`. The completion, with copies of its arguments, waits in the operation
/// state for its turn on `sch`. If a stop is requested by then, the completion is dropped and
/// the receiver is completed stopped.
///
/// Unlike in P2300, nothing turns an exception into an error: copying the arguments must not
/// throw.
///
/// Usage: `co_await ( read( dev ) | ecor::continues_on( core.sched() ) | ecor::then( f ) )`
inline constexpr struct continues_on_t
{
        template < scheduler Sch >
        constexpr auto operator()( Sch sch ) const
        {
                return _continues_on_closure< Sch >{ {}, std::move( sch ) };
        }

        template < sender S, scheduler Sch >
        auto operator()( S s, Sch sch ) const
        {
                return _continues_on< S, _to_given< Sch > >{ std::move( s ), { std::move( sch ) } };
        }

} continues_on{};

/// `Env` for something started on `_sch`; every query but `get_start_scheduler` goes to `Env`.
template < typename Env, typename Sch >
struct _started_on_env
{
        ECOR_NO_UNIQUE_ADDRESS Env _env;
        ECOR_NO_UNIQUE_ADDRESS Sch _sch;

        [[nodiscard]] Sch query( get_start_scheduler_t /*tag*/ ) const noexcept
        {
                return _sch;
        }

        template < typename Tag >
                requires(
                    !std::same_as< Tag, get_start_scheduler_t > &&
                    requires( Env const& e, Tag t ) { e.query( t ); } )
        [[nodiscard]] decltype( auto ) query( Tag t ) const noexcept
        {
                return _env.query( t );
        }
};

/// Runs an operation of `schedule( _sch )`, then `S` from its completion.
///
/// The two operations share `_ops`: the scheduling one is destroyed inside its own completion, and
/// that of `S` is built in its place. `_begin()` runs inside the scheduling operation's completion
/// and touches nothing after the next operation's `start()`.
template < typename Sch, typename S, typename R >
struct _starts_on_op
{
        using operation_state_concept = operation_state_t;

        struct _sch_r
        {
                using receiver_concept = receiver_t;

                _starts_on_op* _op;

                void set_value()
                {
                        _op->_begin();
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->_r.set_error( (E&&) e );
                }

                void set_stopped()
                {
                        _op->_r.set_stopped();
                }

                [[nodiscard]] env_type< R > get_env() const noexcept
                {
                        return ecor::get_env( _op->_r );
                }
        };

        struct _child_r
        {
                using receiver_concept = receiver_t;

                _starts_on_op* _op;

                template < typename... A >
                void set_value( A&&... a )
                {
                        _op->_r.set_value( (A&&) a... );
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->_r.set_error( (E&&) e );
                }

                void set_stopped()
                {
                        _op->_r.set_stopped();
                }

                [[nodiscard]] _started_on_env< std::remove_cvref_t< env_type< R > >, Sch >
                get_env() const noexcept
                {
                        return { ecor::get_env( _op->_r ), _op->_sch };
                }
        };

        using _sch_op_t   = connect_type< _schedule_type< Sch >, _sch_r >;
        using _child_op_t = connect_type< S, _child_r >;

        _starts_on_op( Sch sch, S&& s, R r )
          : _r( std::move( r ) )
          , _sch( std::move( sch ) )
          , _s( std::move( s ) )
        {
                _ops.template emplace_empty_from< _sch_op_t >( [&] {
                        return ecor::connect( ecor::schedule( _sch ), _sch_r{ this } );
                } );
        }

        _starts_on_op( _starts_on_op const& )            = delete;
        _starts_on_op& operator=( _starts_on_op const& ) = delete;

        void start()
        {
                _ops.template get< _sch_op_t >().start();
        }

        void _begin()
        {
                _ops.reset();
                auto& next = _ops.template emplace_empty_from< _child_op_t >( [&] {
                        return ecor::connect( std::move( _s ), _child_r{ this } );
                } );
                next.start();
        }

        R                          _r;
        ECOR_NO_UNIQUE_ADDRESS Sch _sch;
        S                          _s;

        _unique_into_t< inplace_variant, _sch_op_t, _child_op_t > _ops;
};

/// Completes as `S` does, started on `Sch`.
template < scheduler Sch, sender S >
struct _starts_on
{
        using sender_concept = sender_t;

        template < typename Env >
        using _completions = _sigs_merge_t<
            _sender_completions_t< S, _started_on_env< std::remove_cvref_t< Env >, Sch > >,
            _schedule_failures_t< Sch, std::remove_cvref_t< Env > > >;

        template < typename Env >
        _completions< Env > get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, _starts_on >,
                    "Receiver does not satisfy the requirements for the starts_on sender's completion signatures" );
                return _starts_on_op< Sch, S, R >(
                    std::move( _sch ), std::move( _s ), std::move( receiver ) );
        }

        ECOR_NO_UNIQUE_ADDRESS Sch _sch;
        S                          _s;
};

/// P2300's `starts_on`: starts the sender `s` on the scheduler `sch`, which `s` can read with
/// `get_start_scheduler`. It completes wherever `s` does. If a stop is requested before
/// its turn on `sch`, `s` is never started and the receiver is completed stopped.
///
/// A task is started on `sch`, but its body runs on the core of its own context.
///
/// Usage: `co_await ecor::starts_on( core.sched(), ecor::just() | ecor::then( f ) );`
inline constexpr struct starts_on_t
{
        template < scheduler Sch, sender S >
        auto operator()( Sch sch, S s ) const
        {
                return _starts_on< Sch, S >{ std::move( sch ), std::move( s ) };
        }

} starts_on{};

/// The destination of `on( sch, s )`: the scheduler the operation was started on.
struct _to_start
{
        template < typename Env >
        static consteval void _check()
        {
                static_assert(
                    std::invocable< get_start_scheduler_t, Env const& >,
                    "on() and affine() return to the scheduler they were started on, so the "
                    "receiver's environment must answer get_start_scheduler" );
        }

        template < typename Env >
                requires std::invocable< get_start_scheduler_t, Env const& >
        auto operator()( Env const& env ) const noexcept
        {
                return get_start_scheduler( env );
        }
};

/// The destination of `on( s, sch, closure )`: the scheduler on which `s`, whose attributes are
/// `Attrs`, completes with a value. The attributes must stay valid when `s` is moved.
template < typename Attrs >
struct _to_completion
{
        ECOR_NO_UNIQUE_ADDRESS Attrs _attrs;

        template < typename Env >
        static consteval void _check()
        {
                static_assert(
                    std::invocable<
                        get_completion_scheduler_t< set_value_t >,
                        Attrs const&,
                        Env const& >,
                    "on( s, sch, closure ) returns to the scheduler on which s completes, so s must "
                    "answer get_completion_scheduler< set_value_t >" );
        }

        template < typename Env >
                requires std::
                    invocable< get_completion_scheduler_t< set_value_t >, Attrs const&, Env const& >
            auto operator()( Env const& env ) const noexcept
        {
                return get_completion_scheduler< set_value_t >( _attrs, env );
        }
};

/// The adaptor `on( sch, closure )` returns.
template < typename Sch, typename C >
struct _on_closure;

/// P2300's `on`: runs work on another scheduler and comes back.
///
/// `on( sch, s )` starts the sender `s` on `sch` and completes on the scheduler it was itself
/// started on. `on( s, sch, closure )`, or `s | on( sch, closure )`, runs `s` in place, what the
/// adaptor `closure` adds to it on `sch`, and completes on the scheduler `s` completed on.
///
/// Each move is a `starts_on` or a `continues_on` and stops like one: a stop requested before the
/// turn on the next scheduler completes the receiver stopped.
///
/// The way back needs an answer: the receiver's environment to `get_start_scheduler`, or `s` in the
/// second form to `get_completion_scheduler< set_value_t >`, with attributes that do not refer to
/// `s` itself.
///
/// Usage: `int v = co_await ecor::on( io.sched(), ecor::just( 1 ) | ecor::then( f ) );`
inline constexpr struct on_t
{
        template < scheduler Sch, sender S >
        auto operator()( Sch sch, S s ) const
        {
                using inner_t = _starts_on< Sch, S >;
                return _continues_on< inner_t, _to_start >{
                    inner_t{ std::move( sch ), std::move( s ) }, {} };
        }

        template < sender S, scheduler Sch, _adaptor_closure C >
        auto operator()( S s, Sch sch, C closure ) const
        {
                using to_t = _to_completion< std::remove_cvref_t< env_type< S > > >;
                to_t to{ ecor::get_env( s ) };
                auto inner =
                    std::move( closure )( continues_on( std::move( s ), std::move( sch ) ) );
                return _continues_on< decltype( inner ), to_t >{
                    std::move( inner ), std::move( to ) };
        }

        template < scheduler Sch, _adaptor_closure C >
        constexpr auto operator()( Sch sch, C closure ) const
        {
                return _on_closure< Sch, C >{ {}, std::move( sch ), std::move( closure ) };
        }

} on{};

template < typename Sch, typename C >
struct _on_closure : sender_adaptor_closure< _on_closure< Sch, C > >
{
        Sch _sch;
        C   _closure;

        template < typename Self, sender S >
        ECOR_FORCE_INLINE auto operator()( this Self&& self, S&& s )
        {
                return on( (S&&) s, ( (Self&&) self )._sch, ( (Self&&) self )._closure );
        }
};

/// `Sch`, except that `schedule()` takes no notice of a stop request.
template < scheduler Sch >
struct _unstoppable_sched
{
        using scheduler_concept = scheduler_tag;

        ECOR_NO_UNIQUE_ADDRESS Sch _sch;

        [[nodiscard]] auto schedule()
        {
                return unstoppable( ecor::schedule( _sch ) );
        }

        template < typename Q, typename... Args >
                requires( _has_query< Sch, Q, Args... > )
        [[nodiscard]] decltype( auto ) query( Q tag, Args const&... args ) const
            noexcept( noexcept( _sch.query( tag, args... ) ) )
        {
                return _sch.query( tag, args... );
        }

        friend bool
        operator==( _unstoppable_sched const&, _unstoppable_sched const& ) noexcept = default;
};

/// The destination of `affine`: the scheduler the operation was started on, reached whatever stop
/// is requested.
struct _to_start_unstoppable
{
        template < typename Env >
        static consteval void _check()
        {
                _to_start::_check< Env >();
                static_assert(
                    std::same_as<
                        _sender_completions_t<
                            _schedule_type< _destination_t< _to_start_unstoppable, Env > >,
                            Env >,
                        completion_signatures< set_value_t() > >,
                    "affine() needs a start scheduler whose schedule() cannot fail" );
        }

        template < typename Env >
                requires std::invocable< get_start_scheduler_t, Env const& >
        auto operator()( Env const& env ) const noexcept
        {
                return _unstoppable_sched{ get_start_scheduler( env ) };
        }
};

/// P2300's `affine`: completes as the sender before it does, but always on the scheduler it was
/// started on, whatever stop is requested. The completion is kept as in `continues_on`. A sender
/// that completes there anyway says so with a member `affine()`, whose result is used instead. For
/// any other, the receiver's environment must answer `get_start_scheduler`.
///
/// A task needs it for nothing it awaits: it always resumes on its own core.
///
/// Usage: `s | ecor::affine`
inline constexpr struct affine_t : sender_adaptor_closure< affine_t >
{
        template < sender S >
        auto operator()( S s ) const
        {
                if constexpr ( requires { std::move( s ).affine(); } )
                        return std::move( s ).affine();
                else
                        return _continues_on< S, _to_start_unstoppable >{ std::move( s ), {} };
        }

} affine{};

/// Turns the one value `T` of `S` into `std::optional< T >`, and a stop of `S` into an empty
/// optional; errors pass through. `S` sees the receiver's environment unchanged.
///
/// Usage: `std::optional< int > r = co_await ( read( dev ) | ecor::stopped_as_optional );`
///
/// It holds nothing beyond `S` and the receiver, and registers no stop callback.
template < sender S >
struct _stopped_as_optional
{
        using sender_concept = sender_t;

        template < typename Env >
        using _sigs_t = _sender_completions_t< S, std::remove_cvref_t< Env > >;

        template < typename Env >
        using _args_t = typename _value_completion< _sigs_t< Env > >::args;

        template < typename Env >
        using _value_t = std::decay_t< _type_at_t< 0, _args_t< Env > > >;

        template < typename Env >
        auto get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                static_assert(
                    _args_t< Env >::size == 1,
                    "stopped_as_optional takes a sender with exactly one value completion of exactly "
                    "one argument; adapt it with then or as_variant first" );
                return _sigs_merge_t<
                    completion_signatures< set_value_t( std::optional< _value_t< Env > > ) >,
                    _filter_errors_of_t< _sigs_t< Env > > >{};
        }

        template < typename R >
        struct _recv : R
        {
                using receiver_concept = receiver_t;
                using _value_type      = _value_t< env_type< R > >;

                explicit _recv( R r )
                  : R( std::move( r ) )
                {
                }

                template < typename A >
                void set_value( A&& a )
                {
                        R::set_value( std::optional< _value_type >( std::in_place, (A&&) a ) );
                }

                void set_stopped()
                {
                        R::set_value( std::optional< _value_type >() );
                }
        };

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, _stopped_as_optional >,
                    "Receiver does not satisfy the requirements for stopped_as_optional's completion signatures" );
                return std::move( _s ).connect( _recv< R >{ std::move( receiver ) } );
        }

        S _s;
};

/// CPO wrapping a sender in `_stopped_as_optional`, P2300's `stopped_as_optional`: a task can catch
/// a stop as an empty optional, clean up, and end stopped with `co_await ecor::just_stopped()`.
inline constexpr struct stopped_as_optional_t : sender_adaptor_closure< stopped_as_optional_t >
{
        template < sender S >
        auto operator()( S s ) const
        {
                return _stopped_as_optional< S >{ std::move( s ) };
        }

} stopped_as_optional{};

/// -------------------------------------------------------------------------------

template < typename R, typename Owner >
struct _exit_op
{
        using operation_state_concept = operation_state_t;

        _exit_op( Owner& owner, R receiver ) noexcept( std::is_nothrow_move_constructible_v< R > )
          : _owner( owner )
          , _op( owner._done_src.schedule().connect( std::move( receiver ) ) )
        {
        }

        void start() noexcept
        {
                _op.start();
                _owner._wake_idle();
        }

private:
        Owner&                                               _owner;
        connect_type< _ll_sender< unit, set_value_t() >, R > _op;
};

/// Completes with `set_value()` once `Owner` has shut down, also when started after that.
/// `Owner` completes the entries of its `_done_src` whenever it runs while shut down;
/// `_wake_idle()` schedules it unless it is busy, in which case it runs again by itself.
///
/// Precondition: `Owner` exists until the operation is started.
template < typename Owner >
struct _exit_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t() >;

        template < receiver R >
        _exit_op< R, Owner > connect( R receiver ) const
            noexcept( std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for the sender's completion signatures" );
                return { *_owner, std::move( receiver ) };
        }

        Owner* _owner;
};

/// Implementation base for `task_holder`. Templated only on `CFG`, so the restart loop, its
/// resume thunk, the stop logic and the running operation state are instantiated once per
/// configuration, regardless of how many different factory or context types are in use; a
/// factory type adds only the function that calls it, whose address the base stores. Not
/// intended to be used directly — use `task_holder` instead.
///
template < task_config CFG = task_default_cfg >
struct _task_holder_base : _reschedulable
{
        using _task_t = task< void, CFG >;

        /// Produces the next task instance from the holder that stores the function.
        using _make_fn = _task_t ( * )( _task_holder_base& );

        _task_holder_base( _task_holder_base const& )            = delete;
        _task_holder_base& operator=( _task_holder_base const& ) = delete;
        _task_holder_base( _task_holder_base&& )                 = delete;
        _task_holder_base& operator=( _task_holder_base&& )      = delete;

        /// Must stay out of line: the body is the same for every factory type, and a holder is
        /// constructed at every site that declares one.
        ECOR_NOINLINE _task_holder_base( task_core& core, _make_fn make )
          : _reschedulable( core, &schedulable::_resume_of< _task_holder_base > )
          , _make( make )
        {
        }

        /// Schedule the first task run. The task does not start immediately; it runs on the next
        /// `task_core` tick.
        ///
        /// To be called once.
        void start()
        {
                ECOR_ASSERT( !_op );
                _reschedule();
        }

        /// Signal the running task to stop and return a sender that completes with
        /// `set_value_t()` once the loop exits, or at the next tick when none is running.
        _exit_sender< _task_holder_base > stop()
        {
                _stop_src.request_stop();
                return { this };
        }

private:
        friend schedulable;

        using _env = _owner_env< _task_holder_base, true >;
        friend _env;

        template < typename R, typename Owner >
        friend struct _exit_op;

        void _wake_idle() noexcept
        {
                if ( !_op )
                        _reschedule();
        }

        /// One step of the restart loop.
        void _resume()
        {
                _op.reset();
                if ( _stop_src.stop_requested() ) {
                        broadcast( _done_src, []( auto& e ) {
                                e.set_value();
                        } );
                } else {
                        _op.emplace( [&] {
                                return _make( *this ).connect( _recv{ this } );
                        } );
                        // A `stop()` sender that the factory started has scheduled the holder, and
                        // that step would destroy the task.
                        _unschedule();
                        _op->value.start();
                }
        }

        struct _recv
        {
                using receiver_concept = receiver_t;

                _task_holder_base* _holder;

                template < typename... Args >
                void set_value( Args&&... /*vals*/ ) noexcept
                {
                        _holder->_reschedule();
                }

                template < typename E >
                void set_error( E&& /*err*/ ) noexcept
                {
                        _holder->_reschedule();
                }

                void set_stopped() noexcept
                {
                        _holder->_reschedule();
                }

                [[nodiscard]] _env get_env() const noexcept
                {
                        return { _holder };
                }
        };

        using _op_t = connect_type< _task_t, _recv >;

        inplace_stop_source                    _stop_src;
        _make_fn                               _make;
        ll_source< unit, set_value_t() >       _done_src;
        std::optional< _call_result< _op_t > > _op;
};

/// Owns a `task<void, CFG>` that restarts automatically, it is provided with a factory to create
/// new task instances, and a context that is passed to the factory on each run.
///
/// Restart policy:
/// - Restarts on `set_value`, `set_error`, or `set_stopped` from the inner task.
/// - Exits the loop only when `stop()` has been called AND the next completion arrives
///   (regardless of which signal it is).
///
/// Template parameters:
/// - `CFG`     — task configuration, default `task_default_cfg`
/// - `Ctx`     — task context type satisfying `task_context`, default `task_ctx`
/// - `Factory` — callable `(Ctx&) -> task<void, CFG>`; deduced via CTAD
///
/// Precondition: must not be destructed before the sender returned by `stop()` completes.
///
template <
    task_config  CFG = task_default_cfg,
    task_context Ctx = task_ctx,
    typename Factory = void >
struct task_holder : _task_holder_base< CFG >
{
        using base = _task_holder_base< CFG >;

        task_holder( Ctx& ctx, Factory factory )
          : _task_holder_base< CFG >( get_task_core( ctx ), &_make )
          , _ctx( ctx )
          , _factory( std::move( factory ) )
        {
        }

        using base::start;
        using base::stop;

private:
        static task< void, CFG > _make( base& holder )
        {
                auto& self = static_cast< task_holder& >( holder );
                return self._factory( self._ctx );
        }

        Ctx&    _ctx;
        Factory _factory;
};

/// Deduction guide: `task_holder h{ ctx, factory }` deduces `task_holder<task_default_cfg, Ctx,
/// F>`.
template < task_context Ctx, typename Factory >
task_holder( Ctx&, Factory ) -> task_holder< task_default_cfg, Ctx, Factory >;

/// -------------------------------------------------------------------------------

struct _wait_until_stopped
{
        using sender_concept = sender_t;

        using completion_signatures = ecor::completion_signatures< set_value_t() >;

        template < typename R >
        struct _op
        {
                using operation_state_concept = operation_state_t;

                _op( R r )
                  : _r( std::move( r ) )
                {
                }

                void start()
                {
                        auto st = get_stop_token( ecor::get_env( _r ) );
                        static_assert(
                            !unstoppable_token< decltype( st ) >, "Receiver must be stoppable" );
                        // A callback registered under a requested stop runs inside `emplace()`,
                        // which writes to this object after the receiver may have destroyed it.
                        if ( st.stop_requested() ) {
                                _r.set_value();
                                return;
                        }
                        _cb.emplace( st, cb_t{ .op = this } );
                }

                R _r;

                struct cb_t
                {
                        void operator()() noexcept
                        {
                                op->_r.set_value();
                        }
                        _op* op;
                };

                _manual_slot< inplace_stop_callback< cb_t > > _cb;
        };

        template < receiver R >
        auto connect( R receiver ) const
        {
                static_assert(
                    receiver_for< R, _wait_until_stopped >,
                    "Receiver does not satisfy the requirements for wait_until_stopped's completion signatures" );
                return _op{ std::move( receiver ) };
        }
};

/// CPO for creating a sender that completes when the stop token in the receiver's environment is
/// triggered. The sender completes with set_value_t() when the stop token is triggered. If the
/// stop token is never triggered, the sender will never complete.
inline constexpr _wait_until_stopped wait_until_stopped{};

/// -------------------------------------------------------------------------------
/// Scopes — waiting for work that is still running

/// P2300's `scope_association`: an object that may hold one association with a scope, and releases
/// it when it is destroyed or assigned over. It converts to `true` while it holds one.
/// `try_associate()` asks the same scope for another; the result is empty when the scope refuses or
/// this object holds none.
template < typename A >
concept scope_association = std::movable< A > && std::is_nothrow_move_constructible_v< A > &&
                            std::is_nothrow_move_assignable_v< A > &&
                            std::default_initializable< A > && requires( A const a ) {
                                    { static_cast< bool >( a ) } noexcept;
                                    { a.try_associate() } -> std::same_as< A >;
                            };

/// P2300's `scope_token`: a handle to a scope. `try_associate()` asks the scope for an association,
/// and `wrap( s )` turns a sender into the one to run in the scope.
template < typename T >
concept scope_token = std::copyable< T > && requires( T const t ) {
        { t.try_associate() } -> scope_association;
        { t.wrap( std::declval< _just_value<> >() ) } -> sender;
};

/// The sender `Token::wrap()` makes of `S`.
template < typename S, typename Token >
using _wrapped_t =
    std::remove_cvref_t< decltype( std::declval< Token const& >().wrap( std::declval< S >() ) ) >;

template < typename Token >
using _association_t = decltype( std::declval< Token const& >().try_associate() );

/// The count of associations and the state of a scope. The last association to go unlinks and calls
/// every node that waits in `_start_join()`.
struct _scope_core
{
        /// Base of an operation that waits for the last association.
        using join_node_t = _fn_node;

        static constexpr std::size_t max_associations = std::numeric_limits< uint16_t >::max();

        _scope_core() noexcept = default;

        _scope_core( _scope_core const& )            = delete;
        _scope_core& operator=( _scope_core const& ) = delete;

        ~_scope_core()
        {
                ECOR_ASSERT( _state == _state_t::unused || _state == _state_t::joined );
        }

        [[nodiscard]] bool _associate() noexcept
        {
                if ( _state >= _state_t::closed || _count == max_associations )
                        return false;
                ++_count;
                _state = _state_t::open;
                return true;
        }

        /// May destroy the scope.
        ECOR_NOINLINE void _disassociate() noexcept
        {
                ECOR_ASSERT( _count > 0 );
                if ( --_count > 0 || _joins.empty() )
                        return;
                _state     = _state_t::joined;
                auto joins = std::move( _joins );
                while ( !joins.empty() ) {
                        auto& j = joins.front();
                        joins.detach_front();
                        j._call();
                }
        }

        /// True when nothing is running, and then `j` is not linked.
        [[nodiscard]] bool _start_join( join_node_t& j ) noexcept
        {
                if ( _count == 0 ) {
                        _state = _state_t::joined;
                        return true;
                }
                _joins.link_back( j );
                return false;
        }

        void _close() noexcept
        {
                if ( _state == _state_t::unused )
                        _state = _state_t::joined;
                else if ( _state == _state_t::open )
                        _state = _state_t::closed;
        }

private:
        /// The states that refuse associations come last.
        enum class _state_t : uint8_t
        {
                unused,  // never gave out an association
                open,    // did, and still does
                closed,  // refuses new ones, and needs a join
                joined,  // refuses new ones, and may be destroyed
        };

        zll::ll_list< join_node_t > _joins;
        uint16_t                    _count = 0;
        _state_t                    _state = _state_t::unused;
};

/// The `scope_association` of the scopes here.
struct _scope_association
{
        _scope_association() noexcept = default;

        /// Asks `scope`, if any, for an association.
        explicit _scope_association( _scope_core* scope ) noexcept
          : _scope( scope && scope->_associate() ? scope : nullptr )
        {
        }

        _scope_association( _scope_association&& other ) noexcept
          : _scope( std::exchange( other._scope, nullptr ) )
        {
        }

        _scope_association& operator=( _scope_association&& other ) noexcept
        {
                _scope_association tmp{ std::move( other ) };
                std::swap( _scope, tmp._scope );
                return *this;
        }

        ~_scope_association()
        {
                if ( _scope )
                        _scope->_disassociate();
        }

        [[nodiscard]] explicit operator bool() const noexcept
        {
                return _scope != nullptr;
        }

        [[nodiscard]] _scope_association try_associate() const noexcept
        {
                return _scope_association{ _scope };
        }

private:
        _scope_core* _scope = nullptr;
};

/// The operation of a scope's `join()`. With nothing running it completes inside `start()`;
/// otherwise the last association to go starts an operation of `schedule()` on the scheduler the
/// receiver's environment names, which completes the receiver.
template < receiver R >
struct _scope_join_op : _scope_core::join_node_t
{
        using operation_state_concept = operation_state_t;

        struct _sch_r
        {
                using receiver_concept = receiver_t;

                _scope_join_op* _op;

                void set_value()
                {
                        _op->_r.set_value();
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->_r.set_error( (E&&) e );
                }

                void set_stopped()
                {
                        _op->_r.set_stopped();
                }

                [[nodiscard]] env_type< R > get_env() const noexcept
                {
                        return ecor::get_env( _op->_r );
                }
        };

        using _sch_op_t =
            connect_type< _schedule_type< _destination_t< _to_start, env_type< R > > >, _sch_r >;

        _scope_join_op( _scope_core& scope, R r )
          : _scope_core::join_node_t( &_schedule )
          , _scope( scope )
          , _r( std::move( r ) )
        {
        }

        _scope_join_op( _scope_join_op const& )            = delete;
        _scope_join_op& operator=( _scope_join_op const& ) = delete;

        void start()
        {
                if ( _scope._start_join( *this ) )
                        _r.set_value();
        }

private:
        static void _schedule( _scope_core::join_node_t& node )
        {
                auto& self = static_cast< _scope_join_op& >( node );
                self._op.emplace( [&] {
                        auto sch = get_start_scheduler( ecor::get_env( self._r ) );
                        return ecor::connect( ecor::schedule( sch ), _sch_r{ &self } );
                } );
                self._op->value.start();
        }

        _scope_core&                              _scope;
        R                                         _r;
        _manual_slot< _call_result< _sch_op_t > > _op;
};

/// The sender of a scope's `join()`.
struct _scope_join_sender
{
        using sender_concept = sender_t;

        template < typename Env >
        auto get_completion_signatures( Env&& /*env*/ ) const noexcept
        {
                using env_t = std::remove_cvref_t< Env >;
                static_assert(
                    std::invocable< get_start_scheduler_t, env_t const& >,
                    "join() completes on the scheduler it was started on, so the receiver's "
                    "environment must answer get_start_scheduler" );

                using sched_t         = _destination_t< _to_start, env_t >;
                using schedule_sigs_t = _sender_completions_t< _schedule_type< sched_t >, env_t >;
                return _sigs_merge_t< completion_signatures< set_value_t() >, schedule_sigs_t >{};
        }

        template < receiver R >
        _scope_join_op< R > connect( R receiver ) const
        {
                static_assert(
                    receiver_for< R, _scope_join_sender >,
                    "Receiver does not satisfy the requirements for join()'s completion signatures" );
                return { *_scope, std::move( receiver ) };
        }

        _scope_core* _scope;
};

/// P2300's `simple_counting_scope`: counts work that is still running, so that what the work uses
/// can be destroyed after it.
///
/// `join()` is a sender that completes once no association is left: inside `start()` if there is
/// none, else on the scheduler it was started on. From then on the scope is closed. A stop request
/// does not end the wait; it only turns the last step, on the scheduler, into `set_stopped()`.
///
/// Precondition: a scope that gave out an association is destroyed only after a `join()` has found
/// none left.
///
/// Unlike in P2300, it is not thread-safe, and nothing here is usable from an interrupt.
///
/// Usage: `co_await scope.join();`
struct simple_counting_scope
{
        struct token
        {
                template < sender S >
                [[nodiscard]] S&& wrap( S&& s ) const noexcept
                {
                        return (S&&) s;
                }

                [[nodiscard]] _scope_association try_associate() const noexcept
                {
                        return _scope_association{ _scope };
                }

        private:
                friend simple_counting_scope;

                explicit token( _scope_core& scope ) noexcept
                  : _scope( &scope )
                {
                }

                _scope_core* _scope;
        };

        static constexpr std::size_t max_associations = _scope_core::max_associations;

        [[nodiscard]] token get_token() noexcept
        {
                return token{ _core };
        }

        void close() noexcept
        {
                _core._close();
        }

        [[nodiscard]] _scope_join_sender join() noexcept
        {
                return { &_core };
        }

private:
        _scope_core _core;
};

struct _on_stop_request
{
        inplace_stop_source* _source;

        void operator()() const noexcept
        {
                _source->request_stop();
        }
};

/// The operation of `_stop_when` for a receiver that can be stopped. `_child` sees the token of
/// `_stop`, which the receiver's token and `_token` both stop.
template < sender S, receiver R >
struct _stop_when_op
{
        using operation_state_concept = operation_state_t;

        struct _child_r
        {
                using receiver_concept = receiver_t;

                _stop_when_op* _op;

                template < typename... Args >
                void set_value( Args&&... args )
                {
                        _op->_callbacks.reset();
                        _op->_r.set_value( (Args&&) args... );
                }

                template < typename E >
                void set_error( E&& e )
                {
                        _op->_callbacks.reset();
                        _op->_r.set_error( (E&&) e );
                }

                void set_stopped()
                {
                        _op->_callbacks.reset();
                        _op->_r.set_stopped();
                }

                [[nodiscard]] _when_env< std::remove_cvref_t< env_type< R > > >
                get_env() const noexcept
                {
                        return { _op->_stop.get_token(), ecor::get_env( _op->_r ) };
                }
        };

        _stop_when_op( S&& s, inplace_stop_token token, R r )
          : _r( std::move( r ) )
          , _token( token )
          , _child( std::move( s ).connect( _child_r{ this } ) )
        {
        }

        _stop_when_op( _stop_when_op const& )            = delete;
        _stop_when_op& operator=( _stop_when_op const& ) = delete;

        void start()
        {
                _callbacks.emplace( *this );
                _child.start();
        }

private:
        struct _callbacks_t
        {
                explicit _callbacks_t( _stop_when_op& op )
                  : _of_receiver(
                        get_stop_token( ecor::get_env( op._r ) ),
                        _on_stop_request{ &op._stop } )
                  , _of_token( op._token, _on_stop_request{ &op._stop } )
                {
                }

                typename _stop_token_of_t< env_type< R > >::template callback_type<
                    _on_stop_request >
                                                          _of_receiver;
                inplace_stop_callback< _on_stop_request > _of_token;
        };

        R                             _r;
        inplace_stop_token            _token;
        inplace_stop_source           _stop;
        std::optional< _callbacks_t > _callbacks;
        connect_type< S, _child_r >   _child;
};

/// Runs `S` so that a stop requested through `_token` reaches it, as well as one of the receiver.
/// Its completions are those of `S` for a receiver that can be stopped.
template < sender S >
struct _stop_when
{
        using sender_concept = sender_t;

        template < typename Env >
        using _env_t = _when_env< std::remove_cvref_t< Env > >;

        template < typename Env >
        _sender_completions_t< S, _env_t< Env > >
        get_completion_signatures( Env&& /*env*/ ) noexcept
        {
                return {};
        }

        template < typename R >
        struct _recv : R
        {
                using receiver_concept = receiver_t;

                _recv( R r, inplace_stop_token token )
                  : R( std::move( r ) )
                  , _token( token )
                {
                }

                [[nodiscard]] _env_t< env_type< R > > get_env() const noexcept
                {
                        return { _token, ecor::get_env( static_cast< R const& >( *this ) ) };
                }

                inplace_stop_token _token;
        };

        template < receiver R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, _stop_when >,
                    "Receiver does not satisfy the requirements for the completion signatures of a sender in a counting_scope" );
                if constexpr ( unstoppable_token< _stop_token_of_t< env_type< R > > > )
                        return std::move( _s ).connect(
                            _recv< R >{ std::move( receiver ), _token } );
                else
                        return _stop_when_op< S, R >{
                            std::move( _s ), _token, std::move( receiver ) };
        }

        /// Completes where `S` does.
        [[nodiscard]] env_type< S > get_env() const noexcept
        {
                return ecor::get_env( _s );
        }

        S                  _s;
        inplace_stop_token _token;
};

/// P2300's `counting_scope`: a `simple_counting_scope` that can also ask the work in it to stop.
///
/// `request_stop()` stops every sender wrapped by the scope's token, those started later included.
/// It neither closes the scope nor ends the wait of `join()`.
///
/// Usage: `scope.request_stop(); co_await scope.join();`
struct counting_scope
{
        struct token
        {
                template < sender S >
                [[nodiscard]] _stop_when< std::remove_cvref_t< S > > wrap( S&& s ) const
                    noexcept( std::is_nothrow_constructible_v< std::remove_cvref_t< S >, S > )
                {
                        return { (S&&) s, _scope->_stop.get_token() };
                }

                [[nodiscard]] _scope_association try_associate() const noexcept
                {
                        return _scope_association{ &_scope->_core };
                }

        private:
                friend counting_scope;

                explicit token( counting_scope& scope ) noexcept
                  : _scope( &scope )
                {
                }

                counting_scope* _scope;
        };

        static constexpr std::size_t max_associations = _scope_core::max_associations;

        [[nodiscard]] token get_token() noexcept
        {
                return token{ *this };
        }

        void close() noexcept
        {
                _core._close();
        }

        [[nodiscard]] _scope_join_sender join() noexcept
        {
                return { &_core };
        }

        void request_stop() noexcept
        {
                _stop.request_stop();
        }

private:
        _scope_core         _core;
        inplace_stop_source _stop;
};

template < sender S, scope_association Assoc, receiver R >
struct _associate_op;

/// The sender of `associate`. `_s` exists exactly while `_assoc` holds an association, and is
/// destroyed before that is released: what the sender refers to may go away with the scope.
template < sender S, scope_association Assoc >
struct _associate
{
        using sender_concept = sender_t;

        template < typename Env >
        using _completions = _sigs_merge_t<
            _sender_completions_t< S, std::remove_cvref_t< Env > >,
            completion_signatures< set_stopped_t() > >;

        template < typename Env >
        _completions< Env > get_completion_signatures( Env&& /*env*/ ) const noexcept
        {
                return {};
        }

        template < scope_token Token, sender T >
        _associate( Token const& token, T&& s )
          : _s( token.wrap( (T&&) s ) )
          , _assoc( [&] {
                  auto assoc = token.try_associate();
                  if ( !assoc )
                          std::destroy_at( std::addressof( _s ) );
                  return assoc;
          }() )
        {
        }

        _associate( _associate const& other )
                requires( std::copy_constructible< S > )
          : _assoc( other._assoc.try_associate() )
        {
                if ( _assoc )
                        ::new ( static_cast< void* >( std::addressof( _s ) ) ) S( other._s );
        }

        _associate( _associate&& other ) noexcept( std::is_nothrow_move_constructible_v< S > )
          : _assoc( [&] {
                  if ( !other._assoc )
                          return std::move( other._assoc );
                  ::new ( static_cast< void* >( std::addressof( _s ) ) ) S( std::move( other._s ) );
                  return other._release();
          }() )
        {
        }

        _associate& operator=( _associate const& ) = delete;
        _associate& operator=( _associate&& )      = delete;

        ~_associate()
        {
                if ( _assoc )
                        std::destroy_at( std::addressof( _s ) );
        }

        template < receiver R >
        _associate_op< S, Assoc, R > connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, _associate >,
                    "Receiver does not satisfy the requirements for the associate sender's completion signatures" );
                return { std::move( *this ), std::move( receiver ) };
        }

        template < receiver R >
                requires( std::copy_constructible< S > )
        _associate_op< S, Assoc, R > connect( R receiver ) const&
        {
                return _associate{ *this }.connect( std::move( receiver ) );
        }

        /// Destroys the sender and hands over its association. Precondition: there is one.
        [[nodiscard]] Assoc _release() noexcept
        {
                std::destroy_at( std::addressof( _s ) );
                return std::move( _assoc );
        }

        union
        {
                S _s;
        };
        Assoc _assoc;
};

/// The operation of `associate`: that of `S` while `_assoc` holds an association, else the receiver
/// to complete stopped. The operation of `S` is destroyed before the association is released.
template < sender S, scope_association Assoc, receiver R >
struct _associate_op
{
        using operation_state_concept = operation_state_t;

        _associate_op( _associate< S, Assoc >&& s, R r )
          : _assoc( [&] {
                  if ( s._assoc ) {
                          ::new ( static_cast< void* >( std::addressof( _op ) ) )
                              _op_t( ecor::connect( std::move( s._s ), std::move( r ) ) );
                          return s._release();
                  }
                  ::new ( static_cast< void* >( std::addressof( _r ) ) ) R( std::move( r ) );
                  return std::move( s._assoc );
          }() )
        {
        }

        _associate_op( _associate_op const& )            = delete;
        _associate_op& operator=( _associate_op const& ) = delete;

        ~_associate_op()
        {
                if ( _assoc )
                        std::destroy_at( std::addressof( _op ) );
                else
                        std::destroy_at( std::addressof( _r ) );
        }

        void start()
        {
                if ( _assoc )
                        _op.start();
                else
                        _r.set_stopped();
        }

private:
        using _op_t = connect_type< S, R >;

        union
        {
                _op_t _op;
                R     _r;
        };
        Assoc _assoc;
};

template < typename S, typename Token >
using _associate_t = _associate< _wrapped_t< S, Token >, _association_t< Token > >;

/// The adaptor `associate( token )` returns.
template < typename Token >
struct _associate_closure : sender_adaptor_closure< _associate_closure< Token > >
{
        Token _token;

        template < sender S >
        ECOR_FORCE_INLINE auto operator()( S&& s ) const
        {
                using result_t = _associate_t< S, Token >;
                return result_t{ _token, (S&&) s };
        }
};

/// P2300's `associate`: a sender that keeps the scope of `token` waiting. The scope is asked for an
/// association at once; the sender holds it, then the operation, until that is destroyed.
///
/// When the scope refuses, the sender before it is destroyed at once, and the result completes
/// stopped. A copy of the result asks the scope for an association of its own.
///
/// Usage: `co_await ecor::associate( work(), scope.get_token() );`
inline constexpr struct associate_t
{
        template < scope_token Token >
        constexpr auto operator()( Token token ) const
        {
                return _associate_closure< Token >{ {}, std::move( token ) };
        }

        template < sender S, scope_token Token >
        auto operator()( S s, Token token ) const
        {
                return _associate_t< S, Token >{ token, std::move( s ) };
        }

} associate{};

/// -------------------------------------------------------------------------------
/// async_arena — asynchronous reference-counted lifetime management

template < typename Ctx, typename T >
concept _has_member_async_destroy = requires( Ctx& ctx, T& obj ) {
        { obj.async_destroy( ctx ) } -> sender;
};

template < typename Ctx, typename T >
concept _has_adl_async_destroy = requires( Ctx& ctx, T& obj ) {
        { async_destroy( ctx, obj ) } -> sender;
};

/// CPO for asynchronous destruction of managed objects. Used by the library to destroy objects with
/// asynchronous destruction. Users provide either:
///  - a member function: `auto async_destroy(task_context auto& ctx)`
///  - an ADL free function: `auto async_destroy(task_context auto& ctx, T& obj)`
///
/// The returned type must be a sender. The member is preferred over a free function.
///
/// A member `async_destroy` that is a task's coroutine takes its context from the object, not
/// from `ctx`; see `handle`.
struct _async_destroy_t
{
        template < typename Ctx, typename T >
        ecor::sender auto operator()( Ctx& ctx, T& obj ) const
        {
                if constexpr ( _has_member_async_destroy< Ctx, T > )
                        return obj.async_destroy( ctx );
                else {
                        static_assert(
                            _has_adl_async_destroy< Ctx, T >,
                            "object provides no async_destroy() that takes the context" );
                        return async_destroy( ctx, obj );
                }
        }
};
inline constexpr _async_destroy_t async_destroy{};

struct _async_arena_cb_base : zll::ll_base< _async_arena_cb_base >
{
        virtual void start_destroy() = 0;
        /// Destroys and frees this block when `cleaned`.
        virtual void finish_cleanup( bool cleaned ) = 0;

protected:
        ~_async_arena_cb_base() = default;
};

struct _async_arena_core_base : _reschedulable
{
        explicit _async_arena_core_base( task_core& core ) noexcept
          : _reschedulable( core, &schedulable::_resume_of< _async_arena_core_base > )
        {
        }

        void _enqueue_destroy( _async_arena_cb_base& cb ) noexcept
        {
                _destroy_queue.link_back( cb );
                if ( !_active && !_scheduled() )
                        _reschedule();
        }

        void _on_destroy_complete() noexcept
        {
                ECOR_ASSERT( _active );
                ECOR_ASSERT( !_scheduled() );
                _reschedule();
        }

        void _resume()
        {
                if ( _active ) {
                        _active->finish_cleanup( _cleaned );
                        if ( _cleaned )
                                _active = nullptr;
                }

                if ( !_active && !_destroy_queue.empty() )
                        _active = &_destroy_queue.take_front();

                if ( _active ) {
                        _cleaned = false;
                        _active->start_destroy();
                } else if ( _stopped && _alive_list.empty() ) {
                        broadcast( _done_src, []( auto& e ) {
                                e.set_value();
                        } );
                }
        }

        void _wake_idle() noexcept
        {
                if ( !_active )
                        _reschedule();
        }

        zll::ll_list< _async_arena_cb_base > _alive_list;
        zll::ll_list< _async_arena_cb_base > _destroy_queue;
        _async_arena_cb_base*                _active  = nullptr;
        bool                                 _stopped = false;
        /// Whether the cleanup of `_active` succeeded; it is started again until it does.
        bool                             _cleaned = false;
        ll_source< unit, set_value_t() > _done_src;

        struct _destroy_receiver
        {
                using receiver_concept = receiver_t;

                _async_arena_core_base* _core;

                void set_value( auto&&... /*vals*/ ) noexcept
                {
                        _core->_cleaned = true;
                        _core->_on_destroy_complete();
                }

                void set_error( auto&& /*err*/ ) noexcept
                {
                        _core->_on_destroy_complete();
                }

                void set_stopped() const noexcept
                {
                        _core->_on_destroy_complete();
                }

                [[nodiscard]] _owner_env< _async_arena_core_base, false > get_env() const noexcept
                {
                        return { _core };
                }
        };
};

struct _async_arena_cb_counted : _async_arena_cb_base
{
        explicit _async_arena_cb_counted( _async_arena_core_base& arena ) noexcept
          : _arena( arena )
        {
        }

        void add_ref() noexcept
        {
                ECOR_ASSERT( _refs > 0 );
                ++_refs;
        }

        void release() noexcept
        {
                ECOR_ASSERT( _refs > 0 );
                if ( --_refs == 0 )
                        _arena._enqueue_destroy( *this );
        }

        _async_arena_core_base& _arena;
        uint32_t                _refs = 1;

protected:
        ~_async_arena_cb_counted() = default;
};

template < typename Ctx, typename Mem >
struct async_arena;

template < typename Ctx, typename Mem >
struct _async_arena_core : _async_arena_core_base
{
        _async_arena_core( Ctx& ctx, Mem& mem ) noexcept
          : _async_arena_core_base( get_task_core( ctx ) )
          , _ctx( ctx )
          , _mem( mem )
        {
        }

        Ctx& _ctx;
        Mem& _mem;
};

template < typename T, typename Ctx, typename Mem >
struct _async_arena_control_block final : _async_arena_cb_counted
{
        using _destroy_sender_t =
            decltype( ecor::async_destroy( std::declval< Ctx& >(), std::declval< T& >() ) );

        using _destroy_receiver = _async_arena_core_base::_destroy_receiver;
        using _destroy_op_t     = connect_type< _destroy_sender_t, _destroy_receiver >;

        _destroy_op_t* _destroy_op = nullptr;
        T              _object;

        template < typename... Args >
        _async_arena_control_block( _async_arena_core< Ctx, Mem >& arena, Args&&... a )
          : _async_arena_cb_counted( arena )
          , _object( (Args&&) a... )
        {
        }

        void start_destroy() override
        {
                ECOR_ASSERT( _refs == 0 );

                auto& arena = static_cast< _async_arena_core< Ctx, Mem >& >( _arena );
                task_memory_resource& op_mem = get_memory_resource( arena._ctx );

                void* p =
                    ecor::allocate( op_mem, sizeof( _destroy_op_t ), alignof( _destroy_op_t ) );
                _destroy_op = static_cast< _destroy_op_t* >( p );
                if ( !p ) {
                        _arena._on_destroy_complete();
                        return;
                }
                ::new ( p ) _destroy_op_t(
                    ecor::async_destroy( arena._ctx, _object )
                        .connect( _destroy_receiver{ &_arena } ) );
                _destroy_op->start();
        }

        void finish_cleanup( bool cleaned ) override
        {
                auto& arena = static_cast< _async_arena_core< Ctx, Mem >& >( _arena );
                if ( _destroy_op ) {
                        _destroy_op->~_destroy_op_t();
                        task_memory_resource& op_mem = get_memory_resource( arena._ctx );
                        ecor::deallocate(
                            op_mem,
                            _destroy_op,
                            sizeof( _destroy_op_t ),
                            alignof( _destroy_op_t ) );
                }
                if ( !cleaned )
                        return;
                auto& mem = arena._mem;
                this->~_async_arena_control_block();
                ecor::deallocate(
                    mem,
                    this,
                    sizeof( _async_arena_control_block ),
                    alignof( _async_arena_control_block ) );
        }
};

/// Reference-counted smart pointer to an object managed by an `async_arena`. When the last
/// `async_ptr` is dropped, the async destroy protocol is initiated — the object is not immediately
/// destructed but instead queued for asynchronous cleanup via the arena.
///
/// Copyable, movable, nullable. Dereferenceable via `*` and `->`.
///
template < typename T, typename Ctx, typename Mem >
struct async_ptr
{
        using _cb_t = _async_arena_control_block< T, Ctx, Mem >;

        /// Default constructor creates a null `async_ptr`.
        async_ptr() noexcept = default;

        /// Constructing from nullptr creates a null `async_ptr`.
        async_ptr( std::nullptr_t ) noexcept
        {
        }

        /// Copy constructor and copy assignment operator increment the reference count.
        async_ptr( async_ptr const& o ) noexcept
          : _cb( o._cb )
        {
                if ( _cb )
                        _cb->add_ref();
        }

        /// Move constructor and move assignment operator transfer ownership without modifying the
        /// reference count.
        async_ptr( async_ptr&& o ) noexcept
          : _cb( o._cb )
        {
                o._cb = nullptr;
        }

        /// Copy assignment operator: release the current object (if any), copy the control block
        /// pointer from the other `async_ptr`, and increment the reference count if the new control
        /// block is not null.
        async_ptr& operator=( async_ptr const& o ) noexcept
        {
                if ( this != &o ) {
                        _reset();
                        _cb = o._cb;
                        if ( _cb )
                                _cb->add_ref();
                }
                return *this;
        }

        /// Move assignment operator: release the current object (if any), transfer the control
        /// block pointer from the other `async_ptr`, and set the other `async_ptr` to null without
        /// modifying the reference count.
        async_ptr& operator=( async_ptr&& o ) noexcept
        {
                if ( this != &o ) {
                        _reset();
                        _cb   = o._cb;
                        o._cb = nullptr;
                }
                return *this;
        }

        /// Destructor releases the current object (if any) by decrementing the reference count and
        /// initiating async destruction if the count reaches zero.
        ~async_ptr()
        {
                _reset();
        }

        /// Explicit bool conversion operator returns true if the `async_ptr` is non-null.
        explicit operator bool() const noexcept
        {
                return _cb != nullptr;
        }

        /// Dereference operators return the managed object. Precondition: the `async_ptr` must be
        /// non-null.
        T& operator*() const noexcept
        {
                ECOR_ASSERT( _cb );
                return _cb->_object;
        }

        /// Arrow operator returns a pointer to the managed object. Precondition: the `async_ptr`
        /// must be non-null.
        T* operator->() const noexcept
        {
                ECOR_ASSERT( _cb );
                return &_cb->_object;
        }

        /// Get the raw pointer to the managed object, or nullptr if the `async_ptr` is null.
        T* get() const noexcept
        {
                return _cb ? &_cb->_object : nullptr;
        }

        /// Reset the `async_ptr` to null, releasing the current object (if any) by decrementing the
        /// reference count and initiating async destruction if the count reaches zero.
        void reset() noexcept
        {
                _reset();
        }

        /// Comparison operators compare the control block pointers for equality. Two `async_ptr`s
        /// are equal if they point to the same control block (i.e., manage the same object), and
        /// not equal otherwise.
        friend bool operator==( async_ptr const& a, async_ptr const& b ) noexcept
        {
                return a._cb == b._cb;
        }

        /// Comparison operators compare the control block pointers for inequality. Two `async_ptr`s
        /// are not equal if they point to different control blocks (i.e., manage different
        /// objects), and equal otherwise.
        friend bool operator!=( async_ptr const& a, async_ptr const& b ) noexcept
        {
                return a._cb != b._cb;
        }

        /// Comparison operators with nullptr compare the control block pointer to null. An
        /// `async_ptr` is equal to nullptr if its control block pointer is null.
        friend bool operator==( async_ptr const& a, std::nullptr_t ) noexcept
        {
                return a._cb == nullptr;
        }

        /// Comparison operators with nullptr compare the control block pointer to null. An
        /// `async_ptr` is not equal to nullptr if its control block pointer is not null.
        friend bool operator!=( async_ptr const& a, std::nullptr_t ) noexcept
        {
                return a._cb != nullptr;
        }

private:
        template < typename, typename >
        friend struct async_arena;

        explicit async_ptr( _cb_t* cb ) noexcept
          : _cb( cb )
        {
        }

        void _reset() noexcept
        {
                if ( _cb ) {
                        _cb->release();
                        _cb = nullptr;
                }
        }

        _cb_t* _cb = nullptr;
};

/// Async arena. Creates `async_ptr` instances and provides graceful shutdown via `async_destroy()`.
/// This allows construction of datasets of type with asynchronous destruction requirements, and
/// ensures that all pending destructions complete before shutdown.
///
/// For any type managed by the arena, we assume that async_destroy CPO can be used and guaranteee
/// that it's get called before standard destructor of the object.
///
/// Arena uses reference-counted pointers to handle lifetime of the objects. When the last
/// `async_ptr` to an object is destroyed, the arena initiates asynchronous destruction of the
/// object by enqueuing it for cleanup in provided task context object. The arena keeps track of all
/// alive objects and pending destructions, and provides a sender that completes when all pending
/// destructions have finished after shutdown is initiated.
///
/// `Mem` holds one block per object, with the object and its reference count. Objects are freed in
/// the order their last `async_ptr` goes. A `fifo_buffer_memory` serves where that is the order
/// they were made in, a `circular_buffer_memory` in any case.
///
/// The operation state of the sender that `async_destroy()` returns lives in the memory resource
/// of `Ctx`, as the frames of cleanup tasks do. One object is cleaned up at a time, so a context
/// with a memory resource of its own needs room for the largest cleanup only.
///
/// An object is destroyed only after its cleanup completed with `set_value()`. A cleanup that
/// fails, is stopped or gets no memory is started again in the next scheduler round, with another
/// call of `async_destroy()`, until it succeeds; the objects behind it wait. While tries fail at
/// once, the arena always has work ready, so `run_once()` keeps returning true.
///
/// The arena itself is not thread-safe and must be used from a single task context.
///
/// Precondition: `async_destroy()` sender must complete before the arena is destroyed.
///
template < typename Ctx, typename Mem >
struct async_arena
{
        /// Construct an async arena with the provided context and memory resource.
        /// `async_ptr` type for an object of type `T` managed by this arena.
        template < typename T >
        using ptr_type = async_ptr< T, Ctx, Mem >;

        /// Construct an async arena with the provided context and memory resource.
        async_arena( Ctx& ctx, Mem& mem ) noexcept
          : _core( ctx, mem )
        {
        }

        async_arena( async_arena const& )            = delete;
        async_arena& operator=( async_arena const& ) = delete;
        async_arena( async_arena&& )                 = delete;
        async_arena& operator=( async_arena&& )      = delete;

        /// Create a new managed object of type T. Returns an `async_ptr<T,Ctx,Mem>` with a
        /// reference count of 1. Returns a null `async_ptr` if allocation fails.
        template < typename T, typename... Args >
        async_ptr< T, Ctx, Mem > make( Args&&... args )
        {
                ECOR_ASSERT( !_core._stopped );
                using cb_t = _async_arena_control_block< T, Ctx, Mem >;
                void* p    = ecor::allocate( _core._mem, sizeof( cb_t ), alignof( cb_t ) );
                if ( !p )
                        return { nullptr };
                auto* cb = ::new ( p ) cb_t( _core, (Args&&) args... );
                _core._alive_list.link_back( *cb );
                return async_ptr< T, Ctx, Mem >{ cb };
        }

        /// Return a reference to the context provided at construction.
        Ctx& ctx() noexcept
        {
                return _core._ctx;
        }

        /// Signal that no new objects will be created and return a sender that completes with
        /// `set_value_t()` when all pending async destructions have finished, however late it is
        /// started.
        _exit_sender< _async_arena_core_base > async_destroy() noexcept
        {
                _core._stopped = true;
                return { &_core };
        }

private:
        _async_arena_core< Ctx, Mem > _core;
};

/// -------------------------------------------------------------------------------
/// pipeline_buffer — ISR-safe 4-cursor ring buffer
///   - enqueue - tx: Tasks ready to be transmitted (main loop pushes new entries here).
///   - tx - rx: Transactions that have been transmitted and are awaiting a reply.
///   - rx - deliver: Transactions that have received a reply and are awaiting to be taken out (main
///     loop delivers completion to the receiver).
///
/// Each cursor is advanced from one context only: `push()` and `pop()` from the main loop,
/// `tx_done()` from the TX interrupt, `rx_done()` from the RX interrupt. Under that rule the
/// interrupts may preempt each other and the main loop anywhere. Two contexts may share a cursor
/// only if neither can preempt the other.
///
/// Contexts on different cores or threads need a lock around a cursor and a flag of their own, such
/// as "transmitter busy": without it, each side may miss what the other just wrote.
///
/// - `T`: Element type (must be trivial).
/// - `N`: Buffer capacity (must be a power of 2, < 65536).
template < typename T, size_t N >
struct pipeline_buffer
{
        static_assert( std::has_single_bit( N ), "Size of circular buffer must be a power of 2" );
        static_assert(
            N < std::numeric_limits< uint16_t >::max(),
            "Size of circular buffer must be less than 65536" );
        static_assert( std::is_trivial_v< T > );

        constexpr pipeline_buffer() noexcept
          : _data()
        {
        }

        [[nodiscard]] bool full() const noexcept
        {
                return static_cast< uint16_t >( _own( enqueue ) - _other( deliver ) ) == N;
        }

        void push( T val ) noexcept
        {
                // An interrupt may read the element as soon as `enqueue` covers it.
                _data[_own( enqueue ) % N] = val;
                _advance( enqueue );
        }

        [[nodiscard]] bool empty() const noexcept
        {
                return _other( deliver ) == _other( enqueue );
        }

        [[nodiscard]] bool has_tx() const noexcept
        {
                return _own( tx ) != _other( enqueue );
        }

        T& tx_front() noexcept
        {
                return _data[_own( tx ) % N];
        }

        void tx_done() noexcept
        {
                _advance( tx );
        }

        [[nodiscard]] bool has_rx() const noexcept
        {
                return _own( rx ) != _other( tx );
        }

        T& rx_front() noexcept
        {
                return _data[_own( rx ) % N];
        }

        void rx_done() noexcept
        {
                _advance( rx );
        }

        [[nodiscard]] bool has_deliver() const noexcept
        {
                return _own( deliver ) != _other( rx );
        }

        T& deliver_front() noexcept
        {
                return _data[_own( deliver ) % N];
        }

        void pop() noexcept
        {
                _advance( deliver );
        }

        std::atomic< uint16_t > deliver = 0;
        std::atomic< uint16_t > rx      = 0;
        std::atomic< uint16_t > tx      = 0;
        std::atomic< uint16_t > enqueue = 0;

private:
        using _cursor = std::atomic< uint16_t >;

        /// Value of a cursor that only the calling context advances.
        ECOR_FORCE_INLINE static uint16_t _own( _cursor const& c ) noexcept
        {
                return c.load( std::memory_order_relaxed );
        }

        /// Value of a cursor another context may advance. Pairs with `_advance()`: what that
        /// context wrote before it advanced the cursor is visible after.
        ECOR_FORCE_INLINE static uint16_t _other( _cursor const& c ) noexcept
        {
                return c.load( std::memory_order_acquire );
        }

        static void _advance( _cursor& c ) noexcept
        {
                c.store( static_cast< uint16_t >( _own( c ) + 1 ), std::memory_order_release );
        }

        T _data[N];
};

/// -------------------------------------------------------------------------------
/// sender_from — convenience shim for building senders without boilerplate

/// Operation state for `sender_from<T>`. Address-stable after `start()` is called.
template < typename T, typename R >
struct _sender_from_op
{
        using operation_state_concept = operation_state_t;

        ECOR_NO_UNIQUE_ADDRESS T ctx;
        R                        receiver;

        void start()
        {
                ctx.start( *this );
        }
};

/// Checks that `T` can act as the start-body of a `sender_from` connected to receiver `R`:
/// move-constructible, has `completion_signatures`, and provides `void start(op&)`.
template < typename T, typename R >
concept sender_from_context =
    std::move_constructible< T > && requires( T x, _sender_from_op< T, R > op ) {
            typename T::completion_signatures;
            { x.start( op ) } -> std::same_as< void >;
    };

/// Checks that `T` is a valid `sender_from` payload independent of any receiver:
/// move-constructible and has a `completion_signatures` typedef.
/// `start` is not checked here — use `sender_from_context<T,R>` for the full check.
template < typename T >
concept sender_from_payload =
    std::move_constructible< T > && requires { typename T::completion_signatures; };

/// Convenience sender wrapper. Turns any `sender_from_payload` type `T` into a fully
/// conforming sender without hand-writing `connect`, op-state, or `sender_concept` boilerplate.
///
/// To define a sender, provide a struct `T` with:
///   - `using completion_signatures = ecor::completion_signatures< ... >;`
///   - `void start(auto& op)` — called by the op-state's `start()`.
///     Invoke `op.receiver.set_value/set_error/set_stopped` synchronously, or store `&op`
///     for async completion. The op address is stable until the receiver has been signalled.
///
template < sender_from_payload T >
struct sender_from
{
        using sender_concept = ecor::sender_t;
        using context_type   = T;

        T ctx;

        sender_from( T ctx )
          : ctx( std::move( ctx ) )
        {
        }

        using completion_signatures = typename T::completion_signatures;

        template < receiver R >
                requires sender_from_context< T, R >
        auto connect( R receiver ) &&
        {
                static_assert(
                    receiver_for< R, sender_from >,
                    "Receiver does not satisfy the requirements for sender_from's completion signatures" );
                return _sender_from_op< T, R >{ std::move( ctx ), std::move( receiver ) };
        }
};

/// -------------------------------------------------------------------------------
/// inplace_variant — move-only tagged union

/// The storage of an `inplace_variant`: its first base, so that the held value sits at the
/// variant's own address.
template < std::size_t Size, std::size_t Align >
struct _inplace_storage
{
        alignas( Align ) unsigned char _storage[Size]{};
};

/// What an `inplace_variant` is without its alternatives: which one it holds. The storage is
/// the variant's own; code that knows only the base marks which alternative that storage holds
/// once it has constructed the element there.
struct _inplace_variant_base
{
        /// Value of `index()` when no alternative is held; every alternative's index is below it.
        /// A constant this small keeps the 2-byte Thumb encodings for its stores and compares.
        static constexpr std::size_t npos = std::numeric_limits< std::uint8_t >::max();

        /// True when an alternative is held.
        explicit operator bool() const noexcept
        {
                return _idx != npos;
        }

        /// Position of the held alternative within the variant's types, `npos` when empty.
        [[nodiscard]] std::size_t index() const noexcept
        {
                return _idx;
        }

        /// Record that the storage holds alternative `idx`. Precondition: the variant was empty
        /// and the element has been constructed in the storage.
        void _mark( std::size_t idx ) noexcept
        {
                ECOR_ASSERT( _idx == npos );
                _idx = idx;
        }

protected:
        _inplace_variant_base() noexcept = default;
        ~_inplace_variant_base()         = default;

        std::size_t _idx = npos;
};

/// Holds one value of any of the types `Ts...`, or nothing, in storage sized and aligned for
/// the largest alternative. No dynamic allocation and no indirection: the value lives inside
/// the variant object.
///
/// Differs from `std::variant` in ways that matter for this library: it is move-only (so
/// alternatives need not be copyable), it has a genuine empty state rather than
/// `valueless_by_exception`, and its `visit` is a member returning `bool` instead of a free
/// function that must handle a valueless input.
///
/// Alternatives must be pairwise distinct — `get<T>()` and `holds<T>()` select by type, not by
/// index.
///
template < typename... Ts >
struct inplace_variant
  : _inplace_storage< std::max( { sizeof( Ts )... } ), std::max( { alignof( Ts )... } ) >,
    _inplace_variant_base
{
        static_assert( sizeof...( Ts ) > 0, "inplace_variant requires at least one alternative" );
        static_assert(
            sizeof...( Ts ) <= _inplace_variant_base::npos,
            "every inplace_variant alternative's index must be below npos" );
        static_assert(
            _all_distinct< Ts... >::value,
            "inplace_variant alternatives must be pairwise distinct" );

        static constexpr std::size_t storage_size = std::max( { sizeof( Ts )... } );

        using _inplace_storage< storage_size, std::max( { alignof( Ts )... } ) >::_storage;

        inplace_variant() noexcept = default;

        inplace_variant( inplace_variant const& )            = delete;
        inplace_variant& operator=( inplace_variant const& ) = delete;

        inplace_variant( inplace_variant&& o ) noexcept
        {
                _steal( o );
        }

        inplace_variant& operator=( inplace_variant&& o ) noexcept
        {
                if ( this != &o ) {
                        reset();
                        _steal( o );
                }
                return *this;
        }

        ~inplace_variant()
        {
                reset();
        }

        /// True when the held alternative is `T`.
        template < typename T >
        [[nodiscard]] bool holds() const noexcept
        {
                return _idx == _type_index< T, Ts... >::value;
        }

        /// Destroy any current value and construct alternative `T` from `args...` in place.
        /// Returns a reference to the new value.
        template < typename T, typename... Args >
                requires( _contains_type< T, Ts... >::value )
        T& emplace( Args&&... args ) noexcept( std::is_nothrow_constructible_v< T, Args... > )
        {
                reset();
                return emplace_empty< T >( (Args&&) args... );
        }

        /// `emplace()` for a variant that is known to be empty.
        ///
        /// Precondition: `!*this`. Skipping the `reset()` that `emplace()` performs also skips
        /// instantiating the destructor dispatch, which is otherwise inlined at the call site
        /// once per alternative — worth reaching for in code that constructs into fresh
        /// variants many times over.
        template < typename T, typename... Args >
                requires( _contains_type< T, Ts... >::value )
        T& emplace_empty( Args&&... args ) noexcept( std::is_nothrow_constructible_v< T, Args... > )
        {
                ECOR_ASSERT( _idx == npos );
                T* p = ::new ( (void*) _storage ) T( (Args&&) args... );
                _idx = _type_index< T, Ts... >::value;
                return *p;
        }

        /// `emplace_empty()` for an alternative that cannot be moved or copied — an operation
        /// state, typically. `f()` must return a prvalue `T`; it initialises the storage
        /// directly, so no move constructor is involved.
        ///
        /// Precondition: the variant is empty.
        template < typename T, typename F >
                requires( _contains_type< T, Ts... >::value )
        T& emplace_empty_from( F&& f )
        {
                ECOR_ASSERT( _idx == npos );
                T* p = ::new ( (void*) _storage ) T( f() );
                _idx = _type_index< T, Ts... >::value;
                return *p;
        }

        /// Reference to the held value. Precondition: `holds<T>()`.
        template < typename T >
        [[nodiscard]] T& get() noexcept
        {
                ECOR_ASSERT( holds< T >() );
                return *reinterpret_cast< T* >( _storage );
        }

        /// Const overload of `get()`. Precondition: `holds<T>()`.
        template < typename T >
        [[nodiscard]] T const& get() const noexcept
        {
                ECOR_ASSERT( holds< T >() );
                return *reinterpret_cast< T const* >( _storage );
        }

        /// Pointer to the held value, or `nullptr` when `T` is not the held alternative.
        template < typename T >
        [[nodiscard]] T* get_if() noexcept
        {
                return holds< T >() ? reinterpret_cast< T* >( _storage ) : nullptr;
        }

        /// Const overload of `get_if()`.
        template < typename T >
        [[nodiscard]] T const* get_if() const noexcept
        {
                return holds< T >() ? reinterpret_cast< T const* >( _storage ) : nullptr;
        }

        /// Invoke `f` with a reference to the held value. Returns false when empty, in which
        /// case `f` is not called.
        template < typename F >
        bool visit( this auto&& self, F&& f )
        {
                return _visit_at( self._idx, &self._storage[0], f );
        }

        /// The storage, holding the alternative at `index()` when not empty.
        [[nodiscard]] void* _data() noexcept
        {
                return _storage;
        }

        /// Make the trivially copyable alternative `idx` from the `n` bytes at `src`.
        /// Precondition: empty.
        void _emplace_bytes( std::size_t idx, void const* src, std::size_t n ) noexcept
        {
                std::memcpy( _storage, src, n );
                _mark( idx );
        }

        /// `p` need not be this variant's storage; false when `idx` is out of range.
        template < typename P, typename F >
        static bool _visit_at( std::size_t idx, P* p, F&& f )
        {
                return _visit_at( idx, p, f, std::index_sequence_for< Ts... >{} );
        }

        /// Destroy the held value, leaving the variant empty.
        void reset() noexcept
        {
                if ( _idx == npos )
                        return;
                visit( []( auto& v ) {
                        using T = std::remove_reference_t< decltype( v ) >;
                        v.~T();
                } );
                _idx = npos;
        }

private:
        template < typename P, typename F, std::size_t... I >
        static bool _visit_at( std::size_t idx, P* p, F& f, std::index_sequence< I... > /*is*/ )
        {
                using V = std::conditional_t< std::is_const_v< P >, void const, void >;
                return (
                    ( idx == I ? ( f( *static_cast<
                                       std::conditional_t< std::is_const_v< P >, Ts const, Ts >* >(
                                       static_cast< V* >( p ) ) ),
                                   true ) :
                                 false ) ||
                    ... );
        }

        void _steal( inplace_variant& o ) noexcept
        {
                o.visit( [this]( auto& v ) {
                        using T = std::remove_reference_t< decltype( v ) >;
                        ::new ( (void*) _storage ) T( std::move( v ) );
                } );
                _idx = o._idx;
                o.reset();
        }
};

/// -------------------------------------------------------------------------------
/// async_queue — heterogeneous asynchronous queue

/// How much of the asynchronous API one direction of a queue provides. The levels are
/// cumulative: `cancellable` provides everything `parking` does.
///
/// Cancellation is a level here because it applies only to a waiter that parks, and only the
/// sender form parks.
enum class async_queue_api : uint8_t
{
        /// Only the synchronous form — `try_push()` or `try_pop()`.
        try_only,
        /// The sender form as well, which parks but ignores stop tokens.
        parking,
        /// The sender form, honouring the stop token in its receiver's environment.
        cancellable,
};

/// Default `async_queue` configuration over the memory resource `Mem`.
///
/// Every optional facility is off: the default queue is the smallest one that compiles, and
/// each is opted into by a configuration that derives from this and pays for it.
///
/// ```
/// struct my_cfg : ecor::queue_default_cfg< my_mem >
/// {
///         static constexpr ecor::async_queue_api pop_api = ecor::async_queue_api::cancellable;
/// };
/// ```
template < memory_resource Mem >
struct queue_default_cfg
{
        /// Memory resource that queue nodes are allocated from.
        using mem_type = Mem;

        /// How much of `pop()` and `pop_value()` exists.
        static constexpr async_queue_api pop_api = async_queue_api::try_only;

        /// How much of `push()` exists.
        static constexpr async_queue_api push_api = async_queue_api::try_only;

        /// Enables `close()` and `closed()`, and with them the shutdown protocol: the waiter
        /// list they complete, and the ability to finish parked waiters at all. Independent of
        /// the two above — a pump parks as a consumer without `pop()`, and `close()` is what
        /// releases it.
        static constexpr bool is_closeable = false;

        /// Admit only trivially copyable element types, checked at compile time. Such elements
        /// are pushed byte-wise by one function shared by every element type; an element type
        /// that is not trivially copyable gets typed code of its own, which this catches. Turn
        /// it off to queue types such as `std::string`.
        static constexpr bool trivially_copyable_only = true;

        /// Admit a type derived from exactly one element type `T`: the node holds the whole object,
        /// which consumers receive as `T&`, and its own destructor runs. The queue then has no
        /// `pop_value()` or `try_pop()`, which would slice it. No element type may derive from
        /// another, and `T` must lie at the start of each pushed type, as with single inheritance
        /// from a polymorphic `T`.
        static constexpr bool derived_elements = false;

        /// Completion signatures of `push_and_wait()`, which exists only when the set is non-empty.
        /// Such a set must hold exactly one `set_value_t` row, taking at most one argument
        /// (the reply), and may hold any `set_error_t` rows and at most one `set_stopped_t()` row.
        /// A closeable queue requires that row: a call started after `close()` completes stopped.
        using push_and_wait_signatures = ecor::completion_signatures<>;
};

/// Concept for the `async_queue` configuration; `queue_default_cfg` is its reference shape.
template < typename T >
concept queue_config = memory_resource< typename T::mem_type > && requires {
        typename T::push_and_wait_signatures;
        { T::pop_api } -> std::convertible_to< async_queue_api >;
        { T::push_api } -> std::convertible_to< async_queue_api >;
        { T::is_closeable } -> std::convertible_to< bool >;
        { T::trivially_copyable_only } -> std::convertible_to< bool >;
};

/// True when the configuration admits every element type in `Ts...`: with
/// `trivially_copyable_only` set, only trivially copyable ones.
template < typename CFG, typename... Ts >
concept _queue_admits =
    !CFG::trivially_copyable_only || ( std::is_trivially_copyable_v< Ts > && ... );

template < typename CFG >
concept _queue_cfg_derived_elements = requires { requires CFG::derived_elements; };

template < typename Sigs >
struct _queue_call_sigs;

template < typename... S >
struct _queue_call_sigs< completion_signatures< S... > >
{
        using _sigs = completion_signatures< S... >;

        static constexpr bool        basic  = ( signature< S > && ... && true );
        static constexpr std::size_t values = _value_completion< _sigs >::count;
        static constexpr std::size_t stopped =
            ( std::size_t{ _is_sig_of< set_stopped_t, S > } + ... + 0 );
        static constexpr bool at_most_one_argument =
            !( _multivalue_value_signature< S >::value || ... || false );
        /// True when the value row takes no argument.
        static constexpr bool nullary = ( _no_value_signature< S >::value || ... || false );
};

struct _queue_node;
struct _queue_node_vtable;

/// What a queued node is.
enum class _queue_node_kind : uint8_t
{
        /// An allocated node holding a pushed element.
        item,
        /// A `push_and_wait()` call: the producer's operation state, holding the element's address.
        call
};

/// Describes one pushed type of a queue to the code that handles its nodes without knowing the
/// type. This head is the whole descriptor of a call node; an allocated node's descriptor is a
/// `_queue_node_desc`.
struct _queue_desc_head
{
        /// Byte size of the payload; zero for an empty type.
        uint16_t payload;
        /// Position of the element type the payload is delivered as.
        uint8_t index;
        /// `call` for a `_queue_call_node`, whose payload is the caller's element and whose memory
        /// the queue does not own.
        _queue_node_kind kind;
};

/// Descriptor of an allocated node: the head, and what allocation, construction and destruction
/// need.
struct _queue_node_desc : _queue_desc_head
{
        /// Byte size of the node, for allocation and deallocation.
        uint16_t size;
        /// Alignment of the node.
        uint8_t align;
        /// Offset of the payload within the node.
        uint8_t offset;
        /// The pushed type's operations; null for a trivially copyable type, which needs none.
        _queue_node_vtable const* vt;
};

/// The operations of a pushed type that is not trivially copyable. A trivially copyable one is
/// pushed and released byte-wise, so it has none.
struct _queue_node_vtable
{
        /// Destroy the node and its payload, without releasing the memory. Never null: a
        /// trivially destructible payload gets the shared `_queue_node_no_destroy` instead of a
        /// thunk of its own.
        void ( *destroy )( _queue_node& ) noexcept;
        /// Construct the node at `p` for `d`, moving its payload from the element at `src`.
        _queue_node& ( *construct )( void* p, _queue_node_desc const& d, void* src ) noexcept;
};

/// Shared intrusive-list node for everything the queue links: queued items, parked waiters and
/// the `close()` waiter.
struct _queue_link : zll::ll_base< _queue_link >
{
        /// Does nothing when it is in no list.
        void _unlink() noexcept
        {
                zll::detach( *this );
        }

        [[nodiscard]] bool _linked() noexcept
        {
                return !zll::detached( *this );
        }

protected:
        ~_queue_link() = default;
};

template < typename T >
using _queue_list = _typed_list< T, _queue_link >;

/// Link node for one queued value; the payload lives in the derived `_queue_node_of<T>`.
struct _queue_node : _queue_link
{
        explicit _queue_node( _queue_desc_head const& d ) noexcept
          : _desc( &d )
        {
        }

        _queue_desc_head const* _desc;
};

template < typename T >
struct _queue_node_of : _queue_node
{
        template < typename U >
        _queue_node_of( _queue_node_desc const& d, U&& val ) noexcept(
            std::is_nothrow_constructible_v< T, U > )
          : _queue_node( d )
          , _val( (U&&) val )
        {
        }

        /// Never overlaps the header, so that the descriptor's `offset` holds for an empty `T`.
        T _val;
};

/// With `derived_elements` an element type need not be constructible, so the node of each pushed
/// type is checked instead.
template < typename CFG, typename T >
concept _queue_node_size_fits =
    _queue_cfg_derived_elements< CFG > ||
    ( sizeof( _queue_node_of< T > ) <= std::numeric_limits< uint16_t >::max() );

template < typename CFG, typename T >
concept _queue_node_align_fits =
    _queue_cfg_derived_elements< CFG > ||
    ( alignof( _queue_node_of< T > ) <= std::numeric_limits< uint8_t >::max() );

struct _queue_call_node;

/// Base of every call's vtable: what a node refers to without knowing the call's signature set.
struct _queue_call_vtable_base
{
};

/// The producer's operation state, queued among allocated nodes; the payload is the caller's
/// element at `_src`. `_vt` is the operation state's `_queue_call_vtable`, whose rows complete
/// the receiver at `_recv`.
struct _queue_call_node : _queue_node
{
        _queue_call_node( _queue_desc_head const& d, void* src ) noexcept
          : _queue_node( d )
          , _src( src )
        {
        }

        void*                          _src;
        void*                          _recv;
        _queue_call_vtable_base const* _vt;
};

struct _queue_waiter;

/// What a waiter type does when the queue drives it; see `_queue_waiter::_advance()` and
/// `_queue_waiter::_receive()`.
struct _queue_waiter_ops
{
        bool ( *advance )( _queue_waiter& );
        void ( *receive )( _queue_waiter&, _queue_node& );
};

/// The `receive` of the waiters that are never delivered to: producers and the `close()` waiter.
inline void _queue_waiter_never_receives( _queue_waiter& /*w*/, _queue_node& /*n*/ ) noexcept
{
        ECOR_ASSERT( false );  // NOLINT(misc-static-assert)
}

/// Link node for a parked waiter, erased over the queue's element types. Consumers, producers
/// and the `close()` waiter all use it.
struct _queue_waiter : _queue_link
{
        /// The queue nudges this waiter to make progress. Returns true when the waiter has
        /// completed its receiver and unlinked itself, false when it still cannot proceed.
        bool _advance()
        {
                return _ops->advance( *this );
        }

        /// Take delivery of `n`, detached from the queue, and release it through the queue's
        /// `_release()`, unless the waiter keeps it: a pump keeps the node until its handler
        /// finishes.
        ///
        /// The waiter chooses *how*, which is what keeps the typed delivery path out of
        /// programs that do not use it: a `pop()` operation picks its per-element-type
        /// `set_value` row by the node's `index`, while a pump hands the node's payload to its
        /// handler and never instantiates those rows at all.
        ///
        /// Producers and the `close()` waiter are never delivered to.
        void _receive( _queue_node& n )
        {
                _ops->receive( *this, n );
        }

protected:
        explicit _queue_waiter( _queue_waiter_ops const& ops ) noexcept
          : _ops( &ops )
        {
        }

        ~_queue_waiter() = default;

private:
        _queue_waiter_ops const* _ops;
};

inline void _queue_node_no_destroy( _queue_node& /*n*/ ) noexcept
{
}

/// The per-element-type operations behind `_queue_node_vtable`. Nothing here may depend on the
/// queue's type list: one instantiation serves every queue that carries a `T`.
template < typename T >
struct _queue_node_ops
{
        using node_type = _queue_node_of< T >;

        static void destroy( _queue_node& n ) noexcept
        {
                static_cast< node_type& >( n ).~node_type();
        }

        /// `src` points at an element its owner gives up: it is moved from.
        static _queue_node& construct( void* p, _queue_node_desc const& d, void* src ) noexcept
        {
                return *::new ( p ) node_type( d, std::move( *static_cast< T* >( src ) ) );
        }

        /// The shared `_queue_node_no_destroy` when the payload needs no destructor call, which
        /// keeps `destroy` from being instantiated at all. The `if constexpr` is load-bearing: a
        /// conditional expression would odr-use `destroy` in both branches and emit the thunk
        /// regardless.
        [[nodiscard]] static consteval auto destroy_fn() noexcept
        {
                if constexpr ( std::is_trivially_destructible_v< T > )
                        return &_queue_node_no_destroy;
                else
                        return &destroy;
        }
};

template < typename T >
concept _queue_needs_vtable = !std::is_trivially_copyable_v< T >;

/// Vtable of the node that carries a `T`, shared by every queue over `T`.
template < typename T >
inline constexpr _queue_node_vtable _queue_node_vtable_of{
    .destroy   = _queue_node_ops< T >::destroy_fn(),
    .construct = &_queue_node_ops< T >::construct };

/// `vt` of the descriptor of `T`: null, and no vtable instantiated, when it needs none.
template < typename T >
[[nodiscard]] consteval _queue_node_vtable const* _queue_vt_of() noexcept
{
        if constexpr ( _queue_needs_vtable< T > )
                return &_queue_node_vtable_of< T >;
        else
                return nullptr;
}

/// Descriptor of the node that carries a `T`, delivered as the element type at position `I`;
/// shared by every queue that has `T` there.
template < typename T, std::size_t I >
inline constexpr _queue_node_desc _queue_node_desc_of{
    { .payload = std::is_empty_v< T > ? uint16_t( 0 ) : uint16_t( sizeof( T ) ),
      .index   = uint8_t( I ),
      .kind    = _queue_node_kind::item },
    sizeof( _queue_node_of< T > ),
    alignof( _queue_node_of< T > ),
    uint8_t( ( sizeof( _queue_node ) + alignof( T ) - 1 ) & ~( alignof( T ) - 1 ) ),
    _queue_vt_of< T >() };

/// Descriptor of the call node that carries a `T` at position `I`: the node is the producer's
/// operation state and holds the element's address, so only the head exists.
template < typename T, std::size_t I >
inline constexpr _queue_desc_head _queue_call_desc_of{
    .payload = std::is_empty_v< T > ? uint16_t( 0 ) : uint16_t( sizeof( T ) ),
    .index   = uint8_t( I ),
    .kind    = _queue_node_kind::call };

/// Lifecycle of a queue. Monotonic: a queue only ever moves forward through these states.
enum class _queue_state : uint8_t
{
        /// Accepting values.
        open,
        /// `close()` has been called; items already queued still drain to consumers.
        closing,
        /// Drained: parked waiters have been completed and the `close()` sender has fired.
        finished,
};

/// The whole `close()` half of the queue core, kept out of the core itself so that a
/// non-closeable queue carries none of it.
template < typename Core, bool Closeable >
struct _queue_close_base;

template < typename Core >
struct _queue_close_base< Core, true >
{
        /// Senders returned by `close()` that are still waiting for the queue to drain.
        _queue_list< _queue_waiter > _done;

        /// Stop accepting new values. Parked producers are stopped at once; items already
        /// queued are still delivered.
        void _close()
        {
                Core& c = static_cast< Core& >( *this );
                if ( c._state != _queue_state::open )
                        return;
                c._state = _queue_state::closing;
                while ( !c._producers.empty() )
                        std::ignore = c._producers.take_front()._advance();
                c._service();
        }

        /// Finish a pending close once the last item has been handed over.
        void _service_closed()
        {
                Core& c = static_cast< Core& >( *this );
                if ( c._state != _queue_state::closing || !c._items.empty() )
                        return;
                c._state = _queue_state::finished;
                while ( !c._consumers.empty() )
                        std::ignore = c._consumers.take_front()._advance();
                while ( !_done.empty() )
                        std::ignore = _done.take_front()._advance();
        }
};

template < typename Core >
struct _queue_close_base< Core, false >
{
        void _service_closed() noexcept
        {
        }
};

template < bool Closeable >
struct _queue_core_base : _queue_close_base< _queue_core_base< Closeable >, Closeable >
{
        static constexpr bool _closeable = Closeable;

        _queue_core_base() noexcept                            = default;
        _queue_core_base( _queue_core_base const& )            = delete;
        _queue_core_base& operator=( _queue_core_base const& ) = delete;

        /// Link a freshly constructed node and drive the queue.
        void _commit_node( _queue_node& n )
        {
                _items.link_back( n );
                ++_count;
                _service();
        }

        /// Hand the oldest item to `c` if there is one. Returns false when the queue is empty.
        /// `Serve` may be false only for a queue on which nothing waits for an item to leave: no
        /// producer can park and it cannot close.
        template < bool Serve >
        bool _take_into( _queue_waiter& c )
        {
                if ( _items.empty() )
                        return false;
                auto& n = _items.take_front();
                --_count;
                c._receive( n );
                if constexpr ( Serve )
                        _service();
                return true;
        }

        /// Drive the queue to a resting state: feed parked consumers, retry parked producers,
        /// and finish a pending close once no items remain.
        ///
        /// Re-entrant calls (a receiver pushing or popping from within its completion) return
        /// immediately; the outermost call re-checks and picks the work up.
        void _service()
        {
                if ( _busy )
                        return;
                _busy = true;
                for ( ;; ) {
                        if ( !_items.empty() && !_consumers.empty() ) {
                                auto& n = _items.take_front();
                                --_count;
                                auto& c = _consumers.take_front();
                                c._receive( n );
                                continue;
                        }
                        if ( !_producers.empty() && _producers.front()._advance() )
                                continue;
                        break;
                }
                this->_service_closed();
                _busy = false;
        }

        /// True once `close()` has been called, whether or not the queue has drained yet.
        [[nodiscard]] bool _is_closed() const noexcept
        {
                return _state != _queue_state::open;
        }

        /// True once the queue has drained and every waiter has been completed.
        [[nodiscard]] bool _is_finished() const noexcept
        {
                return _state == _queue_state::finished;
        }

        _queue_list< _queue_node >   _items;
        _queue_list< _queue_waiter > _consumers;
        _queue_list< _queue_waiter > _producers;
        std::size_t                  _count = 0;
        _queue_state                 _state = _queue_state::open;
        /// Re-entrancy guard for `_service()`; orthogonal to `_state`.
        bool _busy = false;
};

template < memory_resource Mem, bool Closeable >
struct _queue_core : _queue_core_base< Closeable >
{
        using _base_t = _queue_core_base< Closeable >;

        explicit _queue_core( Mem& mem ) noexcept
          : _mem( mem )
        {
        }

        _queue_core( _queue_core const& )            = delete;
        _queue_core& operator=( _queue_core const& ) = delete;

        /// Precondition: no producer, consumer or call is still pending.
        ~_queue_core()
        {
                ECOR_ASSERT( this->_producers.empty() );
                ECOR_ASSERT( this->_consumers.empty() );
                while ( !this->_items.empty() ) {
                        auto& n = this->_items.take_front();
                        ECOR_ASSERT( n._desc->kind == _queue_node_kind::item );
                        _release_node( n );
                }
        }

        [[nodiscard]] void* _alloc_node( _queue_node_desc const& d ) noexcept
        {
                return ecor::allocate( _mem, d.size, d.align );
        }

        /// Allocate a node for `d`'s element type, copy its payload from `src` and link it.
        /// Returns false when the memory resource has no room.
        ///
        /// One body for every trivially copyable element type of every queue over this core,
        /// which every `try_push()` of such a type calls instead of inlining allocation,
        /// construction and linking at its call site.
        bool _push_bytes( _queue_node_desc const& d, void const* src )
        {
                void* p = _alloc_node( d );
                if ( !p )
                        return false;
                auto& n = *::new ( p ) _queue_node( d );
                std::memcpy( static_cast< unsigned char* >( p ) + d.offset, src, d.payload );
                this->_commit_node( n );
                return true;
        }

        /// `_push_bytes()` for an element type whose vtable's `construct` moves the payload in.
        bool _push_constructed( _queue_node_desc const& d, void* src )
        {
                void* p = _alloc_node( d );
                if ( !p )
                        return false;
                this->_commit_node( d.vt->construct( p, d, src ) );
                return true;
        }

        /// Push the element at `src` that `d` describes: moved in by its vtable's `construct`
        /// when it has one, copied byte-wise otherwise; left untouched when the memory resource
        /// has no room. `Plain` and `AllTyped` say that no element type of the queue, or every
        /// one, has a vtable.
        template < bool Plain, bool AllTyped >
        ECOR_FORCE_INLINE bool _push( _queue_node_desc const& d, void* src )
        {
                if constexpr ( Plain )
                        return _push_bytes( d, src );
                else if constexpr ( AllTyped )
                        return _push_constructed( d, src );
                else if ( d.vt )
                        return _push_constructed( d, src );
                else
                        return _push_bytes( d, src );
        }

        /// The queue is done with the allocated node `n`: destroy it and return its memory.
        void _release_node( _queue_node& n ) noexcept
        {
                auto const& d = static_cast< _queue_node_desc const& >( *n._desc );
                if ( d.vt )
                        d.vt->destroy( n );
                ecor::deallocate( _mem, &n, d.size, d.align );
        }

        /// Release the item `n`, which a consumer kept after taking it. With `Serve`, retry the
        /// producers waiting for its memory.
        template < bool Serve >
        void _release_kept( _queue_node& n )
        {
                ECOR_ASSERT( n._desc->kind == _queue_node_kind::item );
                _release_node( n );
                if constexpr ( Serve )
                        this->_service();
        }

        Mem& _mem;
};

/// True when `R`'s environment carries a stop token that can actually be triggered.
template < typename R >
concept _queue_stoppable = !unstoppable_token< _stop_token_of_t< env_type< R > > >;

/// The stop callback of an operation state `Op`, which must provide `_cancel()`. With
/// `Stoppable` false it holds nothing and `_disarm()` is empty.
template < typename Op, bool Stoppable >
struct _queue_cancel_base
{
        /// Register the callback and return true. When `token` has already been asked to stop,
        /// register nothing and return false; the caller completes the operation stopped. A
        /// registration under a requested stop would run `_cancel()` inside `emplace`, which
        /// writes to the operation state after the receiver may have destroyed it.
        [[nodiscard]] bool _arm( auto&& token )
        {
                if ( token.stop_requested() )
                        return false;
                _cb.emplace( (decltype( token )&&) token, _fire{ static_cast< Op* >( this ) } );
                return true;
        }

        void _disarm() noexcept
        {
                _cb.reset();
        }

        _queue_cancel_base() noexcept                              = default;
        _queue_cancel_base( _queue_cancel_base const& )            = delete;
        _queue_cancel_base& operator=( _queue_cancel_base const& ) = delete;

private:
        struct _fire
        {
                Op* op;

                /// Runs inside `inplace_stop_source::request_stop()`, so it must not destroy
                /// the callback it is running from — only unlink and complete.
                void operator()() noexcept
                {
                        op->_cancel();
                }
        };

        _manual_slot< inplace_stop_callback< _fire > > _cb;
};

template < typename Op >
struct _queue_cancel_base< Op, false >
{
        void _disarm() noexcept
        {
        }
};

/// Cancellation applies to a parked consumer when the configuration allows it *and* the
/// receiver carries a triggerable stop token.
template < typename Q, typename R >
concept _queue_consumer_stoppable =
    Q::config_type::pop_api == async_queue_api::cancellable && _queue_stoppable< R >;

/// The same, for a parked producer.
template < typename Q, typename R >
concept _queue_producer_stoppable =
    Q::config_type::push_api == async_queue_api::cancellable && _queue_stoppable< R >;

/// Everything of `async_queue::push()`'s operation state but the element: parking, retrying
/// and cancellation, for every element type pushed with the same receiver type into any queue
/// over `Core`.
template < typename Core, bool Plain, bool AllTyped, bool Stoppable, typename R >
struct _queue_push_op_base
  : _queue_waiter,
    _queue_cancel_base< _queue_push_op_base< Core, Plain, AllTyped, Stoppable, R >, Stoppable >
{
        using operation_state_concept = operation_state_t;

        static constexpr bool _closeable = Core::_closeable;

        _queue_push_op_base( Core& core, _queue_node_desc const& d, void* src, R r ) noexcept(
            std::is_nothrow_move_constructible_v< R > )
          : _queue_waiter( _waiter_ops )
          , _core( core )
          , _desc( &d )
          , _src( src )
          , _r( std::move( r ) )
        {
        }

        _queue_push_op_base( _queue_push_op_base const& )            = delete;
        _queue_push_op_base& operator=( _queue_push_op_base const& ) = delete;

        void start()
        {
                if constexpr ( _closeable )
                        if ( _core._is_closed() ) {
                                _r.set_stopped();
                                return;
                        }
                if ( _core.template _push< Plain, AllTyped >( *_desc, _src ) ) {
                        _r.set_value();
                        return;
                }
                if constexpr ( Stoppable )
                        if ( !this->_arm( get_stop_token( get_env( _r ) ) ) ) {
                                _r.set_stopped();
                                return;
                        }
                _core._producers.link_back( *this );
        }

        /// Invoked from the stop callback.
        void _cancel() noexcept
        {
                this->_unlink();
                _r.set_stopped();
        }

        static bool _advance_fn( _queue_waiter& w )
        {
                return static_cast< _queue_push_op_base& >( w )._on_advance();
        }

        static constexpr _queue_waiter_ops _waiter_ops{
            &_advance_fn,
            &_queue_waiter_never_receives };

        bool _on_advance()
        {
                if constexpr ( _closeable )
                        if ( _core._is_closed() ) {
                                _unregister();
                                _r.set_stopped();
                                return true;
                        }
                if ( !_core.template _push< Plain, AllTyped >( *_desc, _src ) )
                        return false;
                _unregister();
                _r.set_value();
                return true;
        }

private:
        void _unregister() noexcept
        {
                this->_unlink();
                this->_disarm();
        }

        Core&                    _core;
        _queue_node_desc const*  _desc;
        void*                    _src;
        ECOR_NO_UNIQUE_ADDRESS R _r;
};

template < typename Q, typename R >
using _queue_push_op_base_of = _queue_push_op_base<
    typename Q::_traits::core_t,
    Q::_traits::plain,
    Q::_traits::all_vtables,
    _queue_producer_stoppable< Q, R >,
    R >;

/// Operation state of `async_queue::push()`: the shared base, and the element it pushes.
template < typename Q, typename T, typename R >
struct _queue_push_op final : _queue_push_op_base_of< Q, R >
{
        _queue_push_op( Q& q, T val, R r ) noexcept(
            std::is_nothrow_move_constructible_v< R > && std::is_nothrow_move_constructible_v< T > )
          : _queue_push_op_base_of< Q, R >(
                q._core,
                Q::_traits::template desc_of< T >,
                std::addressof( _val ),
                std::move( r ) )
          , _val( std::move( val ) )
        {
        }

private:
        ECOR_NO_UNIQUE_ADDRESS T _val;
};

/// Sender returned by `async_queue::push()`.
template < typename Q, typename T >
struct _queue_push_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = typename Q::_traits::push_completions_t;

        Q* _q;
        T  _val;

        template < receiver R >
        _queue_push_op< Q, T, R > connect( R receiver ) noexcept(
            std::is_nothrow_move_constructible_v< R > && std::is_nothrow_move_constructible_v< T > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for push()'s completion signatures" );
                return { *_q, std::move( _val ), std::move( receiver ) };
        }
};

/// The rows of a call's receiver over `S...`; see `_queue_call_vtable_t`.
template < typename... S >
struct _queue_call_vtable : _queue_call_vtable_base, _sig_vtable< S... >
{
        template < typename R >
        constexpr _queue_call_vtable( _tag< R > r ) noexcept
          : _sig_vtable< S... >( r, r )
        {
        }
};

/// With `set_stopped_t()` first, `_queue_call_vtable< set_stopped_t() >` is a base: a call's
/// operation state completes it stopped through that base without knowing the set.
template < typename S0, typename... S >
struct _queue_call_vtable< set_stopped_t(), S0, S... > : _queue_call_vtable< set_stopped_t() >,
                                                         _sig_vtable< S0, S... >
{
        template < typename R >
        constexpr _queue_call_vtable( _tag< R > r ) noexcept
          : _queue_call_vtable< set_stopped_t() >( r )
          , _sig_vtable< S0, S... >( r, r )
        {
        }

        using _queue_call_vtable< set_stopped_t() >::invoke;
        using _sig_vtable< S0, S... >::invoke;
};

/// The call vtable of the signature set `Sigs`: its rows, with `set_stopped_t()` sorted first
/// when the set has it.
template < typename Sigs >
using _queue_call_vtable_t =
    _apply_to_sigs_t< _queue_call_vtable, _sigs_front_t< set_stopped_t(), Sigs > >;

template < typename R, typename Sigs >
inline constexpr _queue_call_vtable_t< Sigs > _queue_call_vtable_of{ _tag< R >{} };

template < typename Q, typename R >
concept _queue_call_stoppable =
    _sigs_contains_set_stopped< typename Q::_traits::call_sigs_t > && _queue_stoppable< R >;

/// Everything of `async_queue::push_and_wait()`'s operation state but the receiver; it is the
/// queue node.
///
/// Precondition: not destroyed while a consumer holds the call.
template < typename Core, bool Stoppable >
struct _queue_call_op_base : _queue_call_node,
                             _queue_cancel_base< _queue_call_op_base< Core, Stoppable >, Stoppable >
{
        static constexpr bool _closeable = Core::_closeable;

        _queue_call_op_base( Core& core, _queue_desc_head const& d, void* src ) noexcept
          : _queue_call_node( d, src )
          , _core( core )
        {
        }

        _queue_call_op_base( _queue_call_op_base const& )            = delete;
        _queue_call_op_base& operator=( _queue_call_op_base const& ) = delete;

        /// A call still queued leaves the queue, which may let a pending `close()` complete.
        ~_queue_call_op_base()
        {
                if ( this->_linked() ) {
                        --_core._count;
                        if constexpr ( _closeable ) {
                                // `_service()` must find the queue without this call; otherwise
                                // the link's own destructor unlinks it.
                                this->_unlink();
                                _core._service();
                        }
                }
        }

        void _start( auto stop_token, void* receiver, _queue_call_vtable_base const& receiver_rows )
        {
                _recv = receiver;
                _vt   = &receiver_rows;
                if constexpr ( _closeable )
                        if ( _core._is_closed() ) {
                                _complete_stopped();
                                return;
                        }
                if constexpr ( Stoppable )
                        if ( !this->_arm( stop_token ) ) {
                                _complete_stopped();
                                return;
                        }
                // A parked consumer may complete this call inside `_service()`, after which this
                // object may be gone.
                Core& core = _core;
                core._items.link_back( *this );
                ++core._count;
                core._service();
        }

        void _cancel() noexcept
        {
                if ( !this->_linked() )
                        return;
                this->_unlink();
                --_core._count;
                // The receiver may destroy this object inside `_complete_stopped()`.
                Core& core = _core;
                _complete_stopped();
                if constexpr ( _closeable )
                        core._service();
        }

        /// Precondition: the call's signature set has a stopped row.
        ECOR_FORCE_INLINE void _complete_stopped()
        {
                static_cast< _queue_call_vtable< set_stopped_t() > const* >( _vt )->invoke(
                    set_stopped_t{}, _recv );
        }

private:
        Core& _core;
};

/// Operation state of `async_queue::push_and_wait()`: the shared part and the receiver.
template < typename Core, typename Sigs, bool Stoppable, typename R >
struct _queue_call_op final : _queue_call_op_base< Core, Stoppable >
{
        using operation_state_concept = operation_state_t;
        using _base                   = _queue_call_op_base< Core, Stoppable >;

        _queue_call_op( Core& core, _queue_desc_head const& d, void* src, R r ) noexcept(
            std::is_nothrow_move_constructible_v< R > )
          : _base( core, d, src )
          , _r( std::move( r ) )
        {
        }

        void start()
        {
                this->_start(
                    get_stop_token( get_env( _r ) ),
                    static_cast< void* >( &_r ),
                    _queue_call_vtable_of< R, Sigs > );
        }

private:
        ECOR_NO_UNIQUE_ADDRESS R _r;
};

template < typename Q, typename R >
using _queue_call_op_of = _queue_call_op<
    typename Q::_traits::core_t::_base_t,
    typename Q::_traits::call_sigs_t,
    _queue_call_stoppable< Q, R >,
    R >;

/// Sender returned by `async_queue::push_and_wait()`. Refers to the caller's element, which must
/// outlive the operation state.
template < typename Q, typename T >
struct _queue_call_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = typename Q::_traits::call_sigs_t;

        Q* _q;
        T* _src;

        template < receiver R >
        _queue_call_op_of< Q, R >
        connect( R receiver ) noexcept( std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for push_and_wait()'s completion signatures" );
                return {
                    _q->_core,
                    Q::_traits::template call_desc_of< T >,
                    _src,
                    std::move( receiver ) };
        }
};

/// Operation state of `async_queue::close()`. Completes at once when the queue is already
/// quiescent, otherwise parks until it becomes so.
template < typename Core, typename R >
struct _queue_close_op final : _queue_waiter
{
        using operation_state_concept = operation_state_t;

        _queue_close_op( Core& core, R r ) noexcept( std::is_nothrow_move_constructible_v< R > )
          : _queue_waiter( _waiter_ops )
          , _core( &core )
          , _r( std::move( r ) )
        {
        }

        _queue_close_op( _queue_close_op const& )            = delete;
        _queue_close_op& operator=( _queue_close_op const& ) = delete;

        void start()
        {
                if ( _core->_is_finished() ) {
                        _r.set_value();
                        return;
                }
                _core->_done.link_back( *this );
        }

        /// The queue has drained, which is precisely what this sender was waiting for.
        bool _on_advance()
        {
                _r.set_value();
                return true;
        }

        static bool _advance_fn( _queue_waiter& w )
        {
                return static_cast< _queue_close_op& >( w )._on_advance();
        }

        static constexpr _queue_waiter_ops _waiter_ops{
            &_advance_fn,
            &_queue_waiter_never_receives };

private:
        Core*                    _core;
        ECOR_NO_UNIQUE_ADDRESS R _r;
};

/// Sender returned by `async_queue::close()`.
template < typename Core >
struct _queue_close_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = ecor::completion_signatures< set_value_t() >;

        Core* _core;

        template < receiver R >
        _queue_close_op< Core, R >
        connect( R receiver ) noexcept( std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for close()'s completion signatures" );
                return { *_core, std::move( receiver ) };
        }
};

/// The payload of the detached node `n`: in the node, or the caller's element of a call. `Call` is
/// false for a queue without calls.
template < bool Call >
[[nodiscard]] ECOR_FORCE_INLINE void* _queue_payload( _queue_node& n ) noexcept
{
        if constexpr ( Call )
                if ( n._desc->kind == _queue_node_kind::call )
                        return static_cast< _queue_call_node& >( n )._src;
        return reinterpret_cast< unsigned char* >( &n ) +
               static_cast< _queue_node_desc const& >( *n._desc ).offset;
}

/// A queue over `core` whose calls have the signatures `CallSigs` is done with the detached node
/// `n`. An allocated node is destroyed and its memory returned; a call is complete, since taking
/// its element is the completion that a pop or `try_pop()` delivers, the receiver's nullary value
/// row.
template < typename CallSigs, typename Core >
void _queue_release( Core& core, _queue_node& n )
{
        if constexpr ( _queue_call_sigs< CallSigs >::nullary )
                if ( n._desc->kind == _queue_node_kind::call ) {
                        auto& c = static_cast< _queue_call_node& >( n );
                        static_cast< _queue_call_vtable_t< CallSigs > const* >( c._vt )->invoke(
                            set_value_t{}, c._recv );
                        return;
                }
        ECOR_ASSERT( n._desc->kind == _queue_node_kind::item );
        core._release_node( n );
}

/// Everything of a pop operation but its receiver, shared by `pop()` and `pop_value()` and by
/// every queue over `Core` whose calls have the signatures `CallSigs`. `_rows` reaches the
/// receiver: its `set_stopped()` first when the operation can stop, then its `set_value()` for
/// each element type, by the descriptor's index.
template < typename Core, typename CallSigs, bool Stoppable >
struct _queue_pop_op_base
  : _queue_waiter,
    _queue_cancel_base< _queue_pop_op_base< Core, CallSigs, Stoppable >, Stoppable >
{
        using _row_t = void ( * )( _queue_pop_op_base&, void* );

        static constexpr bool _closeable = Core::_closeable;
        static constexpr bool _call      = !std::same_as< CallSigs, ecor::completion_signatures<> >;
        static constexpr bool _stops     = Stoppable || _closeable;

        _queue_pop_op_base( Core& core, _row_t const* rows ) noexcept
          : _queue_waiter( _waiter_ops )
          , _core( core )
          , _rows( rows )
        {
        }

        _queue_pop_op_base( _queue_pop_op_base const& )            = delete;
        _queue_pop_op_base& operator=( _queue_pop_op_base const& ) = delete;

        /// Takes an item or parks; false when the receiver is to be completed stopped at once.
        /// When true, the receiver may already have completed and destroyed this object.
        [[nodiscard]] bool _start( auto&& token )
        {
                // Queues that differ in `push_api` share this base, so it always serves.
                if ( _core.template _take_into< true >( *this ) )
                        return true;
                if constexpr ( _closeable )
                        if ( _core._is_closed() )
                                return false;
                if constexpr ( Stoppable )
                        if ( !this->_arm( token ) )
                                return false;
                _core._consumers.link_back( *this );
                return true;
        }

        void _cancel() noexcept
        {
                this->_unlink();
                _rows[0]( *this, nullptr );
        }

private:
        void _on_receive( _queue_node& n )
        {
                // The receiver may destroy this object inside its row.
                Core&        core = _core;
                _row_t const row  = _rows[_stops + n._desc->index];
                _unregister();
                row( *this, _queue_payload< _call >( n ) );
                _queue_release< CallSigs >( core, n );
        }

        /// A consumer is only nudged while the queue is closing.
        bool _on_advance()
        {
                if constexpr ( _closeable ) {
                        _unregister();
                        _rows[0]( *this, nullptr );
                }
                return true;
        }

        static bool _advance_fn( _queue_waiter& w )
        {
                return static_cast< _queue_pop_op_base& >( w )._on_advance();
        }

        static void _receive_fn( _queue_waiter& w, _queue_node& n )
        {
                static_cast< _queue_pop_op_base& >( w )._on_receive( n );
        }

        static constexpr _queue_waiter_ops _waiter_ops{ &_advance_fn, &_receive_fn };

        void _unregister() noexcept
        {
                this->_unlink();
                this->_disarm();
        }

        Core&         _core;
        _row_t const* _rows;
};

template < typename Q, typename R >
using _queue_pop_op_base_of = _queue_pop_op_base<
    typename Q::_traits::core_t,
    typename Q::_traits::call_sigs_t,
    _queue_consumer_stoppable< Q, R > >;

/// Operation state of `async_queue::pop()`, and of `pop_value()` with `Owned`.
template < typename Q, typename R, bool Owned >
struct _queue_pop_op final : _queue_pop_op_base_of< Q, R >
{
        using operation_state_concept = operation_state_t;
        using _base                   = _queue_pop_op_base_of< Q, R >;

        _queue_pop_op( Q& q, R r ) noexcept( std::is_nothrow_move_constructible_v< R > )
          : _base( q._core, Q::template _pop_rows< _queue_pop_op >() )
          , _r( std::move( r ) )
        {
        }

        void start()
        {
                if ( !this->_start( get_stop_token( get_env( _r ) ) ) )
                        if constexpr ( _base::_stops )
                                _r.set_stopped();
        }

        static constexpr typename _base::_row_t _stopped_row() noexcept
        {
                return &_stopped_fn;
        }

        /// `payload` is valid only until this returns.
        template < typename T >
        static void _value_row( _base& b, void* payload )
        {
                auto& self = static_cast< _queue_pop_op& >( b );
                if constexpr ( Owned )
                        self._r.set_value( std::move( *static_cast< T* >( payload ) ) );
                else
                        self._r.set_value( *static_cast< T* >( payload ) );
        }

private:
        static void _stopped_fn( _base& b, void* /*payload*/ )
        {
                static_cast< _queue_pop_op& >( b )._r.set_stopped();
        }

        ECOR_NO_UNIQUE_ADDRESS R _r;
};

/// Sender returned by `async_queue::pop()`, and by `pop_value()` with `Owned`.
template < typename Q, bool Owned >
struct _queue_pop_sender
{
        using sender_concept        = sender_t;
        using completion_signatures = std::conditional_t<
            Owned,
            typename Q::_traits::pop_value_completions_t,
            typename Q::_traits::pop_completions_t >;

        Q* _q;

        template < receiver R >
        _queue_pop_op< Q, R, Owned >
        connect( R receiver ) noexcept( std::is_nothrow_move_constructible_v< R > )
        {
                static_assert(
                    _receiver_for_impl< R, completion_signatures >::value,
                    "Receiver does not satisfy the requirements for the completion signatures of "
                    "pop() or pop_value()" );
                return { *_q, std::move( receiver ) };
        }
};

/// Gives an `async_queue` its `value_type`, the type `try_pop()` returns, unless it has
/// `derived_elements`.
template < bool Has, typename V >
struct _queue_value_type_base
{
        using value_type = V;
};

template < typename V >
struct _queue_value_type_base< false, V >
{
};

/// The queue `Q` delivers `U` as one of its element types: `U` is one, or with `derived_elements`
/// derives from exactly one.
template < typename Q, typename U >
concept _queue_accepts = !std::is_void_v< typename Q::_traits::template slot_t< U > >;

/// `U` can be pushed by value into the queue `Q`: it is accepted, nothrow move constructible and
/// admitted by `trivially_copyable_only`, its node fits the descriptor, and for a derived `U` its
/// element type lies at its start and `U` has a vtable whenever every element type has one.
template < typename Q, typename U >
concept _queue_pushable = _queue_accepts< Q, U > && std::is_nothrow_move_constructible_v< U > &&
                          _queue_admits< typename Q::config_type, U > &&
                          sizeof( _queue_node_of< U > ) <= std::numeric_limits< uint16_t >::max() &&
                          alignof( _queue_node_of< U > ) <= std::numeric_limits< uint8_t >::max() &&
                          ( std::same_as< U, typename Q::_traits::template slot_t< U > > ||
                            ( _base_at_start< typename Q::_traits::template slot_t< U >, U > &&
                              (!Q::_traits::all_vtables || _queue_needs_vtable< U >) ) );

/// What an `async_queue< CFG, Ts... >` derives at compile time from its configuration and its
/// element types, and where both are validated.
template < queue_config CFG, typename... Ts >
struct _queue_traits
{
        static_assert( sizeof...( Ts ) > 0, "async_queue requires at least one element type" );
        static_assert(
            _all_distinct< Ts... >::value,
            "async_queue element types must be pairwise distinct" );
        static_assert(
            ( ( _queue_cfg_derived_elements< CFG > ||
                std::is_nothrow_move_constructible_v< Ts > ) &&
              ... ),
            "async_queue element types must be nothrow move constructible" );
        static_assert(
            !_queue_cfg_derived_elements< CFG > || _none_derived_from_another< Ts... >,
            "with derived_elements no async_queue element type may derive from another" );
        static_assert(
            _queue_admits< CFG, Ts... >,
            "async_queue element types must be trivially copyable; set "
            "trivially_copyable_only = false in the queue configuration to admit others" );

        // Limits imposed by the narrowed fields of `_queue_node_desc`.
        static_assert(
            sizeof...( Ts ) <= std::numeric_limits< uint8_t >::max(),
            "every async_queue element type's index must be below the uint8_t maximum" );
        static_assert(
            ( _queue_node_size_fits< CFG, Ts > && ... ),
            "async_queue element types must be smaller than 64 KiB" );
        static_assert(
            ( _queue_node_align_fits< CFG, Ts > && ... ),
            "async_queue element types must have an alignment of 255 or less" );

        using variant_t = inplace_variant< Ts... >;

        using call_sigs_t = typename CFG::push_and_wait_signatures;

        /// True when the queue has `push_and_wait()`.
        static constexpr bool call = !std::same_as< call_sigs_t, ecor::completion_signatures<> >;

        static_assert(
            !call || _queue_call_sigs< call_sigs_t >::basic,
            "push_and_wait_signatures must hold only set_value_t, set_error_t and set_stopped_t "
            "signatures" );
        static_assert(
            !call || _queue_call_sigs< call_sigs_t >::values == 1,
            "push_and_wait_signatures must hold exactly one set_value_t signature" );
        static_assert(
            !call || _queue_call_sigs< call_sigs_t >::at_most_one_argument,
            "the set_value_t signature of push_and_wait_signatures must take at most one argument" );
        static_assert(
            !call || _queue_call_sigs< call_sigs_t >::stopped <= 1,
            "push_and_wait_signatures must hold at most one set_stopped_t()" );
        static_assert(
            !call || !CFG::is_closeable || _queue_call_sigs< call_sigs_t >::stopped == 1,
            "a closeable queue's push_and_wait_signatures must hold set_stopped_t(): a call started "
            "after close() completes with it" );

        /// True when taking an element by itself completes what carried it: the queue has no
        /// `push_and_wait()` calls, or their `set_value_t` signature takes no argument.
        static constexpr bool can_take = !call || _queue_call_sigs< call_sigs_t >::nullary;

        using core_t = _queue_core< typename CFG::mem_type, CFG::is_closeable >;

        static constexpr bool derived = _queue_cfg_derived_elements< CFG >;

        /// True when a producer may park for its memory: the queue has `push()`.
        static constexpr bool producers_park = CFG::push_api != async_queue_api::try_only;

        /// True when something may wait for an item to leave the queue: a producer parked for
        /// its memory, or a pending `close()`.
        static constexpr bool serves_takes = producers_park || CFG::is_closeable;

        /// True when no pushed type has a vtable: every element type is trivially copyable and
        /// the queue admits no derived types.
        static constexpr bool plain = !derived && ( !_queue_needs_vtable< Ts > && ... );

        /// True when every element type has a vtable: none is trivially copyable.
        static constexpr bool all_vtables = ( _queue_needs_vtable< Ts > && ... );

        /// Position of the element type that a pushed `U` is delivered as.
        template < typename U >
        static constexpr std::size_t slot_index = _match_index< derived, U, Ts... >;

        template < typename U >
        using slot_t = _type_at_t< slot_index< U >, _type_list< Ts..., void > >;

        /// Descriptor of the node that carries a `T`.
        template < typename T >
        static constexpr _queue_node_desc const& desc_of =
            _queue_node_desc_of< T, slot_index< T > >;

        /// Descriptor of the call that carries a `T`.
        template < typename T >
        static constexpr _queue_desc_head const& call_desc_of =
            _queue_call_desc_of< T, slot_index< T > >;

        /// Whether the element type at each index has a vtable.
        static constexpr bool typed_at[] = { _queue_needs_vtable< Ts >... };

        /// `set_stopped()` is reachable when the waiter kind can be cancelled, or when
        /// `close()` can stop it. When neither holds the signature is omitted rather than
        /// promising a completion that can never happen.
        template < bool Stoppable >
        using stopped_sigs_t = std::conditional_t<
            Stoppable || CFG::is_closeable,
            ecor::completion_signatures< set_stopped_t() >,
            ecor::completion_signatures<> >;

        using pop_completions_t = _sigs_concat_t<
            ecor::completion_signatures< set_value_t( Ts& )... >,
            stopped_sigs_t< CFG::pop_api == async_queue_api::cancellable > >;
        using pop_value_completions_t = _sigs_concat_t<
            ecor::completion_signatures< set_value_t( Ts )... >,
            stopped_sigs_t< CFG::pop_api == async_queue_api::cancellable > >;
        using push_completions_t = _sigs_concat_t<
            ecor::completion_signatures< set_value_t() >,
            stopped_sigs_t< CFG::push_api == async_queue_api::cancellable > >;
};

/// Asynchronous queue holding values of any of the types `Ts...` in a single FIFO order.
/// `CFG` is a compile-time configuration satisfying `queue_config`; see `queue_default_cfg`.
///
/// Nodes are allocated from the memory resource, so the depth of the queue is bounded by it
/// rather than by a fixed count, and elements of very different sizes each cost only what they
/// need.
///
/// A queue frees its nodes oldest first when it is the only user of its memory resource and is
/// drained by `try_pop()`, by `pop()` or `pop_value()`, or by one `event_pump`: a
/// `fifo_buffer_memory` serves it, and a `circular_buffer_memory` reclaims it without fragmenting.
/// It frees them out of order with several pumps, with a pump beside another consumer, or when a
/// receiver of `pop()` takes another element inside `set_value()`. Such a queue needs a
/// `circular_buffer_memory`, where the space of a node freed between two held ones is reused only
/// once every older node, or every newer one, has been freed.
///
/// Configuring `task_memory_resource` as `mem_type` collapses every queue in the program onto
/// one instantiation of the internals.
///
/// Both steps have a synchronous and an asynchronous form:
///  - `try_push(v)` / `push(v)` — the sender parks the producer when the resource is full and
///    completes once the value has been accepted.
///  - `try_pop()` / `pop()` and `pop_value()` — the senders park the consumer while the queue is
///    empty. `pop()` lends the item to its receiver, `pop_value()` moves it into its receiver.
///
/// `pop()` and `pop_value()` complete with one `set_value` row per element type, so a receiver
/// dispatches by overload without materialising a variant.
///
/// Several consumers may be parked at once; each item goes to the longest-waiting one.
///
/// Not thread-safe, and not usable from an interrupt: completing a parked waiter runs receiver
/// code inside `push()`.
///
/// A handler draining a queue holds its event's node, so it must not wait for memory from the
/// queue's memory resource: `co_await push()` on that queue, or on another one over the same
/// resource, may wait for space that only the handler itself frees. Use `try_push()` there.
///
template < queue_config CFG, typename... Ts >
struct async_queue
  : _queue_value_type_base< !_queue_cfg_derived_elements< CFG >, inplace_variant< Ts... > >
{
        /// Configuration this queue was instantiated with.
        using config_type = CFG;
        /// Memory resource that queue nodes are allocated from.
        using mem_type = typename CFG::mem_type;
        /// Compile-time facts about this queue; its instantiation validates `CFG` and `Ts...`.
        using _traits = _queue_traits< CFG, Ts... >;

        /// Construct a queue drawing node memory from `mem`, which must outlive the queue.
        explicit async_queue( mem_type& mem ) noexcept
          : _core( mem )
        {
        }

        /// Bytes that one `T` takes in a ring. The end of a ring stays unused when an element does
        /// not fit there, so a buffer needs the sum over its elements plus `max_node_size`.
        template < typename T >
                requires( _queue_pushable< async_queue, T > )
        static constexpr std::size_t node_size =
            // Every node ends at a multiple of `alignof( _queue_node )`, where the next may start.
            _round_up( mem_type::block_overhead, alignof( _queue_node ) ) +
            sizeof( _queue_node_of< T > ) + alignof( _queue_node_of< T > ) - alignof( _queue_node );

        /// The largest `node_size` of the element types.
        static constexpr std::size_t max_node_size = [] {
                static_assert(
                    !_traits::derived,
                    "with derived_elements, take the largest node_size of the types you push" );
                return std::max( { node_size< Ts >... } );
        }();

        async_queue( async_queue const& )            = delete;
        async_queue& operator=( async_queue const& ) = delete;

        [[nodiscard]] std::size_t size() const noexcept
        {
                return _core._count;
        }

        [[nodiscard]] bool empty() const noexcept
        {
                return _core._count == 0;
        }

        /// True once `close()` has been called. Only on a closeable queue.
        [[nodiscard]] bool closed() const noexcept
                requires( CFG::is_closeable )
        {
                return _core._is_closed();
        }

        /// Enqueue `val` without waiting. Returns false when the queue is closed or the memory
        /// resource has no room for the node.
        template < typename T >
                requires( _queue_pushable< async_queue, T > )
        [[nodiscard]] bool try_push( T val )
        {
                return try_push( push_bundle( std::move( val ) ) );
        }

        /// Lets one non-template function push elements of every type in this queue. A
        /// `push_bundle` refers to one element and records which of the queue's element types it
        /// is. It is the same type whatever the element, so a function can take it as an ordinary
        /// parameter and pass it on to `try_push()`.
        ///
        /// `try_push()` is a template, so a wrapper around it, such as one that takes a mutex,
        /// would have to be a template as well and would be compiled again for every element
        /// type. A wrapper that takes a `push_bundle` instead is a single plain function: every
        /// element type converts to `push_bundle` implicitly at the call site.
        ///
        /// ```
        /// using event_queue = ecor::async_queue< cfg, temperature, button >;
        ///
        /// bool locked_push( event_queue& q, event_queue::push_bundle const& b )
        /// {
        ///         std::lock_guard< std::mutex > lock( queue_mutex );
        ///         return q.try_push( b );
        /// }
        ///
        /// button pressed{ 3 };
        /// locked_push( q, temperature{ 2150 } );
        /// locked_push( q, std::move( pressed ) );
        /// ```
        ///
        /// Pass the element as an rvalue, a temporary or `std::move( x )`: it is moved into the
        /// queue when the push succeeds and left as it was when the push fails. The bundle only
        /// refers to the element, so create it in the call that uses it, as above.
        struct push_bundle
        {
                /// An lvalue deduces `T` as a reference, which is not an element type.
                template < typename T >
                        requires( _queue_pushable< async_queue, T > )
                push_bundle( T&& val ) noexcept
                  : _desc( &_traits::template desc_of< T > )
                  , _src( std::addressof( val ) )
                {
                }

        private:
                friend async_queue;

                _queue_node_desc const* _desc;
                void*                   _src;
        };

        /// `try_push()` of an element erased into a `push_bundle`.
        [[nodiscard]] ECOR_FORCE_INLINE bool try_push( push_bundle const& b )
        {
                if constexpr ( CFG::is_closeable )
                        if ( _core._is_closed() )
                                return false;
                return _push( *b._desc, b._src );
        }

        /// Sender that enqueues `val`, parking the producer while the memory resource is full.
        /// Completes with `set_value()` once the value has been accepted, or `set_stopped()` if
        /// the queue is closed first.
        template < typename T >
                requires( _queue_pushable< async_queue, T > )
        [[nodiscard]] _queue_push_sender< async_queue, T >
        push( T val ) noexcept( std::is_nothrow_move_constructible_v< T > )
                requires( CFG::push_api != async_queue_api::try_only )
        {
                return { this, std::move( val ) };
        }

        /// Sender that queues the element `ev` refers to, in FIFO order with pushed items, and
        /// completes with one of `push_and_wait_signatures` once a consumer has finished with it,
        /// which may leave `ev` moved-from. A queued call honours its receiver's stop token when
        /// the signatures hold `set_stopped_t()`; a taken call completes with the consumer's
        /// outcome.
        ///
        /// Preconditions: nothing but the consumer touches `ev` until completion; once a consumer
        /// has taken the call, the operation state is not destroyed before it completes; the queue
        /// outlives a call that is still queued.
        template < typename T >
                requires( _queue_accepts< async_queue, T > )
        [[nodiscard]] _queue_call_sender< async_queue, typename _traits::template slot_t< T > >
        push_and_wait( T& ev ) noexcept
                requires( _traits::call )
        {
                return { this, std::addressof( ev ) };
        }

        /// Take the oldest item without waiting. Returns an empty variant when the queue is
        /// empty. The node is released before the value is returned, so holding the result
        /// across a suspension point does not pin the memory resource. A `push_and_wait()` call
        /// taken this way completes with `set_value()` before this returns.
        [[nodiscard]] typename _traits::variant_t try_pop()
                requires( !_traits::derived && _traits::can_take )
        {
                typename _traits::variant_t v;
                if ( _core._items.empty() )
                        return v;
                auto& n = _core._items.take_front();
                --_core._count;
                _take( n, v );
                _release( n );
                if constexpr ( _traits::serves_takes )
                        _core._service();
                return v;
        }

        /// Sender that takes the oldest item, parking the consumer while the queue is empty.
        /// Completes with `set_value(T&)`, a reference valid only during that call, or with
        /// `set_stopped()`. A `push_and_wait()` call taken this way completes with `set_value()`
        /// once the receiver returns.
        [[nodiscard]] _queue_pop_sender< async_queue, false > pop() noexcept
                requires( CFG::pop_api != async_queue_api::try_only && _traits::can_take )
        {
                return { this };
        }

        /// As `pop()`, but the receiver takes ownership of the item: `set_value(T)`.
        [[nodiscard]] _queue_pop_sender< async_queue, true > pop_value() noexcept
                requires(
                    !_traits::derived && CFG::pop_api != async_queue_api::try_only &&
                    _traits::can_take )
        {
                return { this };
        }

        /// Stop accepting new values and return a sender that completes once the queue is
        /// drained. Parked producers are stopped immediately; items already queued are still
        /// delivered; parked consumers are stopped once nothing is left.
        _queue_close_sender< typename _traits::core_t::_base_t > close()
                requires( CFG::is_closeable )
        {
                _core._close();
                return { &_core };
        }

        [[nodiscard]] ECOR_FORCE_INLINE static void* _payload( _queue_node& n ) noexcept
        {
                return _queue_payload< _traits::call >( n );
        }

        template < typename Op >
        static constexpr typename Op::_base::_row_t _pop_rows_stopping[] = {
            Op::_stopped_row(),
            &Op::template _value_row< Ts >... };

        template < typename Op >
        static constexpr
            typename Op::_base::_row_t _pop_rows_values[] = { &Op::template _value_row< Ts >... };

        /// The rows of the pop operation `Op`: its `set_stopped()` when it can stop, then its
        /// `set_value()` for each element type.
        template < typename Op >
        static constexpr typename Op::_base::_row_t const* _pop_rows() noexcept
        {
                if constexpr ( Op::_base::_stops )
                        return _pop_rows_stopping< Op >;
                else
                        return _pop_rows_values< Op >;
        }

        /// Move the payload of the detached node `n` into `dst`, which must be empty: moved by
        /// its type when that is not trivially copyable, byte-wise otherwise. Decided at compile
        /// time unless the queue mixes both kinds of element type.
        ECOR_FORCE_INLINE static void _take( _queue_node& n, typename _traits::variant_t& dst )
                requires( !_traits::derived )
        {
                _queue_desc_head const& d   = *n._desc;
                void*                   src = _payload( n );
                if constexpr ( _traits::plain )
                        dst._emplace_bytes( d.index, src, d.payload );
                else if ( _traits::all_vtables || _traits::typed_at[d.index] ) {
                        _traits::variant_t::_visit_at( d.index, src, [&]< typename T >( T& e ) {
                                if constexpr ( _queue_needs_vtable< T > )
                                        ::new ( dst._data() ) T( std::move( e ) );
                        } );
                        dst._mark( d.index );
                } else
                        dst._emplace_bytes( d.index, src, d.payload );
        }

        void _release( _queue_node& n )
        {
                _queue_release< typename _traits::call_sigs_t >( _core, n );
        }

        /// Release the item `n`, kept out of the queue by a consumer, and serve the producers
        /// waiting for its memory.
        void _release_kept( _queue_node& n )
        {
                _core.template _release_kept< _traits::producers_park >( n );
        }

        /// Internal — park `w` as a consumer, handing it the oldest item at once if there is
        /// one. Returns false when the queue is closed and will never deliver again.
        ///
        /// PRIVATE, used only for ecor internals.
        bool _park_consumer( _queue_waiter& w )
        {
                if ( _core.template _take_into< _traits::serves_takes >( w ) )
                        return true;
                if constexpr ( CFG::is_closeable )
                        if ( _core._is_closed() )
                                return false;
                _core._consumers.link_back( w );
                return true;
        }

private:
        template < typename, typename, bool >
        friend struct _queue_pop_op;
        template < typename, typename, typename >
        friend struct _queue_push_op;
        template < typename, typename >
        friend struct _queue_call_sender;

        /// Push the element at `src` that `d` describes; see `_queue_core::_push()`.
        ECOR_FORCE_INLINE bool _push( _queue_node_desc const& d, void* src )
        {
                return _core.template _push< _traits::plain, _traits::all_vtables >( d, src );
        }

        typename _traits::core_t _core;
};

/// -------------------------------------------------------------------------------
/// event_pump — drains an async_queue through a user-supplied handler

template < typename Ctx, typename H, typename E >
concept _has_member_handle = requires( Ctx& ctx, H& h, E& e ) {
        { h.handle( ctx, e ) } -> sender;
};

template < typename Ctx, typename H, typename E >
concept _has_adl_handle = requires( Ctx& ctx, H& h, E& e ) {
        { handle( ctx, h, e ) } -> sender;
};

/// CPO invoking a handler for one event. Users provide either:
///  - a member function: `auto handle(task_context auto& ctx, E& ev)`
///  - an ADL free function: `auto handle(task_context auto& ctx, H& handler, E& ev)`
///
/// The returned type must be a sender, and the same sender type for every event the handler
/// accepts — see `pump_config::sender_type`. The member is preferred over a free function.
///
/// A task takes its context from its coroutine's first argument, which for a member `handle`
/// is the handler, not `ctx`. A member whose task is to use `ctx` returns the task of a free or
/// `static` coroutine that takes `ctx` first; the ADL form can be that coroutine itself.
struct _handle_t
{
        template < typename Ctx, typename H, typename E >
        sender auto operator()( Ctx& ctx, H& h, E& e ) const
        {
                if constexpr ( _has_member_handle< Ctx, H, E > )
                        return h.handle( ctx, e );
                else {
                        static_assert(
                            _has_adl_handle< Ctx, H, E >,
                            "handler provides no handle() for this event type" );
                        return handle( ctx, h, e );
                }
        }
};
inline constexpr _handle_t handle{};

template < typename H, typename E, typename... Ev >
concept _has_member_on_error = requires( H& h, E& e, Ev&... ev ) { h.on_error( e, ev... ); };

template < typename H, typename E, typename... Ev >
concept _has_adl_on_error = requires( H& h, E& e, Ev&... ev ) { on_error( h, e, ev... ); };

/// CPO invoking a handler's hook for a sender that failed. Users may provide either:
///  - a member function: `void on_error(Err& err)`
///  - an ADL free function: `void on_error(H& handler, Err& err)`
///
/// Both may take the event as well, `Ev& ev`, as the last argument. The member is preferred over
/// a free function.
struct _on_error_t
{
        template < typename H, typename E, typename... Ev >
                requires( _has_member_on_error< H, E, Ev... > || _has_adl_on_error< H, E, Ev... > )
        ECOR_FORCE_INLINE void operator()( H& h, E& err, Ev&... ev ) const
        {
                if constexpr ( _has_member_on_error< H, E, Ev... > )
                        h.on_error( err, ev... );
                else
                        on_error( h, err, ev... );
        }
};
inline constexpr _on_error_t on_error{};

template < typename H, typename... Ev >
concept _has_member_on_stopped = requires( H& h, Ev&... ev ) { h.on_stopped( ev... ); };

template < typename H, typename... Ev >
concept _has_adl_on_stopped = requires( H& h, Ev&... ev ) { on_stopped( h, ev... ); };

/// CPO invoking a handler's hook for a sender that was stopped. Users may provide either:
///  - a member function: `void on_stopped()`
///  - an ADL free function: `void on_stopped(H& handler)`
///
/// Both may take the event as well, `Ev& ev`, as the last argument. The member is preferred over
/// a free function.
struct _on_stopped_t
{
        template < typename H, typename... Ev >
                requires( _has_member_on_stopped< H, Ev... > || _has_adl_on_stopped< H, Ev... > )
        ECOR_FORCE_INLINE void operator()( H& h, Ev&... ev ) const
        {
                if constexpr ( _has_member_on_stopped< H, Ev... > )
                        h.on_stopped( ev... );
                else
                        on_stopped( h, ev... );
        }
};
inline constexpr _on_stopped_t on_stopped{};

/// Default `event_pump` configuration. `Ctx` is the task context handed to the handler,
/// `Sender` the type every `handle()` overload returns.
///
/// As with `queue_default_cfg`, optional facilities are off by default and opted into by
/// deriving.
template < task_context Ctx, sender Sender >
struct pump_default_cfg
{
        using ctx_type    = Ctx;
        using sender_type = Sender;

        /// Enables `stop()`, and with it the stop source, the completion source and the
        /// cancellation wiring that the pump's environment propagates into the queue's parked
        /// consumer. Off by default: it is the most expensive flag in the library.
        static constexpr bool is_stoppable = false;
};

/// Concept for the `event_pump` configuration.
template < typename T >
concept pump_config =
    task_context< typename T::ctx_type > && sender< typename T::sender_type > && requires {
            { T::is_stoppable } -> std::convertible_to< bool >;
    };

/// The `stop()` half of an `event_pump`, kept out of the pump so an unstoppable one carries
/// none of it: no stop source, no completion source, no `stop()` at all, and an environment
/// with no stop token.
///
/// CRTP on the pump: stopping has to unlink it from the queue if it is parked there.
template < typename Pump, bool Stoppable >
struct _pump_stop_base;

template < typename Pump >
struct _pump_stop_base< Pump, true >
{
        /// Stop draining and return a sender that completes once the pump is idle, however late it
        /// is started. A running handler is asked to stop through its stop token; events left in
        /// the queue stay there.
        _exit_sender< _pump_stop_base > stop()
        {
                static_cast< Pump& >( *this )._stop_src.request_stop();
                static_cast< Pump& >( *this )._unpark();
                return { this };
        }

        void _wake_idle() noexcept
        {
                static_cast< Pump& >( *this )._unpark();
        }

        /// True once the pump should take no further events, either because it was stopped or
        /// because `queue_done` says the queue closed under it. Completes the `stop()` sender
        /// on the way out.
        bool _stopping( bool queue_done )
        {
                if ( !static_cast< Pump& >( *this )._stop_src.stop_requested() && !queue_done )
                        return false;
                broadcast( _done_src, []( auto& e ) {
                        e.set_value();
                } );
                return true;
        }

        ll_source< unit, set_value_t() > _done_src;
};

template < typename Pump >
struct _pump_stop_base< Pump, false >
{
        /// Only the queue closing can end an unstoppable pump.
        [[nodiscard]] bool _stopping( bool queue_done ) const noexcept
        {
                return queue_done;
        }
};

template < typename VT, typename S, bool Nullary >
struct _queue_call_accepts_sig : std::false_type
{
};

template < typename VT, bool Nullary, typename... Args >
struct _queue_call_accepts_sig< VT, set_value_t( Args... ), Nullary >
  : std::bool_constant< Nullary || _vtable_can_call_value< VT, Args... > >
{
};

template < typename VT, bool Nullary, typename E >
struct _queue_call_accepts_sig< VT, set_error_t( E ), Nullary >
  : std::bool_constant< _vtable_can_call_error< VT, E > >
{
};

template < typename VT, bool Nullary >
struct _queue_call_accepts_sig< VT, set_stopped_t(), Nullary >
  : std::bool_constant< _vtable_can_call_stopped< VT > >
{
};

/// True when every signature in `Sigs` has a row in the call vtable `VT`: a value converts into
/// the value row or is dropped by a nullary one, an error needs a row its type converts to,
/// stopped needs the stopped row.
template < typename VT, typename Sigs, bool Nullary >
struct _queue_call_accepts;

template < typename VT, bool Nullary, typename... S >
struct _queue_call_accepts< VT, completion_signatures< S... >, Nullary >
  : std::bool_constant< ( _queue_call_accepts_sig< VT, S, Nullary >::value && ... && true ) >
{
};

/// True when a pump over `Queue` may run a handler whose sender completes with `HandlerSigs`:
/// every signature has a row in the queue's call vtable, or the queue has no calls.
template < typename Queue, typename HandlerSigs >
concept _pump_answers_calls =
    !Queue::_traits::call ||
    _queue_call_accepts<
        _queue_call_vtable_t< typename Queue::_traits::call_sigs_t >,
        HandlerSigs,
        _queue_call_sigs< typename Queue::_traits::call_sigs_t >::nullary >::value;

/// The `schedulable` base of an `event_pump`, holding the node of the item or call being handled.
/// With `Call` it completes a call with its handler's completion.
template < typename Sigs, bool Call >
struct _pump_call_base;

template < typename Sigs >
struct _pump_call_base< Sigs, true > : _reschedulable
{
        using _reschedulable::_reschedulable;

        using _vtable_t = _queue_call_vtable_t< Sigs >;

        static constexpr bool _nullary = _queue_call_sigs< Sigs >::nullary;

        /// A handler run finished with `Tag( args... )`: complete the call it handled, if it was
        /// one, and come back through the scheduler. An item stays in `_kept`, for the pump to
        /// release once the handler's operation state is gone.
        template < typename Tag, typename... Args >
        void _finish( Tag /*tag*/, Args&&... args )
        {
                if ( _kept->_desc->kind == _queue_node_kind::call ) {
                        auto&       c  = static_cast< _queue_call_node& >( *_kept );
                        auto const* vt = static_cast< _vtable_t const* >( c._vt );
                        _kept          = nullptr;
                        if constexpr ( std::same_as< Tag, set_value_t > && _nullary )
                                vt->invoke( Tag{}, c._recv );
                        else
                                vt->invoke( Tag{}, c._recv, (Args&&) args... );
                }
                this->_reschedule();
        }

        /// Complete the kept call, which no handler ran for, stopped when the set has a stopped
        /// row. Precondition: `_kept` is a call.
        void _abandon()
        {
                auto& c = static_cast< _queue_call_node& >( *std::exchange( _kept, nullptr ) );
                if constexpr ( _queue_call_sigs< Sigs >::stopped != 0 )
                        static_cast< _vtable_t const* >( c._vt )->invoke(
                            set_stopped_t{}, c._recv );
        }

        /// Null when nothing is being handled.
        _queue_node* _kept = nullptr;
};

template < typename Sigs >
struct _pump_call_base< Sigs, false > : _reschedulable
{
        using _reschedulable::_reschedulable;

        template < typename Tag, typename... Args >
        void _finish( Tag /*tag*/, Args&&... /*args*/ ) noexcept
        {
                this->_reschedule();
        }

        /// Null when nothing is being handled.
        _queue_node* _kept = nullptr;
};

/// Everything a pump's handler receiver reaches: the call half and the stop source.
template < typename Sigs, bool Call, bool Stoppable >
struct _pump_core : _pump_call_base< Sigs, Call >
{
        using env_type = _owner_env< _pump_core, Stoppable >;

        _pump_core( task_core& core, schedulable::resume_fn resume ) noexcept
          : _pump_call_base< Sigs, Call >( core, resume )
        {
        }

        ECOR_NO_UNIQUE_ADDRESS
        std::conditional_t< Stoppable, inplace_stop_source, _absent< inplace_stop_source > >
            _stop_src;
};

/// Receives the completion of one handler run of a pump over `Core`. `Pump` is the pump when its
/// handler has `on_error()` or `on_stopped()`, which run first; otherwise void.
template < typename Core, typename Pump >
struct _pump_handler_recv
{
        using receiver_concept = receiver_t;

        Core* p;

        void set_value( auto&&... vals ) noexcept
        {
                p->_finish( set_value_t{}, (decltype( vals )&&) vals... );
        }

        template < typename E >
        void set_error( E&& err )
        {
                if constexpr ( !std::is_void_v< Pump > )
                        static_cast< Pump* >( p )->_on_error( err );
                p->_finish( set_error_t{}, (E&&) err );
        }

        void set_stopped()
        {
                if constexpr ( !std::is_void_v< Pump > )
                        static_cast< Pump* >( p )->_on_stopped();
                p->_finish( set_stopped_t{} );
        }

        [[nodiscard]] typename Core::env_type get_env() const noexcept
        {
                return { p };
        }
};

/// The hook of `H` for the completion `S` takes the event for at least one of the types `Events`.
template < typename H, typename S, typename Events >
inline constexpr bool _event_hook_sig = false;

template < typename H, typename E, typename... Ts >
inline constexpr bool _event_hook_sig< H, set_error_t( E ), inplace_variant< Ts... > > =
    ( std::invocable< _on_error_t, H&, E&, Ts& > || ... );

template < typename H, typename... Ts >
inline constexpr bool _event_hook_sig< H, set_stopped_t(), inplace_variant< Ts... > > =
    ( std::invocable< _on_stopped_t, H&, Ts& > || ... );

/// True when the handler `H` has a hook for the completion `S` that takes no event.
template < typename H, typename S >
inline constexpr bool _pump_hook_sig = false;

template < typename H, typename E >
inline constexpr bool _pump_hook_sig< H, set_error_t( E ) > = std::invocable< _on_error_t, H&, E& >;

template < typename H >
inline constexpr bool _pump_hook_sig< H, set_stopped_t() > = std::invocable< _on_stopped_t, H& >;

/// True when the handler `H` has a hook for one of the completions `Sigs`.
template < typename H, typename Sigs, typename Events >
struct _pump_has_hooks;

template < typename H, typename... S, typename Events >
struct _pump_has_hooks< H, completion_signatures< S... >, Events >
  : std::bool_constant< (
        (_pump_hook_sig< H, S > || _event_hook_sig< H, S, Events >) || ... || false ) >
{
};

/// Drains an `async_queue` by running a handler over each event in turn.
///
/// The pump parks a consumer on the queue whenever it is idle, so it costs nothing while no
/// events arrive and needs no polling. Each event is handed to the handler through the
/// `ecor::handle` CPO, and the resulting sender runs to completion before the next event is
/// taken — exactly one handler at a time.
///
/// A running handler receives its event by reference: an item in its queue node, which stays
/// allocated until the handler finishes, a `push_and_wait()` call as the caller's own object.
/// Several pumps may share one queue.
///
/// The pump keeps its own `Handler`; with a reference type, `Driver&`, it refers to the caller's
/// object instead.
///
/// Preconditions: the context, the queue and a referred handler outlive the pump, so do the
/// operation states of the `push_and_wait()` calls it may hold, and the sender returned by
/// `stop()` completes before the pump is destroyed.
template < pump_config CFG, typename Queue, typename Handler >
struct event_pump
  : _pump_core< typename Queue::_traits::call_sigs_t, Queue::_traits::call, CFG::is_stoppable >,
    _queue_waiter,
    _pump_stop_base< event_pump< CFG, Queue, Handler >, CFG::is_stoppable >
{
        using _call_base = _pump_core<
            typename Queue::_traits::call_sigs_t,
            Queue::_traits::call,
            CFG::is_stoppable >;
        using config_type = CFG;
        using ctx_type    = typename CFG::ctx_type;
        using sender_type = typename CFG::sender_type;

        static constexpr bool is_stoppable = CFG::is_stoppable;

        event_pump( ctx_type& ctx, Queue& q, Handler h ) noexcept(
            std::is_nothrow_move_constructible_v< Handler > )
          : _call_base( get_task_core( ctx ), &schedulable::_resume_of< event_pump > )
          , _queue_waiter( _waiter_ops )
          , _ctx( ctx )
          , _q( q )
          , _h( (Handler&&) h )
        {
        }

        event_pump( event_pump const& )            = delete;
        event_pump& operator=( event_pump const& ) = delete;

        /// Precondition: no handler is running and no event is being released, as when `idle()` is
        /// true or the sender from `stop()` has completed.
        ///
        /// An item taken but not yet handled is destroyed. A taken `push_and_wait()` call
        /// completes with `set_stopped()`, or never when the queue's `push_and_wait_signatures`
        /// lacks it.
        ~event_pump()
        {
                ECOR_ASSERT( !_op.has_value() );
                if ( auto* n = this->_kept ) {
                        if constexpr ( Queue::_traits::call )
                                if ( n->_desc->kind == _queue_node_kind::call ) {
                                        this->_abandon();
                                        return;
                                }
                        _q._release_kept( *n );
                }
        }

        /// Begin draining. The pump does not touch the queue until the next `task_core` tick.
        /// To be called once.
        void start()
        {
                _reschedule();
        }

        /// Take no more events, for good. A running handler ends normally, and an event already
        /// taken is still handled; events left in the queue stay there.
        void finish() noexcept
        {
                this->_resume_with( &_resume_finished );
                this->_unlink();
        }

        /// True when no handler is running and no event is taken. Once true after `finish()`, it
        /// stays true.
        [[nodiscard]] bool idle() const noexcept
        {
                return !_op.has_value() && !this->_kept;
        }

private:
        friend _pump_stop_base< event_pump, true >;

        using _stop_base = _pump_stop_base< event_pump, CFG::is_stoppable >;
        using _event_t   = typename Queue::_traits::variant_t;

        static constexpr bool _closeable = Queue::config_type::is_closeable;
        using _env                       = typename _call_base::env_type;

        static_assert(
            _pump_answers_calls< Queue, _sender_completions_t< sender_type, _env > >,
            "every completion of the pump configuration's sender_type must have a signature in "
            "the queue's push_and_wait_signatures" );

        using _call_base::_reschedule;

        friend _pump_handler_recv< _call_base, event_pump >;

        /// Calls `f` with the event being handled.
        template < typename F >
        ECOR_FORCE_INLINE void _visit_kept( F&& f )
        {
                _queue_node& n = *this->_kept;
                _event_t::_visit_at( n._desc->index, Queue::_payload( n ), f );
        }

        template < typename E >
        void _on_error( E& err )
        {
                if constexpr ( _event_hook_sig< Handler, set_error_t( E& ), _event_t > )
                        _visit_kept( [&]< typename Ev >( Ev& ev ) {
                                if constexpr ( std::invocable< _on_error_t, Handler&, E&, Ev& > )
                                        ecor::on_error( _h, err, ev );
                                else if constexpr ( std::invocable< _on_error_t, Handler&, E& > )
                                        ecor::on_error( _h, err );
                        } );
                else if constexpr ( std::invocable< _on_error_t, Handler&, E& > )
                        ecor::on_error( _h, err );
        }

        void _on_stopped()
        {
                if constexpr ( _event_hook_sig< Handler, set_stopped_t(), _event_t > )
                        _visit_kept( [&]< typename Ev >( Ev& ev ) {
                                if constexpr ( std::invocable< _on_stopped_t, Handler&, Ev& > )
                                        ecor::on_stopped( _h, ev );
                                else if constexpr ( std::invocable< _on_stopped_t, Handler& > )
                                        ecor::on_stopped( _h );
                        } );
                else if constexpr ( std::invocable< _on_stopped_t, Handler& > )
                        ecor::on_stopped( _h );
        }

        using _handler_recv = _pump_handler_recv<
            _call_base,
            std::conditional_t<
                _pump_has_hooks< Handler, _sender_completions_t< sender_type, _env >, _event_t >::
                    value,
                event_pump,
                void > >;

        using _handler_op_t = connect_type< sender_type, _handler_recv >;

        friend schedulable;

        /// Drives one step. Reached from `start()`, from a delivered event and from a handler
        /// completion; which of those it was is read off `_op` and `_kept`.
        ///
        /// An event already taken is handled even once the pump is stopping: its handler sees
        /// the stop request through its environment.
        void _resume()
        {
                // The release runs user code, which may call `finish()`.
                if ( _op.has_value() ) {
                        _release_handled();
                        this->resume();
                        return;
                }

                if ( this->_kept ) {
                        _visit_kept( [&]( auto& e ) {
                                _op.emplace_from( [&] {
                                        return ecor::handle( _ctx, _h, e )
                                            .connect( _handler_recv{ this } );
                                } );
                        } );
                        _op->start();
                        return;
                }

                if ( this->_stopping( _queue_closed() ) )
                        return;

                // Park directly on the queue rather than through `pop()`: the pump keeps the node
                // it receives, which a pop releases.
                if ( !_q._park_consumer( *this ) )
                        if constexpr ( _closeable )
                                _queue_done = true;
        }

        /// Takes the place of `_resume()` after `finish()`: never parks on the queue.
        static void _resume_finished( schedulable::node_t& s )
        {
                auto& self = static_cast< event_pump& >( s );
                self._release_handled();
                if ( self._kept )
                        self._resume();
                else
                        (void) self._stopping( true );
        }

        /// Whatever was in flight has completed by the time the pump is scheduled again; a handler
        /// that finished also releases the event it was given.
        ///
        /// `idle()` must be false for all user code that runs in here.
        void _release_handled()
        {
                if ( _op.has_value() ) {
                        _op.destroy_then_clear();
                        if ( _queue_node* n = this->_kept ) {
                                _q._release_kept( *n );
                                this->_kept = nullptr;
                        }
                }
        }

        [[nodiscard]] bool _queue_closed() const noexcept
        {
                if constexpr ( _closeable )
                        return _queue_done;
                else
                        return false;
        }

        /// Keep the item or call where it is and return to the scheduler, so handler code never
        /// runs inside a producer's `push()`.
        void _on_receive( _queue_node& n )
        {
                ECOR_ASSERT( !this->_kept );
                this->_kept = &n;
                _reschedule();
        }

        /// The queue is closing and has finished with this consumer.
        bool _on_advance()
        {
                if constexpr ( _closeable ) {
                        _queue_done = true;
                        _reschedule();
                }
                return true;
        }

        static bool _advance_fn( _queue_waiter& w )
        {
                return static_cast< event_pump& >( w )._on_advance();
        }

        static void _receive_fn( _queue_waiter& w, _queue_node& n )
        {
                static_cast< event_pump& >( w )._on_receive( n );
        }

        static constexpr _queue_waiter_ops _waiter_ops{ &_advance_fn, &_receive_fn };

        /// Leave the queue's waiter list and come back through the scheduler, so a stop is
        /// noticed even when nothing else would wake the pump.
        ///
        /// Does nothing while the pump has an event: it is then scheduled already, or it makes or
        /// runs the handler, whose operation state the next `_resume()` destroys. Stopping asks a
        /// handler to stop through its token.
        void _unpark() noexcept
        {
                if ( !idle() )
                        return;
                this->_unlink();
                _reschedule();
        }

        ctx_type&                      _ctx;
        Queue&                         _q;
        ECOR_NO_UNIQUE_ADDRESS Handler _h;

        _raw_slot< _handler_op_t > _op;
        /// The queue closed under the pump; only a closeable queue does.
        ECOR_NO_UNIQUE_ADDRESS std::conditional_t< _closeable, bool, _absent< bool > >
                               _queue_done{};
};

/// Convenience wrapper around `ll_source<unit, S...>` that exposes `set_value`, `set_error`,
/// and `set_stopped` as broadcast dispatch — all current waiters receive the signal.
/// Equivalent to calling `ecor::broadcast(src, [&](auto& e){ e.set_xxx(...); })`.
template < signature... S >
struct [[deprecated( "use ll_source<unit, S...> with ecor::broadcast()" )]] broadcast_source
{
        using sender_type = typename ll_source< unit, S... >::sender_type;

        auto schedule() noexcept
        {
                return _src.schedule();
        }
        [[nodiscard]] bool empty() const noexcept
        {
                return _src.empty();
        }

        template < typename... Args >
        void set_value( Args&&... args )
        {
                broadcast( _src, [&]( auto& e ) {
                        e.set_value( (Args&&) args... );
                } );
        }

        template < typename Err >
        void set_error( Err&& err )
        {
                broadcast( _src, [&]( auto& e ) {
                        e.set_error( (Err&&) err );
                } );
        }

        void set_stopped()
        {
                broadcast( _src, []( auto& e ) {
                        e.set_stopped();
                } );
        }

private:
        ll_source< unit, S... > _src;
};

/// Convenience wrapper around `ll_source<unit, S...>` that exposes `set_value`, `set_error`,
/// and `set_stopped` as point-to-point dispatch — only the longest-waiting task receives the
/// signal. Equivalent to `if (auto* e = src.query_next_unchecked()) e->set_xxx(...)`.
template < signature... S >
struct [[deprecated( "use ll_source<unit, S...> with query_next()" )]] fifo_source
{
        using sender_type = typename ll_source< unit, S... >::sender_type;

        auto schedule() noexcept
        {
                return _src.schedule();
        }
        [[nodiscard]] bool empty() const noexcept
        {
                return _src.empty();
        }

        template < typename... Args >
        void set_value( Args&&... args )
        {
                if ( auto* e = _src.query_next_unchecked() )
                        e->set_value( (Args&&) args... );
        }

        template < typename Err >
        void set_error( Err&& err )
        {
                if ( auto* e = _src.query_next_unchecked() )
                        e->set_error( (Err&&) err );
        }

        void set_stopped()
        {
                if ( auto* e = _src.query_next_unchecked() )
                        e->set_stopped();
        }

private:
        ll_source< unit, S... > _src;
};

}  // namespace ecor
