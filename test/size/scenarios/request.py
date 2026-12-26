"""`request_source`: tasks that send requests to a task that answers them.

A probe is one translation unit with `sources` request sources of distinct payload types. Each has
one `task< void >` that takes requests in an endless loop, holds each across a suspension and
answers it with a `bool`, and `senders` tasks that send in an endless loop. Every task is connected
to a receiver and started. With `kind=by_hand` the same tasks use two `ll_source`s per
`request_source`, one for the requests and one that wakes the answering task; with `kind=none` they
only suspend, so the difference to it is what the communication costs.

Dimensions: kind request | by_hand | none; sources 1 | 4 | 8; senders 1 | 4 per source.
"""
from .common import TASK_RECV, Probe, cell, flash_of, key_of

NAME = 'request'

KINDS = ('request', 'by_hand', 'none')
SHAPES = ((1, 1), (1, 4), (4, 1), (8, 1))


def probes(tier):
    out = []
    for kind in KINDS:
        for sources, senders in SHAPES if tier == 'full' else SHAPES[:1]:
            k = key_of(kind=kind, sources=sources, senders=senders)
            out.append(Probe(NAME, k, lambda kw=dict(kind=kind, n=sources,
                                                     senders=senders): source(**kw)))
    return out


CHANNEL = {
    'request': '''template < typename P >
using channel = request_source< P, set_value_t( bool ), set_stopped_t() >;
''',
    'by_hand': '''template < typename P >
struct channel
{
        ll_source< P, set_value_t( bool ) > requests;
        ll_source< unit, set_value_t() >    arrived;
};
''',
    'none': '''template < typename P >
struct channel
{
};
''',
}

SEND = {
    'request': '''                bool const ok = co_await c.schedule( P{ buf, sizeof( buf ) } );
''',
    'by_hand': '''                broadcast( c.arrived, []( auto& e ) {
                        e.set_value();
                } );
                bool const ok = co_await c.requests.schedule( P{ buf, sizeof( buf ) } );
''',
    'none': '''                (void) c;
                co_await suspend;
                bool const ok = store( buf, sizeof( buf ) );
''',
}

ANSWER = {
    'request': '''                auto req = co_await c.next();
                total += req.data().n;
                bool const ok = store( req.data().p, total );
                co_await suspend;
                req.set_value( ok );
''',
    'by_hand': '''                auto* req = c.requests.query_next();
                if ( !req ) {
                        co_await c.arrived.schedule();
                        continue;
                }
                total += req->data.n;
                bool const ok = store( req->data.p, total );
                co_await suspend;
                req->set_value( ok );
''',
    'none': '''                (void) c;
                co_await suspend;
                total += store( &total, total );
''',
}


def source(kind, n, senders):
    L = []
    w = L.append
    w(f'// request probe: {key_of(kind=kind, sources=n, senders=senders)}')
    w('#include <ecor/ecor.hpp>')
    w('')
    w('#include <cstdint>')
    w('')
    w('using namespace ecor;')
    w('')
    w('extern task_ctx& the_ctx();')
    w('extern void      sink( void const* );')
    w('extern void      fill( void*, uint32_t );')
    w('extern bool      store( void const*, uint32_t );')
    w('')
    w(TASK_RECV)
    w('namespace')
    w('{')
    for i in range(n):
        w(f'struct p{i}')
        w('{')
        w('        void const* p;')
        w('        uint32_t    n;')
        w('};')
    w(CHANNEL[kind])
    w('''template < typename P, uint32_t I >
task< void > sender( task_ctx&, channel< P >& c )
{
        char buf[16];
        for ( ;; ) {
                fill( buf, I );''')
    w(SEND[kind] + '''                if ( !ok )
                        fill( buf, 100 + I );
        }
}

template < typename P >
task< void > answerer( task_ctx&, channel< P >& c )
{
        uint32_t total = 0;
        for ( ;; ) {''')
    w(ANSWER[kind] + '''        }
}
}  // namespace

void probe()
{
        auto& ctx = the_ctx();''')
    for i in range(n):
        w(f'        channel< p{i} > c{i};')
        w(f'        auto a{i} = answerer< p{i} >( ctx, c{i} ).connect( dr{{}} );')
        w(f'        a{i}.start();')
        w(f'        sink( &a{i} );')
        for j in range(senders):
            w(f'        auto s{i}_{j} = sender< p{i}, {j} >( ctx, c{i} ).connect( dr{{}} );')
            w(f'        s{i}_{j}.start();')
            w(f'        sink( &s{i}_{j} );')
    w('        while ( ctx.core.run_once() ) {')
    w('        }')
    w('}')
    return '\n'.join(L) + '\n'


def report(results, headers, w):
    w('### flash of the communication, over the same tasks without it')
    w('')
    w('| kind | ' + ' | '.join(f'{n} sources, {s} senders each' for n, s in SHAPES) + ' |')
    w('|---|' + '---:|' * len(SHAPES))
    for kind in KINDS[:-1]:
        c = []
        for n, s in SHAPES:
            v = flash_of(results, key_of(kind=kind, sources=n, senders=s))
            o = flash_of(results, key_of(kind='none', sources=n, senders=s))
            c.append(cell(None if v is None or o is None else v - o))
        w(f'| {kind} | ' + ' | '.join(c) + ' |')
    w('')
