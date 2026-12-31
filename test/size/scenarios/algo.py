"""What P2300's sender algorithms cost when a task awaits them: `then`, `when_all`, the three `let`
adaptors, `stopped_as_optional`, `just_stopped` and those that move work between schedulers.

A probe is one `task< void >` coroutine that awaits the algorithm `uses` times, every operand
reading a distinct opaque `ll_source`, so only the algorithm, its operands' operation states and
the glue are compiled. `bare` awaits the plain operand instead and is the reference row.

Algorithms:
  bare                 `co_await src.schedule()`
  then                 a void source piped through `operands` `then`s
  when_all             `co_await when_all( a.schedule(), ... )` over `operands` void sources
  let_value            a void source, continued with another void source
  let_error            a source with `set_error_t( task_error )`, recovered with `just()`
  let_stopped          a stoppable source, a stop turned into `just()`
  stopped_as_optional  a stoppable `uint32_t` source, its value or stop as an optional
  just_stopped         a void source, then `co_await just_stopped()` on a run-time condition
  schedule             `co_await schedule( sch )`, without a source
  continues_on         a void source, continued on `sch`
  starts_on            a void source, started on `sch`
  on                   `on( sch, src.schedule() )` of a void source
  on_closure           `just() | on( sch, then( f ) )`, every use with a function of its own
  affine               a void source piped through `affine`

`sch` is the scheduler of another `task_core`.

Dimensions: algo as above; operands 2 | 4 | 8 for when_all, 1 | 3 for then, 1 otherwise;
uses 1 | 4; cfg owning for tasks with `promise_owns_operations`, absent for the default task
configuration.
"""
from .common import CFGS, TASK_RECV, Probe, cell, cfg_dims, flash_of, key_of, ptask_alias

NAME = 'algo'

ALGOS = ('bare', 'then', 'when_all', 'let_value', 'let_error', 'let_stopped', 'stopped_as_optional',
         'just_stopped', 'schedule', 'continues_on', 'starts_on', 'on', 'on_closure', 'affine')
WHEN_ALL_OPERANDS = (2, 4, 8)
THENS = (1, 3)
USES = (1, 4)

DECLS = '''using void_src_t = ll_source< unit, set_value_t() >;
using err_src_t  = ll_source< unit, set_value_t(), set_error_t( task_error ) >;
using stop_src_t = ll_source< unit, set_value_t(), set_stopped_t(), get_stopped_t() >;
using val_src_t  = ll_source< unit, set_value_t( uint32_t ), set_stopped_t(), get_stopped_t() >;
void_src_t& the_void( int );
err_src_t&  the_err( int );
stop_src_t& the_stop( int );
val_src_t&  the_val( int );
task_core&  the_core();
'''


def operand_counts(algo):
    return {'when_all': WHEN_ALL_OPERANDS, 'then': THENS}.get(algo, (1,))


def dims(algo, operands, uses, cfg):
    return dict(algo=algo, operands=operands, uses=uses, **cfg_dims(cfg))


def awaits(algo, operands, u):
    """The statements of one use, number `u`, of `algo`."""
    if algo == 'bare':
        return [f'co_await the_void( {u} ).schedule();']
    if algo == 'then':
        thens = ''.join(f' | ecor::then( [] {{ sink( (void*) {operands * u + i + 1} ); }} )'
                        for i in range(operands))
        return [f'co_await ( the_void( {u} ).schedule(){thens} );']
    if algo == 'when_all':
        ops = ', '.join(f'the_void( {u * operands + i} ).schedule()' for i in range(operands))
        return [f'co_await ecor::when_all( {ops} );']
    if algo == 'let_value':
        return [f'co_await ( the_void( {2 * u} ).schedule() | ecor::let_value( [] {{',
                f'                return the_void( {2 * u + 1} ).schedule();',
                '        } ) );']
    if algo == 'let_error':
        return [f'co_await ( the_err( {u} ).schedule() | ecor::let_error( []( task_error& ) {{',
                '                return ecor::just();',
                '        } ) );']
    if algo == 'let_stopped':
        return [f'co_await ( the_stop( {u} ).schedule() | ecor::let_stopped( [] {{',
                '                return ecor::just();',
                '        } ) );']
    if algo == 'stopped_as_optional':
        return [f'{{ auto r = co_await ( the_val( {u} ).schedule() | ecor::stopped_as_optional ); '
                'sink( &r ); }']
    if algo == 'just_stopped':
        return [f'co_await the_void( {u} ).schedule();',
                'if ( now() )',
                '        co_await ecor::just_stopped();']
    if algo == 'schedule':
        return ['co_await ecor::schedule( the_core().sched() );']
    if algo == 'continues_on':
        return [f'co_await ( the_void( {u} ).schedule() | '
                'ecor::continues_on( the_core().sched() ) );']
    if algo == 'starts_on':
        return [f'co_await ecor::starts_on( the_core().sched(), the_void( {u} ).schedule() );']
    if algo == 'on':
        return [f'co_await ecor::on( the_core().sched(), the_void( {u} ).schedule() );']
    if algo == 'on_closure':
        return ['co_await ( ecor::just() | ecor::on( the_core().sched(), ecor::then( [] {',
                f'                sink( (void*) {u + 1} );',
                '        } ) ) );']
    if algo == 'affine':
        return [f'co_await ( the_void( {u} ).schedule() | ecor::affine );']
    raise ValueError(algo)


def probes(tier):
    ps = []
    for algo in ALGOS:
        for n in operand_counts(algo):
            for cfg in CFGS:
                for u in USES:
                    if tier == 'quick' and (cfg != 'default' or u != 1):
                        continue
                    ps.append(Probe(NAME, key_of(**dims(algo, n, u, cfg)),
                                    lambda algo=algo, n=n, u=u, cfg=cfg: source(algo, n, u, cfg)))
    return ps


def source(algo, operands, uses, cfg):
    L = []
    w = L.append
    w(f'// algo probe: {key_of(**dims(algo, operands, uses, cfg))}')
    w('#include <ecor/ecor.hpp>')
    w('')
    w('#include <cstdint>')
    w('')
    w('using namespace ecor;')
    w('')
    w('extern task_ctx& the_ctx();')
    w('extern void      sink( void const* );')
    w('extern uint32_t  now();')
    w('')
    w(TASK_RECV)
    w(ptask_alias(cfg))
    w(DECLS)
    w('namespace')
    w('{')
    w('ptask< void > run( task_ctx& ctx )')
    w('{')
    w('        (void) ctx;')
    for u in range(uses):
        for line in awaits(algo, operands, u):
            w('        ' + line)
    w('        co_return;')
    w('}')
    w('}  // namespace')
    w('')
    w('void probe()')
    w('{')
    w('        auto& ctx = the_ctx();')
    w('        auto  o   = run( ctx ).connect( dr{} );')
    w('        o.start();')
    w('        sink( &o );')
    w('        ctx.core.run_n( 64 );')
    w('}')
    return '\n'.join(L) + '\n'


def report(results, headers, w):
    w('### P2300 sender algorithms awaited in a task')
    w('')
    w('A row is an algorithm, for `when_all` with its operand count and for `then` with the number'
      ' in the pipe; `bare` awaits the plain'
      ' operand. A parenthesis is the delta against `bare` with the same uses and configuration;'
      ' a bracket is the delta of `cur` against another header variant.')
    w('')
    cols = [(u, cfg) for cfg in CFGS for u in USES]
    w('| algo | ' + ' | '.join(f'{u} use{"s" if u > 1 else ""}' + ('' if cfg == 'default' else
                                                                   f', {cfg}')
                                for u, cfg in cols) + ' |')
    w('|---|' + '---:|' * len(cols))
    for algo in ALGOS:
        for n in operand_counts(algo):
            label = {'when_all': f'when_all, {n} operands',
                     'then': f'then, {n} in a row'}.get(algo, algo)
            cells = []
            for u, cfg in cols:
                k = key_of(**dims(algo, n, u, cfg))
                v = flash_of(results, k)
                base = flash_of(results, key_of(**dims('bare', 1, u, cfg)))
                c = cell(v, None if algo == 'bare' else base)
                for h in headers[1:]:
                    o = flash_of(results, k, h)
                    if v is not None and o is not None:
                        c += f' [{h}: {v - o:+d}]'
                cells.append(c)
            if all(c == '-' for c in cells):
                continue
            w(f'| {label} | ' + ' | '.join(cells) + ' |')
    w('')
