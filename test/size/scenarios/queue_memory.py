"""`async_queue` over each ring memory resource: `circular_buffer_memory` and
`fifo_buffer_memory` by index type, beside an opaque resource that adds no code of its own.

A probe is one translation unit of `queues` queues, each over a memory resource of its own of
the type `mem` names and with `types` plain element types of its own. `api=try` calls
`try_push()` for every element type and `try_pop()` once; `api=parking` adds `push()` per type
and one `pop()`, with receivers that cannot be stopped. A queue gets a resource of its own
because `fifo_buffer_memory` serves one queue; the queues still share every instantiation that
is keyed on the resource's type.

A probe keyed `sizeof` holds nothing but a `.rodata` array of `sizeof( mem )` bytes.

Dimensions: mem in opaque | circular_u8 | circular_u16 | circular_size | fifo_u8 | fifo_u16 |
fifo_size; api try | parking; types 1 | 4 | 8; queues 1 | 2 | 4.
"""
from .common import Probe, SYS_MEM, cell, delta, flash_of, key_of

NAME = 'queue_memory'

INDEX = {'u8': 'uint8_t', 'u16': 'uint16_t', 'size': 'std::size_t'}
KINDS = ('circular', 'fifo')
RINGS = tuple(f'{kind}_{idx}' for idx in INDEX for kind in KINDS)
MEMS = ('opaque',) + RINGS

# Fits the smallest index type.
BUFFER = 200

SHAPES = ('uint8_t v;', 'uint32_t v;', 'uint32_t a, b;', 'uint8_t d[16];', 'uint16_t v;',
          'uint64_t v;', 'uint8_t d[32];', 'uint32_t a, b, c;')

BASE = dict(mem='fifo_u16', api='try', types=4, queues=1)


def mem_type(mem):
    if mem == 'opaque':
        return 'sys_mem'
    kind, idx = mem.split('_')
    return f'{kind}_buffer_memory< {INDEX[idx]} >'


def probes(tier):
    out = {}

    def add(**over):
        kw = dict(BASE, **over)
        k = key_of(**kw)
        out.setdefault(k, Probe(NAME, k, lambda kw=kw: source(**kw)))

    mems = ('circular_u16', 'fifo_u16') if tier == 'quick' else MEMS
    for mem in mems:
        for types in (1, 4, 8):
            add(mem=mem, types=types)
        for queues in (2, 4) if tier == 'full' else (2,):
            add(mem=mem, queues=queues)
        if tier == 'full':
            add(mem=mem, api='parking')
            add(mem=mem, api='parking', queues=2)
    if tier == 'full':
        for mem in RINGS:
            k = f'sizeof={mem}'
            out[k] = Probe(NAME, k, lambda mem=mem: sizeof_source(mem))
    return list(out.values())


def sizeof_source(mem):
    return (f'// sizeof probe: {mem_type(mem)}\n#include <ecor/ecor.hpp>\n\n'
            'extern char const sz[];\n'
            f'char const sz[sizeof( ecor::{mem_type(mem)} )] = {{ 1 }};\n')


def source(mem, api, types, queues):
    opaque = mem == 'opaque'
    parking = api == 'parking'
    L = []
    w = L.append
    w(f'// queue memory probe: {key_of(mem=mem, api=api, types=types, queues=queues)}')
    w('#include <ecor/ecor.hpp>')
    w('')
    w('#include <cstdint>')
    w('')
    w('using namespace ecor;')
    w('')
    if opaque:
        w(SYS_MEM)
    w('namespace')
    w('{')
    w(f'using mem_t = {mem_type(mem)};')
    for q in range(queues):
        for i in range(types):
            w(f'struct e{q}_{i} {{ {SHAPES[i % len(SHAPES)]} }};')
    w('')
    w('struct cfg : queue_default_cfg< mem_t >')
    w('{')
    if parking:
        w('        static constexpr async_queue_api pop_api  = async_queue_api::parking;')
        w('        static constexpr async_queue_api push_api = async_queue_api::parking;')
    w('};')
    for q in range(queues):
        w(f'using q{q}_t = async_queue< cfg, {", ".join(f"e{q}_{i}" for i in range(types))} >;')
    w('}  // namespace')
    w('')
    for q in range(queues):
        if opaque:
            w(f'extern sys_mem& the_mem{q}();')
        else:
            w(f'extern uint8_t the_buffer{q}[{BUFFER}];')
    w('extern void sink( void const* );')
    w('extern void sink_b( bool );')
    w('')
    if parking:
        w('namespace')
        w('{')
        w('struct sig_recv')
        w('{')
        w('        using receiver_concept = receiver_t;')
        w('        void set_value() noexcept { sink( this ); }')
        w('};')
        for q in range(queues):
            w(f'struct pop_recv{q}')
            w('{')
            w('        using receiver_concept = receiver_t;')
            for i in range(types):
                w(f'        void set_value( e{q}_{i}& v ) noexcept {{ sink( &v ); }}')
            w('};')
        w('}  // namespace')
        w('')
    w('void probe()')
    w('{')
    for q in range(queues):
        if opaque:
            w(f'        q{q}_t q{q}{{ the_mem{q}() }};')
        else:
            w(f'        mem_t m{q}{{ the_buffer{q} }};')
            w(f'        q{q}_t q{q}{{ m{q} }};')
        for i in range(types):
            t = f'e{q}_{i}'
            if parking:
                w(f'        {{ auto op = q{q}.push( {t}{{}} ).connect( sig_recv{{}} ); op.start(); sink( &op ); }}')
            w(f'        sink_b( q{q}.try_push( {t}{{}} ) );')
        w(f'        {{ auto v = q{q}.try_pop(); v.visit( []( auto& x ) {{ sink( &x ); }} ); }}')
        if parking:
            w(f'        {{ auto op = q{q}.pop().connect( pop_recv{q}{{}} ); op.start(); sink( &op ); }}')
        if not opaque:
            w(f'        sink( &m{q} );')
    w('}')
    return '\n'.join(L) + '\n'


def report(results, headers, w):
    def get(h='cur', **over):
        return flash_of(results, key_of(**dict(BASE, **over)), h)

    def row(label, mem, columns):
        """One table row: each column's total, for a fifo resource with its delta against the
        circular one of the same index type."""
        ref = mem.replace('fifo', 'circular') if mem.startswith('fifo') else None
        cells = []
        for over in columns:
            v = get(mem=mem, **over)
            c = cell(v, get(mem=ref, **over) if ref else None) if v is not None else '-'
            for h in headers[1:]:
                o = get(h, mem=mem, **over)
                if o is not None and v is not None:
                    c += f' [{h}: {v - o:+d}]'
            cells.append(c)
        if any(c != '-' for c in cells):
            w(f'| {label} | ' + ' | '.join(cells) + ' |')

    w('### a queue over each ring memory resource, bytes of `.text + .rodata`')
    w('')
    w('In parentheses, a `fifo_buffer_memory` against the `circular_buffer_memory` with the'
      ' same index type. Each queue has four element types where the column does not say, and'
      ' a resource of its own.')
    w('')
    w('| mem | 1 type | 4 types | 8 types | 2 queues | 4 queues | parking | parking,'
      ' 2 queues |')
    w('|---|---:|---:|---:|---:|---:|---:|---:|')
    columns = [dict(types=1), dict(types=4), dict(types=8), dict(queues=2), dict(queues=4),
               dict(api='parking'), dict(api='parking', queues=2)]
    for mem in MEMS:
        row(mem, mem, columns)
    w('')
    sizes = {mem: flash_of(results, f'sizeof={mem}') for mem in RINGS}
    if any(v is not None for v in sizes.values()):
        w('### sizeof of a ring memory resource, bytes on cortex-m4')
        w('')
        w('| index type | circular_buffer_memory | fifo_buffer_memory | fifo − circular |')
        w('|---|---:|---:|---:|')
        for idx in INDEX:
            c, f = sizes[f'circular_{idx}'], sizes[f'fifo_{idx}']
            w(f'| {INDEX[idx]} | {cell(c)} | {cell(f)} | {delta(f, c)} |')
        w('')
