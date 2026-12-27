"""`pipeline_buffer`: buffers per program, one element type or one per buffer.

A probe is one translation unit of `bufs` buffers of four pointers. Each has the three functions a
driver has: a main loop that fills the buffer from an opaque source and delivers what is done, a TX
interrupt and an RX interrupt that finish their front entry and start the next one. They take the
place of `probe()`, since a program enters each of them on its own.

Dimensions: bufs 1 | 2 | 4; types 1 | n.
"""
from .common import Probe, cell, flash_of, key_of

NAME = 'pipeline'

COUNTS = (1, 2, 4)


def probes(tier):
    out = []
    for bufs in COUNTS if tier == 'full' else (1, 4):
        for types in (1, 'n') if bufs > 1 else (1,):
            k = key_of(bufs=bufs, types=types)
            out.append(Probe(NAME, k, lambda kw=dict(bufs=bufs, types=types): source(**kw)))
    return out


def source(bufs, types):
    L = []
    w = L.append
    w(f'// pipeline_buffer probe: {key_of(bufs=bufs, types=types)}')
    w('#include <ecor/ecor.hpp>')
    w('')
    for t in range(bufs if types == 'n' else 1):
        w(f'struct entry{t};')
        w(f'extern entry{t}* next( entry{t}* );')
        w(f'extern void start_tx( entry{t}* );')
        w(f'extern void start_rx( entry{t}* );')
        w(f'extern void deliver( entry{t}* );')
    w('')
    for b in range(bufs):
        t = b if types == 'n' else 0
        w('namespace')
        w('{')
        w(f'ecor::pipeline_buffer< entry{t}*, 4 > buf{b};')
        w('}  // namespace')
        w('')
        w(f'void tick{b}()')
        w('{')
        w(f'        while ( !buf{b}.full() ) {{')
        w(f'                auto* e = next( (entry{t}*) nullptr );')
        w('                if ( !e )')
        w('                        break;')
        w(f'                buf{b}.push( e );')
        w('        }')
        w(f'        while ( buf{b}.has_deliver() ) {{')
        w(f'                auto* e = buf{b}.deliver_front();')
        w(f'                buf{b}.pop();')
        w('                deliver( e );')
        w('        }')
        w('}')
        for d in ('tx', 'rx'):
            w('')
            w(f'void {d}_irq{b}()')
            w('{')
            w(f'        buf{b}.{d}_done();')
            w(f'        if ( buf{b}.has_{d}() )')
            w(f'                start_{d}( buf{b}.{d}_front() );')
            w('}')
        w('')
    return '\n'.join(L)


def report(results, headers, w):
    w('### buffers per program')
    w('')
    w('`types=n` gives every buffer an element type of its own.')
    w('')
    w('| types | ' + ' | '.join(f'{n}' for n in COUNTS) + ' | per buffer |')
    w('|---|' + '---:|' * (len(COUNTS) + 1))
    first = flash_of(results, key_of(bufs=1, types=1))
    for types in (1, 'n'):
        v = {n: flash_of(results, key_of(bufs=n, types=types)) for n in COUNTS}
        v[1] = first
        slope = '-' if v[4] is None or first is None else f'{(v[4] - first) / 3:.1f}'
        w(f'| {types} | ' + ' | '.join(cell(v[n]) for n in COUNTS) + f' | {slope} |')
    w('')
