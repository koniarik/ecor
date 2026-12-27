"""The scenario families of the size suite, in report order. A family module has NAME,
probes(tier) and report(results, headers, w); see common.py for the contract. `scenarios` is a
namespace package: the repository ignores `_*` paths, which would swallow an `__init__.py`."""
from . import (algo, arena, awaited, co_await, coroutine, holder, pipeline, program, pump, queue,
               queue_memory, ram, request, sender_or, source, task)

FAMILIES = [queue, queue_memory, pump, task, coroutine, awaited, co_await, sender_or, algo, source,
            pipeline, request, holder, arena, ram, program]
