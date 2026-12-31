# Size suite

Flash cost of ecor's abstractions on Cortex-M4, measured from generated probes compiled with
`arm-none-eabi-g++ -Os`. Needs the Arm GNU toolchain, CMake 3.25 and Ninja on the path.

```sh
python3 test/size/size.py                      # quick tier, report in test/size/build/report.md
python3 test/size/size.py --full               # every probe
python3 test/size/size.py --against HEAD       # the working tree's header against a commit's
python3 test/size/size.py update-baseline --full
python3 test/size/size.py explain queue/pop=parking,push=try_only,close=0,call=none,stop=1,types=4,queues=1,owning=0 --against HEAD
```

A probe's figure is the sum of its `.text*` and `.rodata*` sections from `size -A`; `.data*`
plus `.bss*` is recorded beside it. `size.py --help` lists the options.

## Families

Each module in `scenarios/` is a family with its dimensions in its docstring:

| family | sweeps |
|---|---|
| `queue` | every `async_queue` configuration; element types, owning types, queues on one memory, queues that differ in their pop or push API or element ownership (`mix`) |
| `queue_memory` | a queue over `circular_buffer_memory` and over `fifo_buffer_memory`, by index type; element types, queues, `sizeof` |
| `pump` | pumps per program, stoppability, handler kinds, element types, owning and derived element types, queue flags, a queue no pump drains beside the pumped one (`beside`), `finish()` and `idle()` (`finish`) |
| `task` | task configurations, value types, coroutines, awaits per coroutine, what is awaited |
| `coroutine` | the fixed cost of one coroutine function, as the slope between 1 and 16 coroutines |
| `awaited` | one coroutine awaiting 1 to 8 sources or child tasks of one or of distinct value types |
| `co_await` | one `co_await` of each kind of awaitable, as the slope between 8 and 16 awaits |
| `or` | chains `a \|\| b \|\| ...` of 1 to 8 operands, of one sender type and of four, awaited or connected |
| `algo` | one or three `then`s, `when_all` of 2 to 8 operands, the three `let` adaptors, `stopped_as_optional`, `just_stopped`, and `schedule`, `continues_on`, `starts_on`, `on` and `affine`, awaited in a task |
| `source` | `ll_source` and `seq_source` count, stop polling, draining, awaiting |
| `pipeline` | `pipeline_buffer`s per program, over one element type or one each |
| `request` | `request_source`s per program and senders per source, against two `ll_source`s used by hand and against the same tasks without communication |
| `holder` | holders per program, factory type, distinct coroutine bodies, stopping |
| `arena` | arenas, distinct memory resource types, object types |
| `ram` | `sizeof` of every abstraction and operation state, tolerance zero |
| `program` | complete programs of 100, 300 or 1000 coroutines, with holders, queues, sources |

`--family NAME` runs one of them.

## Baselines and CI

`baseline/<toolchain>.json` holds the full tier's figures for one toolchain version, named by
`arm-none-eabi-g++ -dumpfullversion`. A run compares against the file for the toolchain in use
and exits with 1 when a probe grew by more than the tolerance, 1% with a floor of 8 bytes, or
zero for the `ram` family. Toolchains without a file report only. `update-baseline` rewrites
the file from the current run; commit it with the change that moved the numbers.

`--against REF --fail-on-growth` judges the working tree's header against REF's with the same
tolerance, both built in the same run, so it needs no baseline for the toolchain at hand. The `size`
workflow runs it on every push and pull request against the commit before, with the Arm GNU
toolchain release it downloads, and uploads the report as an artifact. A probe that only REF's
header cannot compile, such as one of a feature REF lacks, is listed in the report and compared
without it; a probe the working tree cannot compile fails the run.

## Reading a report

Each family prints its own tables, then the probes above the baseline tolerance, then every
probe with the figure of each header variant. Deltas in parentheses are against a family's
reference row, such as a default configuration; deltas in brackets are the working tree's
header against `--against` or `--variant`.

For the cause of a difference, `explain PROBE --against REF` prints the sections that changed,
demangled. `--why` adds every function whose number of inlined calls changed, with how many of
its calls GCC inlined under each header, its body size and its growth per call, read from the
dumps of `-fdump-ipa-inline-details`. `--extra-flags=-fopt-info-inline-all` puts GCC's inlining
decisions in the build log; `ninja -C test/size/build -t commands` prints the commands. The `=` is
needed, and several flags are separated by `;`:
`"--extra-flags=-Og;-finline-functions-called-once"`.

## Adding probes

A family is a module in `scenarios/` listed in `scenarios/registry.py`, with `NAME`,
`probes(tier)` and `report(results, headers, w)`; `scenarios/common.py` states the
contract and holds the shared snippets. A probe is one translation unit returned as text by its
`source()`, keyed by its dimensions as `name=value,...` so the report and the baseline can find
it. The rules that keep a figure meaningful:

- Declare externals, define nothing but `probe()`: `sink( void const* )`, `the_mem()` and the
  like are declared and never defined, so the object holds only the library's code and the glue.
- Construct every type and start every operation. A type that is merely referenced leaves its
  constructor, vtable and virtuals out of the object; so does an operation state never started.
- Give receivers the environment the comparison is about. A stop token in the receiver pulls
  the cancellation path into every operation state it reaches.
- Sweep the dimension the question is about, and more than one point of it: per-instantiation
  costs are flat across a sweep, per-type costs grow with it, and a single point cannot tell
  them apart.
