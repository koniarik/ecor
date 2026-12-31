# To fix

## From the current change

- [ ] **CI size job fails on the task fix.** The suite is 10,924 bytes larger than at `c9a892a`,
      and 343 of the 865 probes that build there grow past the 1% or 8-byte tolerance; programs
      −1.1% to +0.1%, owning ones −0.1% to +1.0%. Accept the cost, or shrink it further.
- [x] **No flag beside a trivial, assignable result:** a specialization of `_manual_slot`,
      −93,012 bytes and 4 bytes less per `task< int >` frame.
- [x] **The `std::optional` in `event_pump`** (`_op`, the handler's operation): with libstdc++ the
      pump was `idle()` while it destroyed the operation of a call's handler, so `stop()` could
      complete too early. It keeps a `_raw_slot`, whose flag it clears
      after the operation is destroyed.
- [x] **`task_holder::start()` on a holder with a running task** destroyed that task. Its
      documentation says "to be called once" now, with an assertion.
- [ ] **`task_holder` takes its next step while it destroys the old task,** when that destruction
      schedules the holder and runs the event loop: a second destruction with libc++, a second task
      or an early `stop()` completion with libstdc++. A factory that runs the event loop does the
      same: `stop()` completes and a task starts after it, or two tasks are made and one leaks.
      A flag prevents it, at 8 to 14 bytes per program with a holder; not worth it in a release
      build.
- [x] **`finish()` from the destructor of an event or of a handler's operation** did not keep the
      pump from taking one more event. After every release the pump looks at its
      resume function again.
- [ ] **A `handle()` or `connect()` that throws leaves its pump stuck:** the event stays taken and
      the pump is not scheduled again, so `idle()` stays false and `stop()` never completes.
- [ ] **trctl uses `ecor::_bare_optional`,** now `_manual_slot`, in `stop_process`; it can use
      `inplace_variant` with `emplace_empty_from`, as `fs_remove_entries` does.
- [x] **The exception mark in `_cont_vtable`'s low bit was a bad design.** The promise
      holds an `_exception_flag`, empty without exceptions, and the final awaiter delivers the
      error, as `std::execution::task` does. Rethrowing instead ran into a clang bug
      (<https://github.com/llvm/llvm-project/issues/61900>).
- [x] **Mixing `-fexceptions` and `-fno-exceptions` translation units** that share a task type gave
      its promise two definitions; if the linker kept the `_complete()` built without exceptions,
      a task that threw completed with a value it never stored. The promise type now has a
      template parameter for it.
- [x] **Third Fable review, of the staged header:** the double destruction above, casts in
      `_manual_slot::emplace()`, `task< const T >`, and a task whose value type holds that task.
- [x] **Fourth and fifth Fable reviews:** no lifetime or correctness bugs. Fixed: reference value
      types, a pump handler whose operation state has a forwarding constructor, a false GCC warning
      from `~event_pump()`, and missing tests for a task that ends stopped or with an error.
- [x] **A `const` or `volatile` value type** does not compile, as in `std::execution::task`.
- [ ] **Later: a zll node that remembers its list.** A detached node keeps `_next` pointing at its
      list, so `_reschedulable` needs no `_core` and `_ll_link` no `_list`: 4 bytes of RAM less per
      task, awaited `ll_source`, `task_holder`, pump and arena, −40,672 bytes of flash over the
      suite. Goes into zll first, with its own tests; the names are open (prototype:
      `set_home`, `detach_front_home`, `link_back_home`). Prototype:
      `doc/plans/promise_shrink.py`, `home` and `--zll`.
- [ ] **Later: no stop token in the promise.** A row of the continuation vtable fetches it from the
      receiver: 4 bytes less per task and −26,060 bytes of flash on top of the item above. Costs
      8 bytes of stack and about 12 instructions per nesting level at each fetch; after the
      completion the token is empty. Prototype: `doc/plans/promise_shrink.py`, `token`.
- [x] **The awaitable copy constructor is checked on Apple clang and GCC 16 only.** Its test asks
      for a type trait that every ABI's rule rests on, and CI runs it on Linux and Windows.
- [x] **Fable review of the whole change:** findings 1 to 4 fixed; 5 is the two items below.
- [x] **Second Fable review:** all fixed: `shared_return_value` removed, the result kept in a
      member of the promise, the missing tests, the utilities moved to the top, and a task's
      value type required to be nothrow move constructible.
- [x] **A task's result aligned beyond `max_align_t`** does not compile, as `task`'s
      documentation says: the promise holds it, and the frame has no more alignment to give.
- [x] **clang-tidy 23:** the new implicit constructors are explicit. What remains above
      `c9a892a` are C-style forwarding casts, redundant `typename` and `requires( ... )`
      parentheses, as the rest of the header writes them; CI's older clang-tidy reports none.
- [x] **An exception from a local's destructor after `co_return`** no longer leaks or corrupts
      anything, whether the body catches it or not.

## Next

- [x] **Use `_type_list` wherever a list of types is all that is needed.** `std::variant` and
      `std::tuple` are left only where an object of that type is stored or passed.

- [x] **`-Og` analysis of the whole library,** 2026-12-25, for `-Og -finline-functions-called-once`:
      18.6% larger than `-Os` over the suite, programs +16%. Most of it is GCC's own. No change
      made: a pump slot without the second "is it full" check (pumps −2.75%) and a `try_push()`
      without the bundle (queues −0.9%) were declined. `shared_await_suspend` saves 2.7% on the
      generated programs in the default configuration. The sweep over `ECOR_NOINLINE`,
      `ECOR_FORCE_INLINE` and GCC's flags was skipped.

- [ ] **No size probe mixes trivially copyable and owning elements in one queue,** so nothing in the
      suite shows whether `if ( d.vt )` in `_queue_core::_push()` folds. It does at `-Os` and `-Og`.

- [ ] **`_take_result()` moves the result to the stack once more than it has to:** the vtable row
      takes it by value anyway. Delivering straight from the slot saves a move and `sizeof( T )`
      of stack, but the moved-from value then lives until the frame is destroyed. Measure it at
      `-Os` and `-Og`.

- [ ] **The promise clears `_cont_vtable` before it completes the receiver,** and checks it first,
      only to survive a second completion, which the assertion above it already reports. Calling
      the row directly saves 12,470 bytes over the suite, 56 to 176 per program, no probe larger.

- [x] **A scheduler for `task_core`, before the scopes,** as in P2300: `schedule`, the `scheduler`
      concept, `on`, `starts_on`, `continues_on`, `affine`, `read_env`, `inline_scheduler`, and the
      queries `get_scheduler`, `get_start_scheduler`, `get_completion_scheduler`,
      `get_delegation_scheduler` and `get_forward_progress_guarantee`.

- [ ] **Tasks, sources and `starts_on` do not answer `get_completion_scheduler`,** so
      `on( s, sch, closure )` does not take them as `s`. A task could: it completes on its own core.

- [ ] **`let_value`, `let_error` and `let_stopped` do not tell the inner sender where it starts.**
      In the standard ([exec.let]) its environment answers `get_start_scheduler` with the scheduler
      the first sender completed on, from `get_completion_scheduler`; in ecor it is the receiver's
      environment, unchanged, so after `continues_on( io )` the answer is wrong. The `let_*` senders
      do not answer `get_completion_scheduler` themselves either.

- [ ] **`counting_scope`, `associate` and `spawn`** as in P3149, after the scheduler, which `join()`
      needs. Decided: neither `spawn` nor a variant that reports missing memory takes a sender that
      can complete with an error, as in the standard; a task's errors are handled before it is
      spawned, and there is no task without an error list. `spawn` cannot return `bool` under the
      standard's name. Prototype and sizes: `doc/plans/async-scope.md`.

- [ ] **`async_arena` on top of `counting_scope`,** once that exists: each object holds an
      association, and the arena's `async_destroy()` is `close()` and `join()`, in place of
      `_stopped`, `_alive_list` and `_done_src`. The cleanup queue, the retries and `async_ptr`
      stay. Measure it.

## Requests from users

- [x] **README: a section of its own on what may be a task's coroutine.** Users do not see that the
      context must be the coroutine's first argument, and that a member function or a lambda
      passes its object first. It concerns every task, not only `handle()` and `async_destroy()`,
      which should link to it.
- [x] **A public way to size a queue buffer:** `async_queue::node_size< T >`, the bytes one `T`
      takes in the ring. The sum over the elements plus `max_node_size` always fits,
      wherever the ring wraps. Each memory resource states its own `block_overhead`, so custom ones
      can take part.
- [x] **The event in the pump's `on_error` and `on_stopped`:** an optional second form of each hook,
      `on_error( err, ev )` and `on_stopped( ev )`, with the same reference `handle()` got. For each
      event type the pump prefers it to the plain form.
- [x] **A light stop for every pump: `finish()` and `idle()`.** `finish()` swaps the pump's resume
      function for one that never parks, so there is no flag and no RAM: about 80 bytes where used,
      nothing elsewhere except 4 to 14 bytes per pump whose queue's `push()` waits. A handler that
      never ends still needs `stop()`.
- [x] **A "has ready work" query on `task_core`** (name open). A `const` one-liner: true when a task
      is ready to run. `run_once()` answers it already, but a loop over `run_n()`, which returns
      `void`, cannot tell whether it may sleep.
- [x] **Pass data from one task to another and wait for its reply:** `request_source`, whose
      `schedule()` completes with the answer and whose `next()` waits for a request. A request
      dropped without an answer completes as stopped; one that no task takes keeps waiting.

## Older findings

- [x] **README "Assert customization" is wrong twice:** ecor does not use `assert` by default
      (`ECOR_ASSERT` compiles to nothing), and it names `ECOR_USE_DEFAULT_ASSERT`, which nothing
      reads; the macro is `ECOR_DEFAULT_ASSERT`.
- [x] **README `sender_from` example** calls `set_error` after a C call that may already have run
      its callback; that is safe only if the API never both calls back and fails.
- [x] **`~_task_op` completed a still-attached continuation with `set_stopped`** from inside the
      destructor; a receiver that destroys its operation in `set_stopped` would destroy it twice.
      Destroying a running task completes no receiver, and the trace hook
      `on_destroy_with_continuation` is gone.
- [x] **`broadcast()` rejects sources with `get_stopped_t()`:** its template head is
      `signature... S`, so its stop-polling branch is dead; `_op_signature... S` would fix it.
- [x] **Late-started exit senders never completed:** the sender from `task_holder::stop()`,
      `async_arena::async_destroy()` or `event_pump::stop()`, started after the owner's exit tick.
      Starting one schedules an owner that has nothing running.
- [x] **`event_pump::stop()` called from inside `handle()`** destroyed the handler being made.
- [x] **`async_arena` crashed when a cleanup operation got no memory, and destroyed the object
      without its cleanup when a cleanup task got none:** cleanup takes its memory from the context,
      and is started again until it succeeds.
- [x] **README `async_arena` shows a member `async_destroy( ctx )`,** but the CPO called the member
      without arguments. The member now takes the context, as `handle` does, and that is the only
      member form.
- [x] **README `async_arena` gives the wrong reason for two-phase cleanup:** the reason is that
      `~T()` would run inside the completion of a sender `T` may own.
- [x] **Two UART tests depend on wall-clock time** (`Test_UART_Concurrency_Stress`,
      `transaction`) and fail on a loaded machine. When the stress test gives up early it also
      frees its operations while the UART thread still uses them: asan reports a
      heap-use-after-free in `uart::dispatch_rx()`.
- [x] **`Test_Transaction_Busy_Transmit` can fail on release:** the mock's interrupt thread may
      clear `tx_active` before the test checks that it was set. Failed in 2 of 6 runs.
- [x] **Review nit 4a:** a `producers_park` trait in `_queue_traits`, used by `serves_takes` and
      `_release_kept()`.
- [x] **Review nit 4b:** `test/size/README.md` family rows for the `mix` and `beside` dimensions.

- [x] **`test/size/README.md` writes `--extra-flags -fopt-info-inline-all`,** which fails:
      it needs `--extra-flags=...`, and a `;` between several flags.

- [ ] **No test checks what must not compile.** The message for a coroutine whose first argument is
      not a context has none. A ctest case that builds a failing file and matches the message works
      (Apple clang, GCC 16, clang 22), but how to handle such tests is open.

- [x] **README says `pipeline_buffer`'s atomics compile to plain loads and stores on Cortex-M,**
      which is wrong: `cursor++` is an `ldrexh`/`strexh` loop on M4 and a call to
      `__atomic_fetch_add_2` on M0+, which the toolchain does not ship. Each cursor has one writer,
      so a load and a store would do, and fix both. The size suite has no `pipeline_buffer` probe.

- [x] **Comments in `test/uart_utest.cpp` name things that no longer exist:**
      `query_next_transaction`, `remove_if`, `link_front()`, `_pending_tx`, `trnx_circular_buffer`.
      The one on `Test_Transaction_Stop_Requeue` also describes the wrong order, and the one in
      `Test_Transaction_Errors_Comprehensive` says the receiver cannot store the error.

- [x] **A global `pipeline_buffer` is initialised at run time under GCC,** because `_data` has no
      initialiser: 16 bytes of code for one buffer, `constinit` does not compile, and an entry
      pushed by an earlier static constructor is lost.

## Under analysis

- [ ] **Code built for the old assumption** that a completion cannot destroy its own operation.
      Kept: the task awaitable's reschedule, `task_holder`, `async_arena`; `event_pump` inline
      completion measured larger in every shape and dropped. Open: the owning task destroying
      the awaited operation in `set_value`.

## Tooling

- [ ] **pre-commit cannot run in the sandbox:** writing `~/.cache/pre-commit/.lock` is denied, and
      the pinned clang-format's environment has lost its Python interpreter.

- [ ] **No formatter for the CMake files.** `cmake-format` was dropped: cmakelang 0.6.13, its last
      release (2020), crashes on Python 3.15. gersemi is maintained; how much of our files it would
      reformat is not measured.

- [ ] **`stopped_as_optional` grew by 12 bytes under Arm GCC 14.2** in `5b02520`: the probe
      `algo/algo=stopped_as_optional,operands=1,uses=4,cfg=owning`, 1014 to 1026. Unchanged under
      15.3.1. Cause not looked into; `_manual_slot` on top of `_raw_slot` is a guess.
