# Agent Instructions

Follow [CODE_GUIDELINES.md](CODE_GUIDELINES.md); it applies to agents as well as humans.
The rules below are for coding agents only.

## Building and testing

After editing test files, always build first. Run tests only after a successful build:
`cmake --build --preset debug`, then `ctest --preset debug`.

Never attempt to run tests against a stale binary. A passing test against an old binary proves
nothing.

Use absolute paths in every shell command. Run a tool that must start in a directory, such as
`cmake --workflow`, in a subshell, `( cd /abs/dir && cmake --workflow --preset m4 )`: a bare
`cd` carries over into the commands that follow.

## Implementing a new feature

Follow this workflow when adding any new feature to the library. Each step requires user
confirmation before proceeding.

### Step 1 — UX & Naming

Agree on the public-facing name and usage syntax **before** writing any code.

- A feature P2300 (`std::execution`) also defines takes its name and call syntax from P2300,
  even where that means parentheses: `co_await ecor::just_stopped();`.
- For anything else, prefer global `inline` variables (like `wait_until_stopped`, `suspend`) —
  the user writes `co_await ecor::foo`, not `co_await ecor::foo{}` or `co_await ecor::foo()`.
- Propose 5–10 alternatives grouped by semantics. Include the `ecor::` prefix in examples so the
  user sees the actual call site.
- Wait for an explicit choice. Do not proceed to design until the name is confirmed.

### Step 2 — Design & Test Plan

Before writing implementation code:

1. Describe the proposed implementation approach in plain English.
2. If the implementation has meaningful alternatives (e.g. stop-callback vs check-at-suspend),
   present each option with its trade-offs and **ask the user to choose**. Consider:
   - Code size and zero-overhead guarantees (important for embedded targets).
   - Thread-safety implications.
   - Whether new public API on existing types is needed (e.g. `task_core::remove`).
3. Write out the full test plan as a numbered list. Each test must state:
   - What scenario it covers.
   - The exact sequence of `run_once()` calls and external events.
   - Which `CHECK` assertions will be made.
4. Ask the user to approve the test plan before implementation begins.

### Step 3 — Implementation in `ecor.hpp`

- Find the logical neighbourhood for the new type (e.g. near `wait_until_stopped` for
  scheduler-related awaitables).
- Add a doc comment block **above** the implementation struct that explains:
  - What the type does.
  - The stop-token behaviour (if any).
  - A `/// Usage:` line showing `co_await ecor::foo;`.
  - Any zero-overhead guarantee.
- Keep the implementation struct name prefixed with `_` (e.g. `_suspend_awaiter`); expose only the
  `inline` variable to the user.
- Build immediately after editing. Fix any errors before moving to tests.

### Step 4 — Tests in `base_utest.cpp`

Follow the test code style rules in CODE_GUIDELINES.md (receiver types and coroutines must be at
file scope, not inside `TEST_CASE`). For each test in the plan:

1. Define any required coroutine helpers as `static task<T> foo(task_ctx&, ...)` at file scope.
2. Define any required receiver types as named `struct`s at file scope (before the `TEST_CASE`).
3. Drive the event loop with explicit `ctx.core.run_once()` calls — do not use `run_until` loops for
   `suspend`-style tests where the number of steps is deterministic.
4. Every new sender, adaptor or operation state gets a test whose receiver destroys the operation
   state inside each completion it can deliver: `op_slot` with `self_destroying_recv` from
   `test/util.hpp`, and `poison_mem` as the memory resource where a coroutine frame is involved.
   A receiver may do that under P2300, so nothing may touch the operation after completing it.
5. After all new `TEST_CASE` blocks, run `cmake --build --preset debug` then `ctest --preset debug`.
   All tests must pass before marking the task done.

### Step 5 — Update the README

Add a short section (or subsection) to the main `README.md` documenting the new feature:

- Place it near related existing sections (e.g. scheduler-related awaitables go in the **Tasks**
  section).
- Include a minimal, self-contained code example showing the call site with the `ecor::` prefix.
- Describe the stop-token behaviour and any zero-overhead guarantee in prose, not just code.
- Keep it concise — a heading, 1–2 sentences, one code block, and a one-line callout for important
  caveats.

### Step 6 — Guidelines Update

After a successful feature implementation, add to this file only a pitfall that a later change
would run into and that the code it touches does not show. Design decisions, rejected
alternatives and measurements go in `doc/plans/` and the code-size skill.

## Pitfalls

- **A returned awaitable may be built in a temporary and copied into the frame** when its copy and
  move constructors and its destructor are all trivial ([class.temporary]/3). A receiver built in
  the awaitable's constructor that points at the awaitable is then left pointing at the temporary.
  The task awaitables declare a copy constructor they never define, which is not trivial, so they
  are built in place; a new awaitable whose receiver points at it needs the same.
- **`op_slot` does not see writes into a destroyed coroutine frame**, which lives on the heap.
  Test a task whose receiver destroys its operation over `poison_mem` from `test/util.hpp`,
  which keeps freed blocks filled with a marker.
- **An adaptor must not read its receiver's environment in `connect()`.** A task connects what it
  awaits before the receiver knows the task's promise, so the environment can only be read from
  `start()` on; its type is known earlier. `on` and `affine` look their scheduler up when the
  sender before them completes.

## Source comments

Write each comment for a future reader of the file as it exists now, who has never seen
this change, its discussion, the previous version, or the code that calls it. A comment
states what the code cannot show: a contract (ownership, lifetime, units, what a failed
call leaves untouched), an invariant, a hidden constraint, or a workaround. Anything else
is already in the code or is true only of this change, and it goes stale silently because
nothing fails when it does.

This applies equally to doc comments on types, fields and functions (`///`, `/** */`) and
to inline `//` comments.

Before writing a comment, ask: would I write this sentence if I were writing the file from
scratch today, with no diff in mind and without knowing who calls this code?

| Instead of | Write |
|---|---|
| `/// Alignment of the node.` above `alignment` | nothing, or what the name cannot carry: `/// Power of two.` |
| `Allocator& alloc_; // for allocation and deallocation` | nothing, or the contract: `// Must outlive this pool.` |
| `// Moved out of pool.cpp; now returns a span.` | nothing: describe what the code does, not what it did |
| `// A comma fold reads more simply but measured +18 bytes.` | nothing, or a present-tense constraint if a reader would otherwise undo it: `// Must stay a loop: the fold form exceeds the size budget.` |

Put history, measurements, rejected alternatives and lists of callers in your reply to the
user or in the commit message. Leave existing comments alone unless they are wrong or the
code they describe changed. Tool directives (`NOLINT`, `eslint-disable`, `@ts-expect-error`)
and license headers are exempt.

After each edit, `.claude/hooks/comment_check.py` lists added comments whose wording often
signals one of these problems ("now", "no longer", "used by", "rather than", "measured").
Rewrite or delete each listed comment, or keep it if it states a present-tense contract.

### In ecor

Rationale, measurements and rejected alternatives belong in `doc/plans/` and the code-size skill,
where they are maintained. A user-facing cost of a configuration option ("worth around 800 bytes
of flash") is fine in a comment: it describes the present API.
