<div align="center">

# ecor

**Embedded Coroutines & Execution**

[**Documentation**](https://koniarik.github.io/ecor/)

---

Single-header C++23 coroutine and async execution library for embedded systems

</div>

C++ has `std::execution` (P2300) for async operations, contains part of the implementation to
provide additional embedded friendly abstractions. We need something lightweight,
zero-allocation capable, and usable in resource-constrained systems.

`ecor` is a **single-header** implementation of P2300 sender/receiver model with coroutine
support, designed specifically for embedded systems. It provides zero-allocation async
primitives, custom memory management, and additional abstractions missing from the standard.

## Quick Start

```cpp

// Async task using coroutines
ecor::task<int> fetch_data(ecor::task_ctx& ctx)
{
    // Your async work here
    co_return 42;
}

// A receiver to handle task completion
struct my_receiver {
    int& result_ref;

    // Receiver concept requires this tag
    using receiver_concept = ecor::receiver_t;

    // Called when task completes successfully
    void set_value(int value) noexcept {
        result_ref = value;
    }

    // Called on error (required by receiver concept)
    template<typename E>
    void set_error(E&&) noexcept {
        // Handle error
    }

    // Called on cancellation (required by receiver concept)
    void set_stopped() noexcept {
        // Handle cancellation
    }

    // Receiver environment (required by receiver concept)
    auto get_env() const noexcept {
        return ecor::empty_env{};
    }
};

int my_main()
{
    // Set up memory for tasks
    uint8_t buffer[4096];
    ecor::circular_buffer_memory<uint16_t> mem{std::span{buffer}};
    ecor::task_ctx ctx{mem};

    // Create task - this returns a sender
    auto task_sender = fetch_data(ctx);

    // A task doesn't run until we connect and start it
    int result = 0;

    // Connect sender to receiver, creating an operation state
    auto op = std::move(task_sender).connect(my_receiver{result});

    // Start the operation - this begins execution
    op.start();

    // Run the task core until operation completes
    // The task is scheduled on the core after start()
    while (ctx.core.run_once()) { }

    // result now contains 42
    return 0;
}
```

## Tasks - Coroutine-based Async

Tasks are the **primary way** to write async code in ecor. They're coroutines that can
`co_await` other async operations.

### Basic Task

```cpp
#include <ecor/ecor.hpp>

ecor::task<void> simple_task(ecor::task_ctx& ctx)
{
    // Task automatically runs on the task_core scheduler
    co_return;
}

ecor::task<int> compute_value(ecor::task_ctx& ctx)
{
    // Do some work
    int result = 42;
    co_return result;
}
```

The value type must be `void`, a reference, or a nothrow move constructible type without `const` or
`volatile`: the task keeps the result until its coroutine has finished, and then moves it to the
receiver.

### The Context Argument

Every task coroutine **must** take a value satisfying `ecor::task_context` as its **first
argument**. `ecor::task_ctx` is the built-in type that satisfies this concept. The context
carries the scheduler (`task_core`) and the memory resource used to allocate the coroutine
frame.

For a member function or a lambda the first argument is the object, see
[Member Functions and Lambdas as Tasks](#member-functions-and-lambdas-as-tasks).

> For how to implement a custom context type, see [Custom Task Context](#custom-task-context).

### Awaiting Other Tasks

```cpp
ecor::task<int> get_sensor_value(ecor::task_ctx& ctx)
{
    // Simulate reading sensor
    co_return 100;
}

ecor::task<void> process_sensor(ecor::task_ctx& ctx)
{
    // Await another task
    int value = co_await get_sensor_value(ctx);

    // Process the value
    if (value > 50) {
        // Handle high value
    }

    co_return;
}
```

### Awaiting Senders

Tasks can await any sender (P2300 concept):

```cpp
ecor::task<void> wait_for_event(
    ecor::task_ctx& ctx,
    ecor::ll_source<ecor::unit, ecor::set_value_t(int)>& events)
{
    // Await an event from an ll_source
    int value = co_await events.schedule();

    // Continue after event received
    co_return;
}
```

Destroying the operation state of a running task destroys the task and what it awaits. The task's
receiver is not completed.

### Cooperative Scheduling — `ecor::suspend`

Use `co_await ecor::suspend;` to yield from the current task, placing it at the back of the
ready queue so other tasks get a chance to run first.

```cpp
ecor::task<void> worker_a(ecor::task_ctx& ctx)
{
    while (true) {
        toggle_led();

        // Yield: let other ready tasks run before resuming
        co_await ecor::suspend;
    }
}
```

If a stop has already been requested at the point of suspension, the task completes with
`set_stopped()` instead of resuming — no callbacks or extra allocations involved.

### Sleeping When Idle

`task_core::idle()` is true when no task is ready to run:

```cpp
void run_forever(ecor::task_ctx& ctx)
{
    while (true) {
        ctx.core.run_n(16);
        if (ctx.core.idle())
            __WFI();
    }
}
```

## Member Functions and Lambdas as Tasks

Before the body of a task runs, ecor receives the arguments of its coroutine and takes the
**first** one as the context: it allocates the coroutine frame from the context's memory resource
and schedules the task on its `task_core`. The type of that argument must satisfy
`ecor::task_context`. The arguments after it are ordinary.

C++ counts the object of a non-static member function as its first argument, before those in the
parentheses. A member function can therefore be a task's coroutine if and only if its class
satisfies `ecor::task_context`; otherwise it does not compile:

| Coroutine | First argument | Can be a task |
|---|---|---|
| Free function, `static` member function | first in the parentheses | yes |
| Non-static member function | the object | when the object's type is a context |
| Lambda | typically the lambda itself | no: it does not satisfy `ecor::task_context` |
| `static` lambda, which captures nothing | first in the parentheses | yes |

```cpp
struct tmp102 {
    ecor::task<int> read(ecor::task_ctx& ctx) { co_return 25; }  // error: a tmp102 is no context
};

// A free function: the context comes first, then the sensor.
ecor::task<int> read(ecor::task_ctx& ctx, tmp102& sensor) { co_return 25; }

struct board : ecor::task_ctx {
    using ecor::task_ctx::task_ctx;

    // Called as `b.blink(3)`: the board is the context, `times` an ordinary argument.
    ecor::task<void> blink(int times)
    {
        for (int i = 0; i < times; ++i) {
            toggle_led();
            co_await ecor::suspend;
        }
    }
};

auto blink_once = [](ecor::task_ctx& ctx) static -> ecor::task<void> {
    toggle_led();
    co_return;
};
```

### Who Provides the Memory

Suppose a logger task and a thermostat task both call `read()` of one `tmp102`. Either the sensor
is the context and holds the memory, or `read()` takes the context of its caller:

| | The sensor is the context: `sensor.read()` | The caller passes it: `sensor.read(ctx)` |
|---|---|---|
| The sensor stores | a buffer for the frames and a `task_core` | nothing |
| The frame of a call is in | the sensor's buffer | the caller's context |
| The call runs on | the sensor's `task_core` | the caller's `task_core` |

Two calls at once need two frames. The sensor's buffer was sized by the sensor's author, who does
not know how many tasks call: with room for one frame, the second call fails with
`task_error::task_allocation_failure` however much memory the application has left, and room for
more is reserved for this sensor alone. The sensor's `task_core` is one more scheduler for the main
loop to run. With the caller's context, each task pays for its own calls from the buffer that the
application sized for all of its tasks, see [Memory Management](#memory-management).

A sensor can instead be a context that only refers to the application's memory and `task_core`.
Its calls then share the application's buffer, at the cost of a reference in every such object, and
no caller can use a context of its own.

Prefer the caller's context, and keep member coroutines for a type that is the application's
[context](#custom-task-context), like `board`. ecor does the same where it calls your code:
`handle()` and `async_destroy()` receive the context.

### Member Functions That Take the Context

To use the caller's context, the coroutine takes it first and the object after it. That makes it a
free function or a `static` member, called as `tmp102::read(ctx, sensor)`.

A member can wrap it to keep the call `sensor.read(ctx)`, and a virtual function has to, since it
cannot be `static`. The wrapper is not a coroutine: it has no `co_await` or `co_return`, and returns
the task of the `static` function:

```cpp
struct temp_sensor {
    virtual ecor::task<int> read(ecor::task_ctx& ctx) = 0;
};

struct tmp102 : temp_sensor {
    int offset = 0;

    // Not a coroutine: returns the task of read_impl().
    ecor::task<int> read(ecor::task_ctx& ctx) override { return read_impl(ctx, *this); }

private:
    static ecor::task<int> read_impl(ecor::task_ctx& ctx, tmp102& self)
    {
        co_await ecor::suspend;
        co_return read_temperature_sensor() + self.offset;
    }
};

ecor::task<void> log_temperature(ecor::task_ctx& ctx, temp_sensor& sensor)
{
    int celsius = co_await sensor.read(ctx);
    process_temperature(celsius);
}
```

The wrapper has no frame, so a call allocates once. The task refers to the sensor, which must
outlive it.

## Event Sources — `ll_source`

`ll_source<T, S...>` is the core event source primitive in ecor. It maintains a doubly-linked
list of pending scheduled operations — each one is an async receiver waiting for an event.
The first template parameter `T` is a payload type embedded in each node by the caller of
`schedule(T x)` — the same side that creates the sender and attaches the receiver. This lets the
driver read per-request data from `entry->data` via `query_next()` without knowing the
receiver type. `unit` is used when there is no payload. With a reference type, `ll_source<T&>`,
the node refers to the object passed to `schedule()` instead of copying it; that object must
outlive the operation. The remaining parameters `S...` are
completion signatures (`set_value_t(...)`, `set_error_t(...)`, `set_stopped_t()`,
`get_stopped_t()`).

How entries are dispatched is up to the driver:
- **`src.query_next()`** — returns the oldest waiting entry for the driver to complete
  individually, enabling FIFO, priority, or any other policy.
- **`ecor::broadcast(src, fn)`** — calls `fn` on every waiting entry, delivering the
  event to all at once.

Each `schedule()` + `connect()` + `start()` call creates an `_ll_op` on the caller's stack
(or in a coroutine frame), linked into the source's doubly-linked list:

```mermaid
graph LR
    subgraph source["ll_source"]
        head["_ll\n(doubly-linked list)"]
    end

    head -- "front" --> op1

    subgraph op1["_ll_op  ①  (oldest)"]
        direction TB
        f1["vtable ptrs\ndata: T\nll prev/next\nreceiver: R"]
    end

    op1 <-- "prev / next" --> op2

    subgraph op2["_ll_op  ②"]
        direction TB
        f2["vtable ptrs\ndata: T\nll prev/next\nreceiver: R"]
    end

    op2 <-- "prev / next" --> op3

    subgraph op3["_ll_op  ③  (newest)"]
        direction TB
        f3["vtable ptrs\ndata: T\nll prev/next\nreceiver: R"]
    end

```

### Point-to-Point — FIFO Delivery

`src.query_next()` removes and returns the oldest waiting entry. The driver then calls
`set_value()`, `set_error()`, or `set_stopped()` on it, waking exactly that one task. If
no tasks are waiting, `query_next()` returns `nullptr` and the event is dropped.

```cpp
#include <ecor/ecor.hpp>

using job_queue = ecor::ll_source<ecor::unit, ecor::set_value_t(int)>;

ecor::task<void> worker_task(ecor::task_ctx& ctx, int worker_id, job_queue& q)
{
    while (true) {
        int job_id = co_await q.schedule();
        // Only ONE worker receives this specific job_id
    }
}

ecor::task<void> producer_task(ecor::task_ctx& ctx, job_queue& q)
{
    if (auto* e = q.query_next()) e->set_value(101); // Wakes the first waiting worker
    if (auto* e = q.query_next()) e->set_value(102); // Wakes the second waiting worker
    co_return;
}
```

### Broadcast — One-to-Many Events

`ecor::broadcast(src, fn)` calls `fn` on every entry currently waiting in `src`, delivering
the event to all subscribers at once. If no tasks are waiting, the event is dropped. Each
task must re-register with `schedule()` to receive future events.

```cpp
#include <ecor/ecor.hpp>

using button_event = ecor::ll_source<ecor::unit, ecor::set_value_t(int)>;

ecor::task<void> button_handler(ecor::task_ctx& ctx, button_event& btn)
{
    while (true) {
        int button_id = co_await btn.schedule();
        // All subscribed tasks receive this event
    }
}

ecor::task<void> led_controller(ecor::task_ctx& ctx, button_event& btn)
{
    while (true) {
        int button_id = co_await btn.schedule();
        // Update LEDs based on button
    }
}

ecor::task<void> system_task(ecor::task_ctx& ctx, button_event& btn)
{
    // Button 1 pressed — both handlers receive this
    ecor::broadcast(btn, [](auto& entry) { entry.set_value(1); });
    co_return;
}
```

### Request-Reply Protocol

The payload `T` makes `ll_source` a natural fit for request-reply protocols (UART, SPI,
I²C, …). The caller embeds per-request data in the node via `schedule(T{...})`; the driver
reads it from `entry->data` and completes the entry when the reply arrives:

```cpp
struct uart_request { uint8_t cmd; };

using uart_source = ecor::ll_source<
    uart_request,
    ecor::set_value_t(uint8_t)  // reply byte
>;

ecor::task<void> send_command(ecor::task_ctx& ctx, uart_source& uart)
{
    uint8_t reply = co_await uart.schedule(uart_request{.cmd = 0x42});
    // reply contains the byte sent back by the device
}

// Called from the main loop / ISR:
void uart_tick(uart_source& uart)
{
    auto* entry = uart.query_next();
    if (!entry) return;

    start_uart_tx(entry->data.cmd);   // use per-request data
    uint8_t resp = wait_for_uart_rx();
    entry->set_value(resp);
}
```

### Multiple Value Types

Sources can handle multiple value completion signatures:

```cpp
using sensor_events = ecor::ll_source<
    ecor::unit,
    ecor::set_value_t(int),    // Temperature reading
    ecor::set_value_t(float)   // Humidity reading
>;

ecor::task<void> sensor_monitor(ecor::task_ctx& ctx, sensor_events& events)
{
    auto sender = events.schedule();

    // Sender will complete with one of the value signatures
    // as_variant converts multiple set_value signatures into std::variant
    auto result = co_await (sender | ecor::as_variant);

    // Handle different value types
    std::visit([](auto&& val) {
        if constexpr (std::is_same_v<std::decay_t<decltype(val)>, int>) {
            // Process temperature (int)
        } else {
            // Process humidity (float)
        }
    }, result);

    co_return;
}
```

### Custom error types

Sources can also have custom error signatures:

```cpp
using error_events = ecor::ll_source<
    ecor::unit,
    ecor::set_value_t(int),
    ecor::set_error_t(std::string)  // Custom error type
>;
```

This allows you to send error events to all waiting tasks which can be useful for broadcasting
system-wide errors or status updates. However, this is not compatible with the standard
configuration of `ecor::task` which expects only `set_error_t(ecor::task_error)` — a source
with any extra error signature can't be directly awaited. Use one of the sender combinators
to handle this, e.g., `sink_err` to convert errors into optional.

### Stoppable signature

You can also add a stoppable signature to allow waiting tasks to be cancelled:

```cpp
using stoppable_events = ecor::ll_source<
    ecor::unit,
    ecor::set_value_t(int),
    ecor::set_stopped_t()  // Stoppable signature
>;
```

Adding `ecor::get_stopped_t()` to the signature list enables automatic stop-polling in
`query_next()`: consecutive stopped entries are drained from the front — each front entry
whose stop token is triggered is completed with `set_stopped()` and removed, until the front
entry is live or the queue is empty. Only entries that surface at the front are examined;
entries deeper in the list are not touched until they reach the front. Omit `get_stopped_t()`
when cancellation is handled entirely by the driver.

### Descriptor Types

A *descriptor* is a payload type that also declares its own completion signatures as a
nested `completion_signatures` type alias. Any type satisfying this shape meets the
`event_descriptor` concept and can be passed as the **sole** template argument to
`ll_source<D>` or `seq_source<K, D>`:

```cpp
struct uart_transaction {
    uint8_t cmd;

    // Completion signatures live on the payload type itself
    using completion_signatures = ecor::completion_signatures<
        ecor::set_value_t(uint8_t),   // reply byte on success
        ecor::set_error_t(uint8_t),   // hardware error code
        ecor::set_stopped_t(),        // cancellation
        ecor::get_stopped_t()         // enable stop-polling in query_next()
    >;
};

// Descriptor form — signatures inferred from uart_transaction::completion_signatures
using uart_desc = ecor::ll_source<uart_transaction>;

// Explicit-sig form — same behaviour, just written out inline
using uart_explicit = ecor::ll_source<
    uart_transaction,
    ecor::set_value_t(uint8_t),
    ecor::set_error_t(uint8_t),
    ecor::set_stopped_t(),
    ecor::get_stopped_t()
>;

// Override: if explicit S... are given, descriptor's sigs are ignored entirely
using uart_reply_only = ecor::ll_source<
    uart_transaction,
    ecor::set_value_t(uint8_t)   // only this signature; rest of descriptor's sigs discarded
>;
```

Both `uart_desc` and `uart_explicit` produce identical behaviour. The descriptor form
co-locates signatures with the payload type, reducing duplication when the same transaction
type is reused across multiple sources.

#### `get_stopped_t()` and stop-polling

`get_stopped_t()` may appear in a descriptor's `completion_signatures` to enable automatic
stop-polling. It is **never** part of the public sender `completion_signatures` exposed to
coroutines — it is stripped before the sender type is presented to `co_await`.

The behaviour is identical across both source types, with one important constraint:

| Source | `get_stopped_t()` present | Effect on `query_next()` |
|--------|---------------------------|---------------------------|
| `ll_source<D>` | yes | drains consecutive stopped **front** entries (cancel each), returns first live entry or `nullptr` if empty |
| `seq_source<K, D>` | yes | drains consecutive stopped **top** (min-key) entries (cancel each), returns first live entry or `nullptr` if empty |

> **Front-draining semantics:** `query_next()` drains stopped entries from the front/top
> in a loop — cancelling each one until a live entry is found or the source is empty. Entries
> deeper in the queue/heap are not examined until they surface at the front.

```cpp
struct timed_event {
    int event_id;
    using completion_signatures = ecor::completion_signatures<
        ecor::set_value_t(uint64_t),
        ecor::get_stopped_t()   // stop-poll active; drains stopped entries from the front/top
    >;
};

ecor::ll_source<timed_event>            ll;  // front entry checked on each query_next()
ecor::seq_source<uint64_t, timed_event> sq;  // top (min-key) entry checked on each query_next()
```

#### Stopped entries anywhere — `drain_stopped()`

`src.drain_stopped()` completes every stopped entry with `set_stopped()`, wherever it sits, and
returns how many it completed; live entries keep their place. It exists when `get_stopped_t()`
is among the source's signatures. An event-loop driver calls it after each iteration, so a
stopped timer wait completes now rather than when its key comes due:

```cpp
using timer_source = ecor::seq_source<
    uint64_t, ecor::unit,
    ecor::set_value_t(uint64_t), ecor::set_stopped_t(), ecor::get_stopped_t()>;

void loop_step(timer_source& timers, uint64_t now)
{
    while (timers.drain_stopped() != 0) { }
    while (!timers.empty() && timers.front().key <= now)
        timers.query_next_unchecked()->set_value(now);
}
```

> Every stopped entry is taken out before the first one completes, so a completion may start a new
> wait or stop another one; those are left for the next call, which is why the loop repeats until
> it gets 0. It allocates nothing and registers no stop callbacks. Each call asks every pending
> entry once whether it was stopped, so it costs time linear in the number of waits, plus for a
> `seq_source` one heap merge, amortized O(log n), per stopped entry. The due loop uses
> `query_next_unchecked()`: a completion may stop the next due entry, and `query_next()` would
> then complete it and return the following one, due or not.

### ISR Pipeline — `pipeline_buffer`

`pipeline_buffer` is a 4-cursor ring buffer for managing `ll_source` entries that cross an
ISR boundary. Once an entry is dequeued from an `ll_source` via `query_next()`, it can be
placed in a `pipeline_buffer` to track it through the stages of a hardware pipeline:
**enqueue → tx → rx → deliver**. The cursors use `std::atomic` for safe cross-context
access between the main loop and ISRs.

```cpp
struct buf_trnx {
    int request_id;
};

void buffer_example() {
    using entry_t = ecor::ll_entry<
        buf_trnx,
        ecor::set_value_t(int),
        ecor::set_error_t(uint8_t),
        ecor::set_stopped_t(),
        ecor::get_stopped_t()>;

    ecor::ll_source<
        buf_trnx,
        ecor::set_value_t(int),
        ecor::set_error_t(uint8_t),
        ecor::set_stopped_t(),
        ecor::get_stopped_t()> source;
    ecor::pipeline_buffer<entry_t*, 4> buffer;

    // Driver tick loop:
    // 1. Move pending entries into the buffer
    while (!buffer.full()) {
        auto* entry = source.query_next();
        if (!entry) break;
        buffer.push(entry);
    }

    // 2. Start TX when the hardware is idle
    if (buffer.has_tx()) {
        // Start hardware transmission for buffer.tx_front()
    }

    // 3. TX interrupt marks TX complete
    // buffer.tx_done();

    // 4. RX interrupt marks RX complete
    // buffer.rx_done();

    // 5. Deliver completions back to receivers
    while (buffer.has_deliver()) {
        auto* entry = buffer.deliver_front();
        entry->set_value(0);  // complete with reply
        buffer.pop();
    }
}
```

Once an entry is taken from the source's linked list and placed in a `pipeline_buffer`, the
buffer's four atomic cursors partition in-flight entries into pipeline stages:

```mermaid
pie title pipeline_buffer (capacity 8, 3 in-flight)
    "deliver→rx  (reply received, awaiting delivery)" : 1
    "rx→tx  (sent, awaiting reply)" : 1
    "tx→enqueue  (enqueued, ready to send)" : 1
    "free slots" : 5
```

> **ISR safety:** advance each cursor from one context only: `push()` and `pop()` from the main
> loop, `tx_done()` from the TX interrupt, `rx_done()` from the RX interrupt. The interrupts may
> then preempt each other. On ARM Cortex-M the cursors compile to loads and stores with memory
> barriers.
>
> Stop tokens are only checked while an entry is still in the `ll_source` linked list; once it is
> moved into a `pipeline_buffer`, the driver is fully responsible for completing it.

## Sequential Source - Ordered Event Processing

`seq_source` provides **ordered, keyed event processing**. Events with keys are processed in
order of the keys. The second parameter is a payload type, as in `ll_source`. A reference type as
the key or the payload, `seq_source<K&, T>` or `seq_source<K, T&>`, refers to the caller's object
instead of copying it; a referred key must keep its order while the entry is pending.

```cpp
using seq_source = ecor::seq_source<
    uint64_t,  // Key: timestamp or priority
    ecor::unit,
    ecor::set_value_t(int)  // Value: event payload
>;
```

### Timer Implementation Example

```cpp
#include <ecor/ecor.hpp>

// Timer event: the key is the wake-up time; a sleeping task needs no value
using timer_source = ecor::seq_source<
    uint64_t,  // Key: timestamp when to wake
    ecor::unit,
    ecor::set_value_t()
>;

class timer_manager {
public:
    timer_manager() = default;

    // Register a timer to fire at specific time
    auto sleep_until(uint64_t wake_time) {
        // Wait for timer event with this timestamp
        // Events are processed in key order (earliest first)
        return source.schedule(wake_time);
    }

    // Called periodically from main loop
    void tick(uint64_t current_time) {
        // Fire all timers that are due (min-key entry first)
        while (!source.empty() && source.front().key <= current_time) {
            source.query_next()->set_value();
        }
    }

private:
    timer_source source;
};

// Usage example
ecor::task<void> blink_led(ecor::task_ctx& ctx, timer_manager& timer) {
    while (true) {
        uint64_t now = get_current_time();

        // Sleep for 1000ms
        co_await timer.sleep_until(now + 1000);

        toggle_led();
    }
}

ecor::task<void> read_sensor(ecor::task_ctx& ctx, timer_manager& timer) {
    while (true) {
        uint64_t now = get_current_time();

        // Sleep for 5000ms
        co_await timer.sleep_until(now + 5000);

        read_temperature_sensor();
    }
}

// Multiple tasks can sleep simultaneously with different wake times
// The seq_source ensures they wake in the correct order
```

> **Key width:** on a 32-bit core a `uint32_t` key makes the timer about 30 bytes smaller than
> `uint64_t`, but the heap orders keys by `<`, so it fits only a tick count that cannot wrap
> while the device runs: a 1 ms counter wraps after 49.7 days.

### Priority Queue Pattern

`seq_source` can implement priority-based message delivery where messages go to the highest
priority (lowest key) waiter:

```cpp
using priority_queue = ecor::seq_source<
    uint32_t,  // Priority (lower = higher priority)
    ecor::unit,  // No per-entry payload
    ecor::set_value_t(std::string)  // Message payload
>;

ecor::task<void> high_priority_handler(
    ecor::task_ctx& ctx,
    priority_queue& queue)
{
    while (true) {
        // Register with priority 0 (highest)
        std::string msg = co_await queue.schedule(0);
        // This task gets messages first
        process_message(msg);
    }
}

ecor::task<void> low_priority_handler(
    ecor::task_ctx& ctx,
    priority_queue& queue)
{
    while (true) {
        // Register with priority 10 (lower)
        std::string msg = co_await queue.schedule(10);
        // This task only gets messages if no high-priority tasks are waiting
        process_message(msg);
    }
}

ecor::task<void> producer(ecor::task_ctx& ctx, priority_queue& queue) {
    // Send a message — it goes to the task with lowest priority key (highest priority)
    if (auto* e = queue.query_next()) e->set_value("urgent message");
    co_return;
}
```

## Requests Between Tasks — `request_source`

`request_source<T, S...>` passes data from one task to another and brings the answer back. The
sending task awaits `schedule()`, which completes with the answer. The answering task awaits
`next()`, which gives it a move-only handle of the oldest request, keeps the request for as long as
it needs, and completes it with `set_value()`, `set_error()` or `set_stopped()`, whichever the
signatures `S...` declare. `set_stopped_t()` has to be among them:

```cpp
struct chunk {
    uint8_t const* data;
    std::size_t    size;
};

using chunk_requests =
    ecor::request_source<chunk, ecor::set_value_t(bool), ecor::set_stopped_t()>;

ecor::task<void> upload(ecor::task_ctx& ctx, chunk_requests& storage)
{
    uint8_t buf[64] = {};
    for (int i = 0; i < 10; ++i) {
        // `buf` stays untouched until the answer arrives
        bool ok = co_await storage.schedule(chunk{buf, sizeof(buf)});
        if (!ok) co_return;
    }
}

ecor::task<void> store(ecor::task_ctx& ctx, chunk_requests& requests)
{
    std::size_t total = 0;                 // lives across all requests
    while (true) {
        auto req = co_await requests.next();
        co_await ecor::suspend;            // e.g. wait for the flash
        total += req.data().size;
        req.set_value(total < 4096);       // `upload` resumes; do not use `req` after this
    }
}
```

Several tasks may send, and several may answer: requests and `next()` calls are served in the order
they came. A task may hold more than one request and answer them in any order. Nothing is allocated:
a request lives in the sending task.

A handle destroyed without an answer completes its request with `set_stopped()`, so the sending task
does not wait forever when the task that holds its request is destroyed. The sending task then ends
as stopped too, unless it handles that completion. A task that ends early, stopped or with an error,
keeps the requests it holds until its operation state is destroyed.

`next()` completes with `set_stopped()` when its task is asked to stop, which is how a task that
answers in an endless loop ends. `schedule()` does not react to a stop request: only an answer
completes it, so a request that no task takes keeps its sender waiting.

> **Do not destroy a sending task while its request is held.** The handle does not notice, and
> answering or destroying it afterwards writes to freed memory. Let the sending task end first, or
> destroy the answering task before it.

## Stop Tokens - Cancellation

ecor implements `inplace_stop_token` and `inplace_stop_source` from P2300, providing
cooperative cancellation without allocation.

### Basic Cancellation

```cpp
#include <ecor/ecor.hpp>

ecor::inplace_stop_source stop_source;

ecor::task<void> long_running_task(ecor::task_ctx& ctx) {
    auto token = stop_source.get_token();

    for (int i = 0; i < 1000000; ++i) {
        // Check for cancellation
        if (token.stop_requested()) {
            // Clean up and exit
            co_return;
        }

        // Do work...
    }

    co_return;
}

// From another context (e.g., button press)
void cancel_operation() {
    stop_source.request_stop();
}
```

### Stop Callbacks

Register callbacks to be invoked when stop is requested:

```cpp
void example() {
    ecor::inplace_stop_source source;
    auto token = source.get_token();

    // Callback invoked when stop is requested
    ecor::inplace_stop_callback cb{token, []() {
        // Cleanup, close handles, cancel I/O, etc.
        cleanup_resources();
    }};

    // Later...
    source.request_stop();  // Callback executed here
}
```

### Multiple Callbacks

```cpp
void example() {
    ecor::inplace_stop_source source;

    // Multiple callbacks, all invoked on stop
    ecor::inplace_stop_callback cb1{source.get_token(), []() { close_file(); }};
    ecor::inplace_stop_callback cb2{source.get_token(), []() { disable_interrupt(); }};
    ecor::inplace_stop_callback cb3{source.get_token(), []() { flush_buffers(); }};

    source.request_stop();  // All callbacks execute
}
```

### Callback During Stop

If you register a callback after stop has been requested, it executes immediately:

```cpp
void example() {
    ecor::inplace_stop_source source;
    source.request_stop();  // Stop already requested

    // Callback executes immediately in constructor
    ecor::inplace_stop_callback cb{source.get_token(), []() {
        // This runs right now!
    }};
}
```

### Stop Token from Receiver Environment

The canonical way to obtain a stop token inside a sender or operation state is to query the
receiver's environment. This lets the stop signal propagate automatically from whoever drives
the receiver — for example, the enclosing `task` — without the sender needing to know who
created the stop source:

```cpp
struct my_receiver {
    using receiver_concept = ecor::receiver_t;
    ecor::inplace_stop_source& stop_src;

    void set_value() noexcept {}
    template<typename E> void set_error(E&&) noexcept {}
    void set_stopped() noexcept {}

    // Environment carries the stop token so senders can register callbacks
    auto get_env() const noexcept {
        return ecor::stop_token_env{ stop_src.get_token() };
    }
};

struct my_op {
    my_receiver recv;
    std::optional<ecor::inplace_stop_callback<std::function<void()>>> stop_cb;

    void start() {
        // Pull the token out of the receiver's environment
        auto token = ecor::get_stop_token(ecor::get_env(recv));

        // Register a callback: when the caller cancels, abort the operation
        stop_cb.emplace(token, [this]() { abort_hardware(); });

        begin_hardware_operation();
    }

    void abort_hardware() { /* cancel in-flight I/O */ }
    void begin_hardware_operation() { /* start I/O */ }
};
```

When writing a custom sender, query the token in `start()` after the receiver is in place.
This is the pattern used throughout ecor's own op-state types.

## Memory Management

ecor provides deterministic memory management for embedded systems through custom allocators.

### Circular Buffer Memory

Pre-allocate a buffer for all async operations:

```cpp
#include <ecor/ecor.hpp>

// Static buffer for task allocation
uint8_t task_buffer[8192];

// Create memory manager
ecor::circular_buffer_memory<uint16_t> mem{std::span{task_buffer}};

// Create task context with this memory
ecor::task_ctx ctx{mem};

// All tasks using this context allocate from the buffer
auto t1 = my_task(ctx);
auto t2 = another_task(ctx);

// No heap allocation, deterministic memory usage
```

### FIFO Buffer Memory

`ecor::fifo_buffer_memory<IndexType>` is a ring for blocks that are freed in the order they were
allocated, which is how one `async_queue` frees its nodes. It stores nothing beside the blocks,
where `circular_buffer_memory` puts a header of two indices in front of each one to free them in
any order.

```cpp
struct sensor_sample { uint64_t time_ms; int celsius; };
struct sensor_fault { uint8_t code; };

uint8_t sample_buffer[512];

// One resource for one queue.
ecor::fifo_buffer_memory<uint16_t> sample_mem{std::span{sample_buffer}};
ecor::async_queue<
    ecor::queue_default_cfg<ecor::fifo_buffer_memory<uint16_t>>,
    sensor_sample, sensor_fault> samples{sample_mem};

bool on_sample()
{
    // false while the buffer has no room for the node
    return samples.try_push(sensor_sample{get_time_ms(), read_temperature()});
}

void drain_samples()
{
    while (auto ev = samples.try_pop())
        ev.visit([](auto& v) { process_message(v); });
}
```

> **`deallocate()` takes the oldest live block only.** Anything else is undefined behaviour. A
> build with asserts stops at it through `ECOR_ASSERT`, unless every older block lies in the
> alignment padding in front of the freed one.

Only some [`async_queue`](#async-queue---heterogeneous-event-queue) setups free their nodes in that
order. The others, and anything else freed in another order, need a resource that takes blocks back
in any order, such as a `circular_buffer_memory`.

Against a `circular_buffer_memory` with the same index type, a queue over `fifo_buffer_memory` takes
less flash, and each queued element takes less of the buffer by the header that
`circular_buffer_memory` puts in front of it. A block is never split, so a request is refused when
neither the room behind the newest block nor the room in front of the oldest one holds it, and a
request of zero bytes always is. `capacity()` and `used_bytes()` read as on
`circular_buffer_memory`.

### Custom Memory Resources

Implement your own memory resource:

```cpp
struct my_memory_resource {
    void* allocate(std::size_t bytes, std::size_t align) {
        // Your allocation logic
        return custom_alloc(bytes, align);
    }

    void deallocate(void* p, std::size_t bytes, std::size_t align) {
        // Your deallocation logic
        custom_free(p, bytes, align);
    }
};

my_memory_resource my_mem;
ecor::task_memory_resource mem_resource{my_mem};
// Use mem_resource with task_ctx
```

### Checking Memory Usage

```cpp
void check_memory() {
    uint8_t buffer[4096];
    ecor::circular_buffer_memory<uint16_t> mem{std::span{buffer}};

    std::size_t capacity = mem.capacity();      // Total buffer size
    std::size_t used = mem.used_bytes();        // Currently used
    std::size_t available = capacity - used;    // Available space

    // Monitor memory usage for debugging
    if (used > capacity * 0.9) {
        // Warn: running low on memory
    }
}
```

## Sender Combinators

ecor provides P2300-style sender combinators for composing async operations.

### when_any - Race Multiple Senders

`ecor::when_any(a, b, ...)` starts every sender and completes with whichever completion comes
first: a value, an error or stopped. `a || b || ...` builds the same sender. The other senders
are then asked to stop, and the result arrives once every one of them has finished. A stop
request on the awaiting task reaches every sender, and the result is then `set_stopped()`.

```cpp
using button_events = ecor::ll_source<
    ecor::unit,
    ecor::set_value_t(int),
    ecor::set_stopped_t(),
    ecor::get_stopped_t()>;

ecor::task<void> first_press(ecor::task_ctx& ctx, button_events& left, button_events& right) {
    // The value of whichever source fires first
    int button = co_await ecor::when_any(left.schedule(), right.schedule());
    (void) button;
    co_return;
}
```

> An `ll_source` or `seq_source` entry sees the stop request only when its driver's
> `query_next()` reaches it or its driver calls `drain_stopped()`, so `when_any` completes once
> the drivers of the other sources have polled.

### when_all - Wait for Every Sender

`ecor::when_all(a, b, ...)` starts every sender and completes with all their values, in
operand order, once every one has completed with a value. The first error or stop asks the
others to stop, and once all of them have finished, the error is delivered, or `set_stopped()`;
an error wins over an earlier stop. Each sender completes with at most one kind of value.

```cpp
using sensor_reads = ecor::ll_source<
    ecor::unit, ecor::set_value_t(int), ecor::set_stopped_t(), ecor::get_stopped_t()>;

ecor::task<void> read_both(ecor::task_ctx& ctx, sensor_reads& temperature, sensor_reads& pressure) {
    auto [t, p] = co_await ecor::when_all(temperature.schedule(), pressure.schedule());
    (void) t;
    (void) p;
}
```

> A stop requested by the receiver reaches every sender. When every sender still completes with
> a value, those values are delivered, as P2300 specifies.

### as_variant - Handle Multiple Completions

If a sender has multiple `set_value` signatures, `as_variant` converts them into a single
`std::variant` - combining multiple value types into one.

```cpp
ecor::task<void> example(ecor::task_ctx& ctx) {
    ecor::ll_source<
        ecor::unit,
        ecor::set_value_t(int),
        ecor::set_value_t(float)
    > source;

    auto result = co_await (source.schedule() | ecor::as_variant);

    std::visit([](auto val) {
        if constexpr (std::is_same_v<decltype(val), int>) {
            // Handle int
        } else {
            // Handle float
        }
    }, result);
    co_return;
}
```

### sink_err - Convert Errors to Optional

For void-returning senders that might error, `sink_err` converts errors into an optional:

```cpp
ecor::task<void> example_sink(ecor::task_ctx& ctx) {
    // sink_err converts errors into std::optional<std::variant<error_types...>>
    // For void senders, the result contains the error if one occurred
    auto result = co_await (my_task(ctx) | ecor::sink_err);

    // Result is optional - CONTAINS the error if one occurred, empty if succeeded
    if (result) {
        // Operation FAILED - result contains the error variant
        std::visit([](auto&& error) {
            // Handle the error
        }, *result);
    } else {
        // Operation succeeded (no error)
    }
    co_return;
}
```

### then - Transform Values

`then` applies a callable to each `set_value` completion, passing errors and stop signals
through unchanged:

```cpp
ecor::task<void> example(ecor::task_ctx& ctx) {
    ecor::ll_source<ecor::unit, ecor::set_value_t(int)> source;

    // Double every value; errors/stopped pass through as-is
    int result = co_await (source.schedule() | ecor::then([](int v) { return v * 2; }));
    co_return;
}
```

If the callable returns `void`, the output sender emits `set_value_t()`.

### let_value, let_error, let_stopped - Continue with Another Sender

`ecor::let_value(f)` runs `f` on the value of the sender before it and continues with the
sender `f` returns; `let_error` does the same for an error and `let_stopped` for a stop. The
other completions pass through. `f` gets lvalues of copies of the arguments, which stay alive
until the returned sender has completed. Both `s | ecor::let_value(f)` and
`ecor::let_value(s, f)` work.

```cpp
struct header { int length; };

using header_reads = ecor::ll_source<ecor::unit, ecor::set_value_t(header)>;
using body_reads   = ecor::ll_source<ecor::unit, ecor::set_value_t(int)>;

ecor::task<void> read_message(ecor::task_ctx& ctx, header_reads& headers, body_reads& bodies) {
    int body = co_await (headers.schedule() | ecor::let_value([&](header& h) {
        return bodies.schedule() | ecor::then([&h](int b) { return b + h.length; });
    }));
    (void) body;
}
```

> No stop callback and no stop source: the sender before and the returned one both see the
> receiver's stop token. The two share one storage, so the operation takes the larger of them.

> When a stop was requested, the sender `let_stopped` continues with sees it as requested from
> the start. Wrap that sender in `ecor::unstoppable` if it has to run to its end.

> Copying the arguments, calling `f` and connecting the sender it returns must not throw. P2300
> turns such an exception into an `exception_ptr` error; ecor lets it escape into the code that
> completed the sender before, and the awaiting task never resumes. If the sender before is
> itself a task, the program terminates.

### unstoppable - Run to Completion Whatever Stop Is Requested

`unstoppable` hands the sender it wraps a stop token that can never be stopped, as P2300's
`unstoppable` does. A stop request of the awaiting task does not reach it, so it completes as
it would have without one; every other query of the environment passes through. Cleanup that
runs after a task's stop was requested needs it: without it, the first stoppable wait of the
cleanup completes stopped and ends the task.

```cpp
// A driver polls `closed` with query_next() or drain_stopped().
using closed_events = ecor::ll_source<
    ecor::unit, ecor::set_value_t(), ecor::set_stopped_t(), ecor::get_stopped_t()>;

ecor::task<void> release(ecor::task_ctx& ctx, closed_events& closed) {
    co_await closed.schedule();
}

ecor::task<void> serve(ecor::task_ctx& ctx, closed_events& closed) {
    co_await ecor::wait_until_stopped;
    // The release waits for its handles although this task's stop was requested
    co_await (release(ctx, closed) | ecor::unstoppable);
}
```

> It holds nothing beyond the wrapped sender and its receiver, and registers no stop callback.
> The wrapped sender can still complete stopped by itself.

### stopped_as_optional and just_stopped - Handle a Stop Inside a Task

`stopped_as_optional` turns the one value `T` of a sender into `std::optional<T>` and its stop
into an empty optional, so a task can tidy up after a stop. `co_await ecor::just_stopped()` then
ends the task stopped: it completes `set_stopped()` as soon as it starts. Errors pass through.

```cpp
using replies = ecor::ll_source<
    ecor::unit, ecor::set_value_t(int), ecor::set_stopped_t(), ecor::get_stopped_t()>;

void close_session() {}

ecor::task<void> ask(ecor::task_ctx& ctx, replies& reply) {
    std::optional<int> r = co_await (reply.schedule() | ecor::stopped_as_optional);
    close_session();
    if (!r)
        co_await ecor::just_stopped();
}
```

> `ecor::wait_until_stopped` is different: it waits for a stop request and then completes with a
> value.

### Combine Adaptors Before They Have a Sender

Adaptors also combine with `|` on their own. The result is an adaptor that can be named and used
on several senders; `s | (a | b)` has the same type as `s | a | b`. `s | a` can also be written
as `a(s)`.

```cpp
using readings = ecor::ll_source<
    ecor::unit, ecor::set_value_t(int), ecor::set_error_t(int), ecor::set_stopped_t()>;

ecor::task<void> read_two(ecor::task_ctx& ctx, readings& left, readings& right) {
    auto or_zero = ecor::let_error([](int&) { return ecor::just(0); })
                 | ecor::let_stopped([] { return ecor::just(0); });

    int l = co_await (left.schedule() | or_zero);
    int r = co_await (right.schedule() | or_zero);
    (void) l;
    (void) r;
}
```

To give your own adaptor the same syntax, derive it from P2300's `ecor::sender_adaptor_closure`
and make it callable with a sender:

```cpp
struct doubled_t : ecor::sender_adaptor_closure<doubled_t> {
    template <ecor::sender S>
    auto operator()(S s) const {
        return ecor::then(std::move(s), [](int v) { return 2 * v; });
    }
};
inline constexpr doubled_t doubled{};

using samples = ecor::ll_source<ecor::unit, ecor::set_value_t(int)>;

ecor::task<void> read_doubled(ecor::task_ctx& ctx, samples& source) {
    int v = co_await (source.schedule() | doubled);
    (void) v;
}
```

## Schedulers - Choosing Where Work Runs

A program with several `task_core`s, such as one for urgent work and one for the rest, can move
work between them. `core.sched()` is the core's scheduler, and the adaptors are those of P2300:

| Call | What it does |
|---|---|
| `schedule(sch)` | completes in its turn on `sch` |
| `starts_on(sch, s)` | starts `s` on `sch` |
| `s \| continues_on(sch)` | runs `s` in place and what follows it on `sch` |
| `on(sch, s)` | runs `s` on `sch`, then comes back to where it was started |
| `s \| on(sch, adaptor)` | runs `s` in place and `adaptor` on `sch`, then comes back to where `s` completed |
| `s \| affine` | runs `s` in place, and always completes where it was started |

```cpp
void erase_flash() {}

ecor::task<void> save(ecor::task_ctx& ctx, ecor::task_core& background) {
    // The erase runs on `background`, the task resumes on its own core
    co_await ecor::on(background.sched(), ecor::just() | ecor::then(erase_flash));
}
```

Moving to another scheduler means waiting for a turn there. If a stop is requested during that
wait, the work completes with `set_stopped()` instead of continuing. With `continues_on` and `on`,
the result of `s` may already be waiting to move, and it is then lost. `affine` ignores a stop
during that wait, so the result of `s` always arrives.

Results wait inside the operation state, so nothing is allocated. Copying or moving a result there
must not throw.

> `s | on(sch, adaptor)` needs an `s` that reports where it completes: `schedule`, `continues_on`,
> `on`, `just` or `read_env`, also with `then` after it. Tasks and event sources do not report it.

> All cores must run on one thread, and a scheduler cannot be used from an interrupt.

> A task's body always runs on the core of its own context: `starts_on(sch, task)` moves only the
> start of the task.

A sender reads the scheduler it was started on from its receiver's environment with
`ecor::get_start_scheduler`; a task reads its own with
`co_await ecor::read_env(ecor::get_start_scheduler)`.

## Custom Senders

Writing a sender from scratch requires a `sender` struct, an op-state struct, and a `connect`
method — boilerplate that grows quickly. `sender_from<T>` is an alternative: provide a payload
type `T` with a `completion_signatures` typedef and a `start(op&)` method, and the library
handles the rest.

This is the natural way to integrate external event sources (hardware peripherals, OS APIs,
third-party callbacks) into the sender/receiver model.

```cpp
struct async_c_ctx { /*...*/ };

// Returns a negative error code when it fails to start, and then never calls `callback`.
int some_async_c_api(
    struct async_c_ctx* ctx,
    void (*callback)(int result, void* user_data),
    void* user_data){
        /*...*/
        return 42;
    }

struct some_async_payload {
    using completion_signatures =
        ecor::completion_signatures< ecor::set_value_t(), ecor::set_error_t(int) >;

    async_c_ctx* c_ctx;

    void start(auto& op) {
        // &op is stable until set_value/set_error is called.
        int res = some_async_c_api(c_ctx, [](int result, void* user_data) {
            using op_t = std::remove_reference_t<decltype(op)>;
            auto& op = *static_cast<op_t*>(user_data);
            if (result >= 0)
                op.receiver.set_value();
            else
                op.receiver.set_error(result);
        }, &op);
        if (res < 0)
            op.receiver.set_error(res);  // immediate error
    }
};

using some_async_sender = ecor::sender_from<some_async_payload>;

// `some_async_payload` wraps a C callback API: `start()` registers the callback and passes
// `&op` as user data so the callback can signal the receiver when the operation completes.
// The alias `some_async_sender` gives the type a stable name for use at call sites.
// `sink_err` converts the `set_error_t(int)` completion into an optional so the task
// doesn't need a custom error configuration.
ecor::task<void> use_async_api(ecor::task_ctx& ctx, async_c_ctx& c_ctx) {
    co_await (some_async_sender{ { .c_ctx = &c_ctx } } | ecor::sink_err);
}
```

### Helpers for hand-written senders

`ecor::set_value_signature<T>` is `set_value_t(T)`, or `set_value_t()` when `T` is `void`, for
a sender whose value comes from a type parameter.

```cpp
template <typename T>
struct forwarded_value {
    using completion_signatures =
        ecor::completion_signatures<ecor::set_value_signature<T>, ecor::set_stopped_t()>;
};
```


## Task Holder - Automatic Restart

`task_holder` owns a `task<void, CFG>` and restarts it automatically every time it completes,
providing a simple "never-stop service" abstraction with cooperative cancellation.

```cpp
ecor::ll_source<ecor::unit, ecor::set_value_t()> some_event;

ecor::task<void> my_service(ecor::task_ctx& ctx)
{
    // Do one unit of work, then return — task_holder will restart us
    co_await some_event.schedule();
    co_return;
}

void run()
{
    static uint8_t buffer[4096];
    ecor::circular_buffer_memory<uint16_t> mem{std::span{buffer}};
    ecor::task_ctx ctx{mem};

    // CTAD deduces template parameters from ctx and the lambda
    ecor::task_holder holder{ ctx, [](ecor::task_ctx& c) {
        return my_service(c);
    }};

    holder.start();   // schedules first run on the next task_core tick

    // ... event loop ...
    while (ctx.core.run_once()) { }
}
```

### Restart policy

- Restarts on **any completion** (`set_value`, `set_error`, or `set_stopped` from the inner task).
- Exits the loop only when `stop()` has been called **and** the next completion arrives —
  regardless of which signal that is.
- Exceptions thrown inside the task are converted to
  `set_error(task_error::task_unhandled_exception)` and also trigger a restart.

### Stopping

`stop()` signals the holder to exit after the current task completes. It returns a sender that
fires once the loop has exited, also when it is started after that — safe to `co_await` from
several tasks:

```cpp
ecor::ll_source<ecor::unit, ecor::set_value_t()> shutdown_src;

ecor::task<void> watchdog(ecor::task_ctx& ctx, ecor::_task_holder_base<>& holder)
{
    co_await shutdown_src.schedule();

    // Signal stop and wait for the loop to exit cleanly
    co_await holder.stop();
}
```

## Task Customization

### Custom Task Context

The `ecor::task_context` concept requires a type to answer two CPO queries:

| CPO | Returns | Purpose |
|-----|---------|---------|
| `ecor::get_task_core(ctx)` | `ecor::task_core&` | Scheduler that drives task execution |
| `ecor::get_memory_resource(ctx)` | `ecor::task_memory_resource&` | Allocator for coroutine frames |

Implement both as `query()` members to satisfy the concept. This lets you embed additional
application state in the context and pass it to all tasks without extra arguments:

```cpp
struct my_mem_type {
    void* allocate(std::size_t bytes, std::size_t align) { return ::operator new(bytes, std::align_val_t(align)); }
    void  deallocate(void* p, std::size_t, std::size_t align) { ::operator delete(p, std::align_val_t(align)); }
};

struct my_ctx_type {
    ecor::task_core core;
    ecor::task_memory_resource alloc;

    uint32_t device_id = 0;  // extra state accessible to every task

    my_ctx_type(my_mem_type& mem) : alloc(mem) {}

    ecor::task_core&            query(ecor::get_task_core_t)       noexcept { return core; }
    ecor::task_memory_resource& query(ecor::get_memory_resource_t) noexcept { return alloc; }
};

ecor::task<void> my_task(my_ctx_type& ctx)
{
    uint32_t id = ctx.device_id;
    co_return;
}
```

> The context is passed by reference and must outlive all tasks that hold a reference to it.

### Custom Error Signatures

By default, `task<T>` only signals `set_error_t(ecor::task_error)`. To allow a task to
propagate additional error types, provide a `task_config` with a full `error_signatures`
list that includes `set_error_t(ecor::task_error)` (or any type implicitly constructible
from it):

```cpp
struct my_error {};
using my_ctx_type = ecor::task_ctx;

struct my_cfg {
    using error_signatures = ecor::completion_signatures<
        ecor::set_error_t(my_error),
        ecor::set_error_t(ecor::task_error)>;
    using trace_type = ecor::task_default_trace;

    static ecor::task_error convert_error(ecor::task_error err) noexcept { return err; }
};

ecor::task<void, my_cfg> cfg_service(my_ctx_type& ctx) { co_return; }

void run_with_custom_cfg(my_ctx_type& ctx) {
    // Use a function pointer as the factory type to avoid decltype
    using factory_t = ecor::task<void, my_cfg>(*)(my_ctx_type&);
    ecor::task_holder<my_cfg, my_ctx_type, factory_t> holder{ ctx, cfg_service };
}
```

### Smaller coroutine code — `promise_owns_operations`

A configuration that sets `promise_owns_operations` lets the task's promise own the operation
state of each `co_await`, and build the task's entry on the scheduler's ready list only when the
task starts. The awaitable then needs no destructor, and the promise needs one only for the
task's value, so every `co_await` and every coroutine compile to less code, for three more pointers
of RAM per coroutine frame.

```cpp
struct small_cfg : ecor::task_default_cfg {
    static constexpr bool promise_owns_operations = true;
};

ecor::ll_source<ecor::unit, ecor::set_value_t()> tick;

ecor::task<void, small_cfg> blink(ecor::task_ctx& ctx)
{
    while (true)
        co_await tick.schedule();
}
```

The promise destroys the operation state when the coroutine resumes, just before the `co_await`
returns. A task destroyed while suspended destroys the pending operation state first, before the
coroutine's locals, as it does without the option.

> `task_holder`'s deduction guide assumes `task_default_cfg`: spell out a holder of such tasks,
> as in `ecor::task_holder<small_cfg, ecor::task_ctx, factory_t>`.

### Sharing await code across task types — `shared_await_suspend`

Every `co_await` in a task calls the awaitable's suspend step, which is compiled once per
awaitable and task type. With `shared_await_suspend` set, the step is one out-of-line function per
awaitable type, shared by every task type of the configuration. That pays when many task types
await the same things: on a generated program of 1000 coroutines with `promise_owns_operations`,
3% less flash without LTO and 0.9% less with it. An awaitable type awaited in one place only
costs a few bytes more, since its step is no longer inlined there.

```cpp
struct shared_cfg : ecor::task_default_cfg {
    static constexpr bool promise_owns_operations = true;
    static constexpr bool shared_await_suspend    = true;
};

ecor::ll_source<ecor::unit, ecor::set_value_t(int)> readings;

ecor::task<int, shared_cfg> next_reading(ecor::task_ctx& ctx)
{
    co_return co_await readings.schedule();
}
```

## Async Arena - Managed Async Lifetimes

`async_arena` provides reference-counted smart pointers (`async_ptr`) with
**asynchronous destruction**. When the last pointer to an object is dropped, the arena runs
a user-defined async destroy protocol before calling `~T()` and freeing memory — all driven
through the same `task_core` scheduler.

### Basic Usage

```cpp
// 1. Define a type with an async_destroy free function
struct my_device {
    int id;
    ecor::ll_source<ecor::unit, ecor::set_value_t()>& shutdown_source;

};

auto async_destroy(ecor::task_ctx& ctx, my_device& dev) {
    // Return a sender: flush buffers, release hardware, etc.
    return dev.shutdown_source.schedule();
}

// 2. Create an arena and make objects
struct my_mem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

void arena_example() {
    my_mem mem;
    ecor::task_ctx ctx{mem};

    ecor::ll_source<ecor::unit, ecor::set_value_t()> shutdown_src;
    ecor::async_arena<ecor::task_ctx, my_mem> arena(ctx, mem);

    auto ptr = arena.make<my_device>(42, shutdown_src);
    // ptr is an async_ptr with refcount 1

    auto copy = ptr;  // refcount → 2
    ptr.reset();      // refcount → 1, object still alive
    copy.reset();     // refcount → 0 → async destroy enqueued
}
```

When the last `async_ptr` is dropped, the arena:
1. Enqueues the object for destruction,
2. Calls `ecor::async_destroy(ctx, obj)` which must return a sender,
3. Connects and starts that sender,
4. On the first `run_once()` tick after it completes with `set_value()`, calls `~T()` and frees the
   control block memory. After any other completion it repeats steps 2 and 3.

### The `async_destroy` CPO

Provide either a member function or an ADL free function. The member wins where a type has both:

```cpp
// Member:
struct widget {
    ecor::ll_source<ecor::unit, ecor::set_value_t()> src;
    auto async_destroy(ecor::task_ctx& ctx) { return src.schedule(); }
};

// ADL free function:
struct driver {};
ecor::ll_source<ecor::unit, ecor::set_value_t()> driver_src;
auto async_destroy(ecor::task_ctx& ctx, driver& d) { return driver_src.schedule(); }
```

Both can return any sender. The free function can be a task's coroutine; a member returns the task
of one, see [Member Functions That Take the Context](#member-functions-that-take-the-context).

### Graceful Shutdown

`async_destroy()` on the arena signals that no new objects will be created and returns a
sender that completes when all pending destructions have finished:

```cpp
struct arena_obj {
    ecor::ll_source<ecor::unit, ecor::set_value_t()> src;
    auto async_destroy(ecor::task_ctx& ctx) { return src.schedule(); }
};

struct arena_mem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

ecor::task<void> shutdown(ecor::task_ctx& ctx, ecor::async_arena<ecor::task_ctx, arena_mem>& arena)
{
    co_await arena.async_destroy();
    // All managed objects have been async-destroyed and freed
}
```

> **Precondition:** The `async_destroy()` sender must complete before the arena object is destroyed.

### Key Properties

- **Single-threaded, not interrupt-safe** — all pointer operations and `run_once()` must
  happen on the same thread.
- **Single allocation per object** — control block and `T` are allocated together
  (make_shared style), from the memory resource given to the arena.
- **Cleanup uses the memory of the context** — the destroy sender's operation state and the frames
  of a cleanup task come from the memory resource of the context given to the arena. Objects are
  cleaned up one at a time, so that memory needs room for one cleanup.
- **A cleanup is repeated until it succeeds** — an object is destroyed only after its destroy sender
  completed with `set_value()`. When it completes with an error, is stopped, or gets no memory, the
  arena calls `async_destroy()` again in the next scheduler round. `async_destroy()` must therefore
  cope with an object that is already partly cleaned up. Until the cleanup succeeds, the objects
  behind it wait and the arena's own `async_destroy()` does not complete. If each try fails at once,
  `run_once()` keeps returning `true`, so a main loop that sleeps when there is no work stays awake.
- **Two-phase cleanup** — the object is destroyed, and the destroy sender's operation state
  freed, on a separate `run_once()` tick after that sender completes. `T` may own the source
  that completes its destroy sender, as `widget` above does, so `~T()` must not run inside that
  completion.
- **Frees objects in the order their last pointers go** — a `fifo_buffer_memory` serves where that
  is the order they were made in, a `circular_buffer_memory` in any case.

## Async Queue - Heterogeneous Event Queue

`ecor::async_queue<CFG, Ts...>` holds values of any of the types `Ts...` in a single FIFO
order. Nodes are allocated from a memory resource rather than from a fixed-size array, so the
depth of the queue is bounded by that resource and elements of very different sizes each cost
only what they need.

```cpp
struct queue_mem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct temp_reading { int celsius; };
struct button_press { int id; };

void basic_queue()
{
    queue_mem mem;
    ecor::async_queue<ecor::queue_default_cfg<queue_mem>, temp_reading, button_press> q{mem};

    // try_push() reports whether the value was accepted.
    if (!q.try_push(temp_reading{25}))
        return;
    if (!q.try_push(button_press{3}))
        return;

    // try_pop() hands back a value owning its payload; the queue node is
    // released before it is returned, so it pins no memory.
    while (auto ev = q.try_pop())
        ev.visit([](auto& v) { process_message(v); });
}
```

A queue frees its nodes oldest first when it is the only user of its memory resource and is drained
by `try_pop()`, by `pop()` or `pop_value()`, or by exactly one `event_pump`, which takes the next
event only once its handler has finished with the one before. A
[`fifo_buffer_memory`](#fifo-buffer-memory) serves such a queue, and a `circular_buffer_memory`
reclaims it without fragmenting. It frees them out of order when two consumers hold nodes at once:
several pumps on the queue, a pump beside `pop()` or `try_pop()`, or a `pop()` receiver that takes
another element inside `set_value()`. Such a queue needs a `circular_buffer_memory`, where the space
of a node freed between two held ones is reused only once every older node, or every newer one, has
been freed.

### Sizing the Buffer

`node_size<T>` is the number of bytes one `T` takes in the buffer. Add up the elements that have to
fit, and `max_node_size` on top, since an element never wraps around the end of the buffer:

```cpp
struct tick { uint32_t ms; };
struct packet { uint8_t data[12]; };

using ring = ecor::circular_buffer_memory<uint16_t>;
using radio_queue = ecor::async_queue<ecor::queue_default_cfg<ring>, tick, packet>;

// 4 ticks and 2 packets.
uint8_t radio_buffer[4 * radio_queue::node_size<tick> + 2 * radio_queue::node_size<packet> +
                     radio_queue::max_node_size];
ring        radio_mem{radio_buffer};
radio_queue radio_events{radio_mem};
```

Count an element that is still being handled, too. The sum holds when the queue has the ring to
itself and one consumer drains it. A memory resource of your own needs a
`static constexpr std::size_t block_overhead`, the bytes it puts in front of each block.

### Configuration

The first template parameter is a compile-time configuration satisfying `ecor::queue_config`.
`ecor::queue_default_cfg<Mem>` names the memory resource and turns every optional facility
**off** — the default queue is the smallest one that compiles. Derive from it to opt in:

| member | meaning | default |
|---|---|---|
| `mem_type` | memory resource nodes are allocated from | — |
| `pop_api` | how much of `pop()` and `pop_value()` exists | `async_queue_api::try_only` |
| `push_api` | how much of `push()` exists | `async_queue_api::try_only` |
| `is_closeable` | the queue supports `close()` and `closed()` | `false` |
| `trivially_copyable_only` | element types must be trivially copyable, checked at compile time | `true` |
| `derived_elements` | a type derived from an element type may be pushed, and is delivered as that type | `false` |
| `push_and_wait_signatures` | completion signatures of `push_and_wait()`; empty removes it | `ecor::completion_signatures<>` |

Each direction is set independently. The levels are cumulative — `cancellable` provides
everything `parking` does:

| `async_queue_api` | what that direction provides |
|---|---|
| `try_only` | only `try_push()` / `try_pop()` |
| `parking` | the sender as well; a waiter parks until it can proceed |
| `cancellable` | the sender, and a parked waiter honours its receiver's stop token |

```cpp
struct sensor_mem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct sensor_cfg : ecor::queue_default_cfg<sensor_mem> {
    // Consumers in this system are cancelled; nothing else is needed.
    static constexpr ecor::async_queue_api pop_api = ecor::async_queue_api::cancellable;
};

using sensor_queue = ecor::async_queue<sensor_cfg, int>;
```

At `cancellable` a parked waiter reacts to the stop token in its receiver's environment; below
that no `inplace_stop_callback` is instantiated even for receivers that carry one.
`is_closeable` governs the shutdown protocol, and is independent of both: with it off `close()`
and `closed()` do not exist, and a parked waiter can only be resolved by delivery or by its own
stop token. It stays separate because a pump parks as a consumer without using `pop()` at all,
and `close()` is what releases it.

The two are separate concerns — cancellation completes a receiver from its stop callback,
whereas `close()` completes parked waiters through its own path — which is why it stays a
separate flag rather than another level of the enum.


#### Flash cost of each combination

The size suite in `test/size` measures every combination, its scaling over element types and
queues, and the cost of stop tokens in the receivers; `python3 test/size/size.py --family queue`
prints the table for the toolchain at hand. Raising a direction to `cancellable` buys nothing
if the receivers on that side have no stop token, since the machinery stays omitted for them
either way — and an `event_pump` consumer needs none of this, since it parks on the queue
directly rather than through `pop()`.

### Awaiting items

`pop()` and `pop_value()` are opt-in through `pop_api`. Each returns a sender that parks the
consumer while the queue is empty, completing with one `set_value` per element type, so a
receiver dispatches by overload without materialising a variant.

`pop_value()` completes with `set_value_t(T)`: the receiver owns the event, moved out of the
queue, which is what a coroutine needs. A task awaits it directly on a single-type queue, and
through `ecor::as_variant` on a multi-type one, since a task awaits one `set_value` signature.

On a multi-type queue, `pop() | ecor::then(f)` is the smaller task consumer: `f` handles each
element by reference, in its node, without a variant, and the task awaits what `f` returns. When
the task is parked, `f` runs inside the producer's `try_push()` or `push()`, so keep it short.

```cpp
struct qmem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct qcfg : ecor::queue_default_cfg<qmem> {
    static constexpr ecor::async_queue_api pop_api = ecor::async_queue_api::parking;
};

ecor::task<void> consume(ecor::task_ctx& ctx, ecor::async_queue<qcfg, int, char>& q)
{
    for (;;) {
        auto ev = co_await (q.pop_value() | ecor::as_variant);   // std::variant<int, char>
        std::visit([](auto v) { process_message(v); }, ev);
    }
}

ecor::task<void> consume_ints(ecor::task_ctx& ctx, ecor::async_queue<qcfg, int>& q)
{
    for (;;)
        process_message(co_await q.pop_value());
}

ecor::task<void> consume_in_place(ecor::task_ctx& ctx, ecor::async_queue<qcfg, int, char>& q)
{
    for (;;)
        co_await (q.pop() | ecor::then([](auto& v) { process_message(v); }));
}
```

`pop()` completes with `set_value_t(T&)` instead, and the reference is **borrowed**: it refers to
the event where it sits in the queue node, and that node is released the moment `set_value`
returns. A receiver that handles the event in place never moves it; one that wants to keep it
must take it during the call.

Several consumers may be parked at once; each item goes to the longest-waiting one, so a set
of identical consumers shares the work.

### Backpressure

`try_push()` never waits and returns `false` when the queue is closed or the memory resource
has no room. `push()` returns a sender that parks the producer instead, completing once the
value has been accepted:

```cpp
struct pmem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct pcfg : ecor::queue_default_cfg<pmem> {
    static constexpr ecor::async_queue_api push_api = ecor::async_queue_api::parking;
};

ecor::task<void> produce(ecor::task_ctx& ctx, ecor::async_queue<pcfg, int>& q)
{
    for (int i = 0; i < 10; ++i)
        co_await q.push(i);      // waits here while the resource is full
}
```

> **Deadlock hazard:** a consumer must not `co_await push()` on the queue it is draining. It is
> the only thing that can free room, so it would wait on itself. Use `try_push()` there.

### Waiting for Processing — `push_and_wait`

`push_and_wait()` queues an element and completes once a consumer has *processed* it, not
merely accepted it. The consumer receives the caller's object, and whatever a pump's handler
writes into it is visible after the `co_await`. A call keeps its place in the FIFO among pushed
items.

The operation is opt-in through `push_and_wait_signatures`, a `completion_signatures` set that
defines the whole mechanism. Exactly one `set_value_t` row, with at most one argument, is the
reply. `set_error_t` rows let a failing handler report. `set_stopped_t()` lets a queued call be
cancelled through its receiver's stop token and lets `close()` reject calls started after it, so
a closeable queue requires that row. The default, an empty set, means the operation does not
exist and the queue carries nothing of it.

```cpp
struct bus_mem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct read_reg { uint8_t addr; uint16_t value; };

struct bus_cfg : ecor::queue_default_cfg<bus_mem> {
    using push_and_wait_signatures = ecor::completion_signatures<
        ecor::set_value_t(uint16_t),             // the reply
        ecor::set_error_t(ecor::task_error),     // a task handler can fail
        ecor::set_stopped_t()>;                  // and can be stopped
};
using bus_queue = ecor::async_queue<bus_cfg, read_reg>;

struct bus_driver { };

// Runs in the pump below; its completion becomes the caller's.
ecor::task<uint16_t> handle(ecor::task_ctx& ctx, bus_driver& d, read_reg& r)
{
    r.value = 0x1234;        // written into the caller's object
    co_return r.value;
}

// The pump's sender type carries the reply, so every handler on this queue returns one.
using bus_pump = ecor::event_pump<
    ecor::pump_default_cfg<ecor::task_ctx, ecor::task<uint16_t>>, bus_queue, bus_driver>;

ecor::task<void> read_status(ecor::task_ctx& ctx, bus_queue& q)
{
    read_reg r{ .addr = 0x10 };
    uint16_t v = co_await q.push_and_wait(r);   // resumes once the handler has finished
    process_message(v);
    process_message(r.value);
}

void run_bus(ecor::task_ctx& ctx, bus_queue& q, bus_driver& d)
{
    bus_pump p{ctx, q, d};
    p.start();
    while (ctx.core.run_once()) { }
}
```

The consumer that takes a call completes it:

- An `event_pump` completes it when its handler's sender completes, with that completion. Every
  completion of the handler's sender must have a signature in the set, so a handler returning
  `ecor::task<void>` needs `set_error_t(ecor::task_error)` and `set_stopped_t()` next to
  `set_value_t()`. A completion without one is a compile error.
- A `pop()` or `pop_value()` receiver completes it when its `set_value` returns. `pop()` lends it
  the caller's object, and `pop_value()` moves out of that object into the receiver, so a task
  awaiting `pop_value()` holds its own event and the call completes before the task looks at it.
- `try_pop()` completes it as soon as it takes the element, moving from the caller's object when
  the type is not trivially copyable.

`pop()`, `pop_value()` and `try_pop()` can only complete a call with `set_value()`, so a queue
whose set replies with a value has none of them: its calls are answered by pump handlers.

> **Lifetime:** `push_and_wait()` takes a reference to an object of one of the queue's element
> types; a temporary is rejected at compile time. The object must outlive the operation, which a
> coroutine's local does by itself. Code that connects and starts the sender by hand keeps the
> element alive until completion, and must not destroy the operation state while a consumer
> holds the call.

> **Deadlock hazard:** a handler must not `co_await push_and_wait()` on the queue it drains: its
> pump cannot take the call until that handler has finished.

A stop requested while the call is still queued removes it from the queue and completes it
stopped. Once a consumer has taken the call it completes with that consumer's outcome; the
awaiting task still sees the stop request at its next suspension point.

A call never allocates from the memory resource and never fails for lack of room: it is the
producer's own operation state, and the element stays in the caller's storage. The code behind it
is shared across element types and awaiting tasks, so it adds a few bytes per type and per queue.
A queue whose set is empty carries none of it.

### Shutdown

`close()` stops accepting new values and returns a sender that completes once the queue has
drained. Parked producers are stopped immediately, items and calls already accepted are still
delivered, and parked consumers are stopped once nothing is left. An item or call counts as
delivered once a consumer has taken it, so `close()` can complete while a pump is still handling
one: the call completes after `close()` does, and the item's node returns to the memory resource
when its handler finishes. Destroy the queue, or destroy or reuse its memory resource, only once
the pumps are idle:

```cpp
struct cmem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct ccfg : ecor::queue_default_cfg<cmem> {
    static constexpr bool is_closeable = true;   // close() is opt-in
};

ecor::task<void> shutdown_queue(ecor::task_ctx& ctx, ecor::async_queue<ccfg, int>& q)
{
    co_await q.close();
    // everything queued has been handed to a consumer; parked waiters have completed,
    // and a pump may still hold the item it is handling
}
```

### Derived element types — `derived_elements`

With `derived_elements` set, a queue of `command` accepts any type derived from it: the node holds
the whole object, consumers receive it as `command&`, and its own destructor runs when it leaves,
so `command` may be abstract and needs no virtual destructor.

```cpp
struct cmd_mem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct cmd_cfg : ecor::queue_default_cfg<cmd_mem> {
    static constexpr bool trivially_copyable_only = false;
    static constexpr bool derived_elements        = true;
};

struct command {
    virtual int run() = 0;
};

struct blink : command {
    int times;
    explicit blink(int t) : times(t) {}
    int run() override { return times; }
};

using command_queue = ecor::async_queue<cmd_cfg, command>;

struct runner { };

ecor::task<void> handle(ecor::task_ctx& ctx, runner& r, command& c)
{
    c.run();
    co_return;
}

bool submit(command_queue& q)
{
    return q.try_push(blink{3});
}

using command_pump = ecor::event_pump<
    ecor::pump_default_cfg<ecor::task_ctx, ecor::task<void>>,
    command_queue,
    runner>;

void run_commands(ecor::task_ctx& ctx, command_queue& q)
{
    command_pump p{ctx, q, runner{}};
    p.start();
    while (ctx.core.run_once()) { }
}
```

Such a queue has no `pop_value()` or `try_pop()`, which would slice the object, so a task consumes
it through an `event_pump` or `pop() | ecor::then`. No element type may derive from another, and a
pushed type must derive from exactly one of them, which it is delivered as. That element type must
lie at the start of the pushed type, as with single inheritance from a polymorphic base, or the push
does not compile. A `pop()` receiver that takes the element type by value, and
`pop() | ecor::as_variant`, still copy only its base part; take the element by reference.

### Wrapping the queue — `push_bundle`

`try_push()` is a template over the element type, so a wrapper that forwards to it — one that
takes a mutex around each push, say — has to be a template too, and its body is then expanded
for every element type at every call site. `push_bundle` erases an element to what the queue
needs, its node descriptor and its address, and converts implicitly from an rvalue of any
element type. A wrapper taking a `push_bundle const&` is a plain function that exists once,
while its callers still pass elements directly:

```cpp
struct wmem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct temperature { int16_t centi_celsius; };
struct button { uint8_t id; };

using event_queue = ecor::async_queue<ecor::queue_default_cfg<wmem>, temperature, button>;

struct guarded_queue {
    event_queue& q;

    // Not a template: every call site below reaches this one function.
    bool push(event_queue::push_bundle const& b) {
        lock();
        bool ok = q.try_push(b);
        unlock();
        return ok;
    }

    void lock() {}      // e.g. an RTOS mutex
    void unlock() {}
};

void report(guarded_queue& g) {
    g.push(temperature{2150});   // converts to event_queue::push_bundle
    g.push(button{3});
}
```

The element is moved into the queue once the push succeeds, so only an rvalue converts: pass an
lvalue with `std::move` or as a copy. A bundle refers to its element, so use it within the
expression that created it.

### Key Properties

- **Single-threaded, not interrupt-safe** — completing a parked waiter runs receiver code
  inside `push()`, so pushing from an ISR is not supported.
- **Waiters cost nothing** — parked producers and consumers live in their own operation
  states; only queued items, and the item each `event_pump` is handling, consume the memory
  resource.
- **Eager cancellation** — a parked waiter whose receiver carries a live stop token unlinks
  and completes with `set_stopped()` as soon as stop is requested. Receivers without a stop
  token pay nothing for this.
- **Element types must be pairwise distinct** and nothrow move constructible, and by default
  trivially copyable: such elements are pushed byte-wise by code shared by every element type.
  Set `trivially_copyable_only = false` in the configuration to queue types such as
  `std::string`, which each get typed code of their own.
- **One core per memory resource** — the list, waiter and shutdown machinery is templated only
  on `Mem`, so queues differing only in their element types share one instantiation of it.
  Using `ecor::task_memory_resource` as `Mem` collapses every queue in the program onto one.

## Event Pump - Draining a Queue Through a Handler

`ecor::event_pump<CFG, Queue, Handler>` parks a consumer on an `async_queue` and runs a
user-supplied handler over each event in turn.

Exactly one handler runs at a time: the sender it returns must complete before the next event
is taken. The pump keeps its own copy of the handler; with a reference type,
`event_pump<CFG, Queue, Driver&>`, it refers to an object you own, which must outlive it.

```cpp
struct pump_mem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct temp_reading { int celsius; };
struct button_press { int id; };

using pump_queue =
    ecor::async_queue<ecor::queue_default_cfg<pump_mem>, temp_reading, button_press>;

struct sensor_handler { };

// One overload per event type, all returning the same sender type.
ecor::task<void> handle(ecor::task_ctx& ctx, sensor_handler& h, temp_reading& ev)
{
    process_temperature(ev.celsius);
    co_return;
}

ecor::task<void> handle(ecor::task_ctx& ctx, sensor_handler& h, button_press& ev)
{
    toggle_led();
    co_return;
}

using sensor_pump = ecor::event_pump<
    ecor::pump_default_cfg<ecor::task_ctx, ecor::task<void>>,
    pump_queue,
    sensor_handler>;

void run_forever(ecor::task_ctx& ctx, pump_queue& q, sensor_handler& h)
{
    sensor_pump p{ctx, q, h};
    p.start();
    while (ctx.core.run_once()) { }
}
```

### Writing a handler

`handle()` is a free function next to the handler, found by ADL, or a member of the handler. The
member wins where a handler has both:

```cpp
struct led_handler { int blinks = 0; };

ecor::task<void> handle(ecor::task_ctx& ctx, led_handler& h, int& ev)
{
    for (; h.blinks < ev; ++h.blinks) {
        toggle_led();
        co_await ecor::suspend;
    }
}
```

Every overload must return the **same** sender type, the one named by the configuration's
`sender_type`. That is what lets the pump hold a single operation state whatever the event was.

For its task to take the context the pump passes, a member `handle()` returns the task of a
`static` or free coroutine; see
[Member Functions That Take the Context](#member-functions-that-take-the-context):

```cpp
struct led_handler
{
    // Not a coroutine itself — it returns one.
    ecor::task<void> handle(ecor::task_ctx& ctx, int& ev) { return blink(ctx, ev); }

    static ecor::task<void> blink(ecor::task_ctx& ctx, int times)
    {
        for (int i = 0; i < times; ++i) {
            toggle_led();
            co_await ecor::suspend;
        }
    }
};
```

A handler may also have the hooks `on_error` and `on_stopped`, which the pump calls when a
handler's sender fails or is cancelled, before it carries on with the next event. Without them,
the failure of a pushed event is ignored; a call's failure always reaches its caller.

They are free functions or members, too, and can take the event, for all event types or for some.
The pump prefers a hook that takes the event, and then a member over a free function. Declare the
free ones together with the handler, since the pump can miss one declared later:

```cpp
struct outgoing { uint8_t id; };
struct sender_handler { int failed = 0; };

void on_error(sender_handler& h, ecor::task_error err, outgoing& msg) { ++h.failed; }
void on_error(sender_handler& h, ecor::task_error err) { }  // any other event
void on_stopped(sender_handler& h) { }

struct member_handler
{
    void on_error(ecor::task_error err, outgoing& msg);
    void on_error(ecor::task_error err);
    void on_stopped();
};
```

`msg` is the object `handle()` got, so the handler may have moved from it. The event is released,
and a `push_and_wait()` caller gets its answer, only after the hook.

### Finishing

A pump must not be destroyed while its handler runs. `finish()` makes it take no more events, for
good, and `idle()` tells when the running handler has ended:

```cpp
void shut_down(ecor::task_ctx& ctx, auto& pump)
{
    pump.finish();
    while (!pump.idle())
        ctx.core.run_once();
}
```

### Stopping

`stop()` is opt-in, like the queue's flags, and is the most expensive one in the library:

```cpp
struct stop_mem {
    void* allocate(std::size_t bytes, std::size_t align) {
        return ::operator new(bytes, std::align_val_t(align));
    }
    void deallocate(void* p, std::size_t, std::size_t align) {
        ::operator delete(p, std::align_val_t(align));
    }
};

struct ev_cfg : ecor::pump_default_cfg<ecor::task_ctx, ecor::task<void>> {
    static constexpr bool is_stoppable = true;
};

using stop_queue = ecor::async_queue<ecor::queue_default_cfg<stop_mem>, int>;
struct stop_handler { };

ecor::task<void> handle(ecor::task_ctx& ctx, stop_handler& h, int& ev)
{
    process_message(ev);
    co_return;
}

ecor::task<void> shutdown_pump(
    ecor::task_ctx&                                             ctx,
    ecor::event_pump<ev_cfg, stop_queue, stop_handler>&         p)
{
    co_await p.stop();
    // No handler is running and no further events will be taken.
}
```

A running handler is *asked* to stop through the stop token in its environment — it is never
cut off. The sender returned by `stop()` completes once the pump is genuinely idle, which may
be after that handler finishes. Events left in the queue stay there; draining or destroying
them belongs to whoever owns the queue. Calls left there keep their callers waiting until another
consumer takes them or their stop tokens cancel them.

Destroy a pump before its queue and before the operation states of the `push_and_wait()` calls
it may hold: the destructor returns a taken item's node through the queue and completes a taken
call with `set_stopped()`.

### Key Properties

- **Event driven** — the pump parks on the queue while idle and is woken by a push. No timer,
  no polling.
- **One handler at a time**, in queue order.
- **A pushed event stays in its queue node until the handler finishes**, and the handler
  receives it there by reference. A running handler therefore holds that node's memory: size the
  memory resource for one node per pump beyond what the queue itself should hold, plus the
  handler's coroutine frames when they come from the same resource. A handler's own
  `try_push()` competes with its event for that memory, and on a `circular_buffer_memory` a slow
  handler holds back the ring.
- **Several pumps may share one queue**, which gives work-sharing: each event goes to the
  longest-waiting pump.
- **A handler must not `co_await push()` or `push_and_wait()` on the queue it is draining** — it
  is the consumer, so it would wait for room, or for a consumer, that only it can provide. Use
  `try_push()` there. The same holds for `push()` on another queue over the same memory
  resource: the memory it waits for may be what the handler's own event holds, and a queue's
  releases retry only its own parked producers. A coroutine frame allocated from that resource
  does not wait: it may fail to allocate, and the handler then completes with
  `task_allocation_failure`, which drops an item and completes a call with the error.
- **A call is answered by the handler's completion** — for an element queued with
  `push_and_wait()` the pump hands the handler the caller's own object and forwards the
  handler's value, error or stop to the caller once the handler's sender completes.

## Assert customization

By default ecor's internal checks compile to nothing. Define `ECOR_ASSERT` before including
the header to check them your way:

```cpp
#define ECOR_ASSERT(expr) my_custom_assert(expr)
#include <ecor/ecor.hpp>
```

Or check them with the standard `assert` by defining `ECOR_DEFAULT_ASSERT`:

```cpp
#define ECOR_DEFAULT_ASSERT
#include <ecor/ecor.hpp>
```

## Experimental

### Task tracing

`task` exposes an experimental tracing hook: every task configuration carries a `trace_type`
(defaulting to `ecor::task_default_trace`) whose member functions are invoked at key points in
the task's lifetime — promise construction, op start, resume, return, set_value/error/stopped,
await suspend/resume, and so on. This can be used to instrument tasks for logging, metrics,
profiling, or any other observation of what happens inside the system at runtime.

The simplest way to plug in your own trace is to inherit from `ecor::task_default_trace` and
override only the hooks you care about — every other hook keeps its zero-overhead empty
implementation.

```cpp
struct my_trace : ecor::task_default_trace {
    void on_resume(auto& promise) noexcept {
        // log, count, timestamp, ...
    }
};

struct my_cfg {
    using error_signatures = ecor::completion_signatures<ecor::set_error_t(ecor::task_error)>;
    using trace_type       = my_trace;

    static ecor::task_error convert_error(ecor::task_error err) noexcept { return err; }
};

ecor::task<void, my_cfg> traced_task(ecor::task_ctx& ctx) { co_return; }
```

> **Unstable:** the set of hooks, their signatures, and the surrounding API may change
> drastically between releases. Pin a version if you depend on the exact shape.

## GDB Pretty Printer

`pprinter.py` in the repository root provides a GDB Python pretty printer for
`ecor::_promise_type<Task>`. When loaded, `p promise` prints a human-readable
summary instead of a raw struct dump:

```
(gdb) source /path/to/ecor/pprinter.py
(gdb) p *my_promise
$1 = ecor::_promise_type [my_coro()] @ src/my_coro.cpp:42
```

Load it once per GDB session, or add it to your `.gdbinit`:

```
source /path/to/ecor/pprinter.py
```

With a task configuration that sets `debug_parent`, an awaited task's promise records the promise
of the task that awaits it, and the printer follows that chain:

```cpp
struct debug_cfg : ecor::task_default_cfg
{
        static constexpr bool debug_parent = true;
};

ecor::task< void, debug_cfg > outer( ecor::task_ctx& ctx );
```

```
$1 = ecor::_promise_type [inner()] @ src/inner.cpp:12
    <- awaited by [outer()] @ src/outer.cpp:30
```

A link exists between two tasks whose configurations both set `debug_parent`, also when the task
is awaited through `ecor::when_any` or `ecor::then`. It costs one pointer of RAM per coroutine
frame; configurations without it pay nothing.


## Credits

Created by `veverak` (koniarik). Questions? Find me on
[#include discord](https://discord.gg/vSYgpmPrra).

## License

MIT License - see LICENSE file for details.
