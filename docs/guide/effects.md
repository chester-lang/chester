# Chester Effects Guide

Chester supports a practical subset of algebraic effects and handlers. Effects let you
write computations that `perform` operations; a lexical `handle` supplies capabilities.
This is **not** a full Plotkin/Pretnar or Effekt implementation — see caveats below and
`docs/paper/LITERATURE.md`.

## Declaring Effects

Effects are declared with the `effect` keyword. Type parameters use parentheses
(e.g. `State(T)`), same as type applications / enum params — not `[]`.

```chester
effect State(T) {
  def get(): T;
  def put(s: T): Unit;
}
```

## Performing and Handling Effects

```chester
def main() = {
  handle {
    let x = perform get();
    perform put(x);
    x
  } with State {
    case get() => resume(42);
    case put(s) => resume(())
  }
}
```

Inside handler cases, `resume(value)` returns to the perform site. Prefer `resume(())`
for the unit value (legacy bare `Unit` is still accepted).

### Return / value clause

An optional `case return(x) => …` maps the pure result of the `handle` body. The clause
runs **after** the handler frame is popped (Plotkin-style **operational** return-after-pop;
there is no equational handler theory). If omitted, the body value is the handle result
(identity return).

```chester
handle { … ; 1 } with Choose {
  case choose() => resume(true);
  case return(x) => int_add(x, 10)
}
```

### Incomplete handlers (forwarding)

Handlers may omit operations. Missing ops are not installed on the frame; at runtime a
perform continues searching outer frames (Effekt-style forwarding). Only when no outer
match exists does the runtime throw / panic (`Unhandled effect operation`).

### Deep vs shallow

Default `handle` is **deep** in the operational sense: before a clause runs, the matched
frame is truncated, and resume re-enters via the **same answer-stream machinery** as
multishot (reinstalling the handler map). This is not Kammar/Lindley/Oury “fold over the
computation tree.” Opt in to shallow with `handle shallow { … } with Eff { … }`: resume
still re-enters the answer stream, but reinstalls an **empty** answer-only frame so
subsequent performs search **outer** handlers (not a HiA case-split).

```chester
handle shallow {
  perform choose()
} with Choose {
  case choose() => resume(true)
}
```

### One-shot vs multi-shot resume

Default resume is **one-shot**: a second `resume` errors
(`one-shot resume: continuation already resumed`). Opt in with `handle multishot`:

```chester
handle multishot {
  …
} with Choose { … }
```

Multi-shot uses an **answer stream** (prefix replay of the body from the perform). It is
**not** delimited-continuation capture; side effects before `perform` re-execute.

Modifiers may combine: `handle shallow multishot { … } with Eff { … }`.

Perform sites encode `EffectName/op` so the runtime matches both the handler **label** and
the operation name (not op-name alone across unrelated frames).

## `box` / `unbox`

`box { … }` captures the currently active capabilities claimed by the boxed thunk
(evidence). Caps must be on the lexical stack at the box site — empty / unsealed capture
is rejected (`Missing capability for box`). `unbox` reinstalls that evidence and runs the
body.

## Effect Rows in Signatures

Annotated rows use braces: `/ {label}`. Annotated rows are **closed** (must list all
effects). Open rows appear only via inferred unannotated defs (`with_open_row`). Stdlib
I/O uses lowercase **`io`** (e.g. `Unit / {io}`), not `IO`.

```chester
def do_io(): Unit / {io} = {
  // FFI / print — not a user-handleable algebraic effect
}
```

### `io` ambient

`io` is an **ambient top-level capability**: the elaborator allows pending `io` at program
top / prelude boundary, and the runtime installs a trivial ambient `io` frame for script
entry. `handle … with io` is a hard elaborator error (`io is not a user-handleable effect`);
unlike `State` / `Choose`, there is no user handler for `io`.

### `div` classifier

`div` is a termination classifier, not a capability: it does not need a `handle`.

## Termination and `div`

Chester uses a Dafny-style termination checker (`theories/Termination.v`). A recursive (or mutually recursive) function is accepted without `div` when every call within its strongly connected component strictly decreases its `decreases` tuple in lexicographic order:

- **Default `decreases` tuple**: the function's parameters in declaration order `(p1, p2, ...)`.
- **Explicit `decreases(e1, e2, ...)`**: optional leading statement in the function body (zero runtime cost; erased by backends).
- **Well-founded orders** (path-sensitive under `if`/`else` guards and `match` patterns, invalidated on `let` shadowing and `var` mutation):
  - **Integers**: `0 <= e' < e` (e.g., `int_sub(n, 1)` when `n > 0` or `!(n <= 0)`, `int_div(n, 2)` when `n > 0`, and upward differences `int_sub(n, int_add(i, 1)) < int_sub(n, i)` when `i < n`).
  - **ADTs (`enum`)**: constructor fields bound by matching on a parameter.
  - **Lists**: `advance(xs)` / `prim__list_tail(xs)` when `xs` is guarded non-empty (e.g., `int_gt(list_length(xs), 0)` or `!list_is_empty(xs)`).
  - **Booleans**: `false < true`.
- **Mutual recursion & module-qualified calls**: call-graph SCCs are checked across blocks and modules (including `M.f(...)`), using lexicographic tie-breakers such as `decreases(n, 1)` / `decreases(n, 0)`.

Any other recursion must carry the `div` effect. An unannotated definition gets `div` inferred. A written closed row such as `/ {}` or `/ {io}` that omits `div` is rejected.

```chester
def countdown(n: Integer): Integer / {} = {
  if int_gt(n, 0) then countdown(int_sub(n, 1)) else 0
};

def count_up(i: Integer, n: Integer): Integer / {} = {
  decreases(int_sub(n, i));
  if int_lt(i, n) then count_up(int_add(i, 1), n) else i
};

def loop(): Integer / {div} = loop();
```

## Delimiter roles (effects-related)

| Form | Syntax |
|------|--------|
| Effect / enum / record type params | `effect State(T)`, `enum Option(T)` — `()` |
| Type applications | `Option(T)`, `List(T)` — `()` |
| Effect rows | `Unit / {io}` — `{}` |
| Implicit binders / apps | `def f[T]`, `f[A]` — `[]` |
| List literals | `[1, 2, 3]` — `[]` |

## Honesty vs literature (short)

- Multishot is **answer-stream replay**, not delimited-continuation capture (see Hillerström et al. / Handlers in Action).
- Open rows are **not** full Koka row polymorphism (`EffectRowVar` is a soft open tail).
- Stack + `box` evidence is **not** Effects-as-Capabilities System Ξ.
- `handle … with io` is rejected (ambient only); still not a Plotkin/Pretnar equational handler.
- Full gap table: [LITERATURE.md](../paper/LITERATURE.md) §3.

## See also

- [Getting Started](getting-started.md)
- [Literature (effects papers)](../paper/LITERATURE.md)
- [Docs hub](../README.md)
