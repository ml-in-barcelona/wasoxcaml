<div align="center">

# Wasoxcaml

**OxCaml → WebAssembly GC, with OxCaml's unboxed types kept unboxed.**

[![OxCaml 5.4.0-ox19](https://img.shields.io/badge/OxCaml-5.4.0--ox19-ee6a1a)](https://github.com/oxcaml/oxcaml)
[![Wasm-GC](https://img.shields.io/badge/target-Wasm--GC-654ff0)](https://github.com/WebAssembly/gc)
[![Node 26](https://img.shields.io/badge/node-26-5fa04e)](https://nodejs.org)
[![Status: prototype](https://img.shields.io/badge/status-prototype-yellow)](#known-gaps)

[Why](#why) · [How it works](#how-it-works) · [Benchmarks](#benchmarks) · [Quickstart](#quickstart) · [Known gaps](#known-gaps)

</div>

---

*Wasoxcaml* compiles [OxCaml] to [Wasm-GC]. It takes the Flambda 2 terms that unmodified OxCaml produces and emits Wasm-GC from them. A mixed record becomes a flat struct, an array of `float#` becomes a Wasm array of `f64`, and `float#` and `int64#` stay `f64` and `i64` in locals.

| | OxCaml `-target wasm_of_ocaml` | Wasoxcaml |
|---|---|---|
| `float#`, `int64#` | boxed | `f64`, `i64` |
| Mixed record | one slot per field, boxed | one flat struct per shape |
| `float#` array | boxed elements | `(array f64)` |
| Mixed records, 1M records | 34.2 s | **1.5 s** (22.9x) |
| `int64_u` array, 1M elements | 23.0 s | **0.66 s** (34.7x) |

It is a prototype, and also an argument: OxCaml's layouts can survive the trip to the browser.

## Why

OxCaml gives OCaml unboxed types, mixed records and `local_` so that hot code stops allocating. Its Wasm target throws most of that away. It goes through JSIR to [wasm_of_ocaml], where, per `middle_end/flambda2/to_jsir/README.md` at `5.4.0-ox19`:

- naked floats, `int32` and `int64` are boxed;
- a mixed record gets one slot per field, each holding a boxed value;
- `local_` is ignored;
- SIMD is not supported.

A program written for OxCaml's layouts therefore runs on the web as if it had none. On a mixed-record benchmark, `-target wasm_of_ocaml` was 18 to 30 times slower than native.

Wasm-GC has structs with typed fields and arrays of `f64` and `i64`, so OxCaml's layouts map onto it almost one to one. Wasoxcaml emits them directly instead of going through a uniform representation.

Two other reasons:

- **Portability.** OxCaml code that relies on unboxed types should not need a separate, slower design to run in Node, a browser or an edge runtime.
- **Maintenance is cheap now.** Following an internal IR such as Flambda 2 from one release to the next used to make a compiler fork a chore. With LLM-assisted development, keeping up with a tag is routine work. Wasoxcaml does not patch OxCaml. It links against OxCaml's `compiler-libs` and follows release tags.

## How it works

- **Driver.** `wasox/driver.ml` instantiates OxCaml's `Optcompile.Make` with a backend that runs `Flambda2.lambda_to_flambda` at `-O3` and hands the result to the emitter. It uses no patches, only `compiler-libs` from OxCaml `5.4.0-ox19`.
- **Standard library.** `wasox/build.sh` compiles a subset of the installed OxCaml sources against their matching interfaces in `wasox/runtime/_build/stdlib`. The compiler opens `Stdlib` automatically. The linker selects library units, initializes them before the application and runs exit handlers on completion.
- **Effects.** Programs that use deep handlers suspend and resume Wasm stacks with JavaScript Promise Integration (JSPI). The linker includes the fiber scheduler only when the program needs it. When the compiler can prove a handler discards its continuation, the runtime releases the suspended stack on return.
- **Emitter.** `wasox/wasox_emit.ml` translates Flambda 2 into Wasm-GC. It writes an executable `.wasm` unit and a `.wat` rendering for inspection:
  - Continuations become `block`, recursive continuations become `loop`, and `Switch` becomes `br_table`.
  - Exceptions travel as a return flag, and each call branches to its exception continuation.
  - `int` is `i64` in locals and `i31` (or a boxed `i64`) in uniform slots.
  - `float#`, `float32#`, `int64#`, `int32#` and `nativeint#` are `f64`, `f32`, `i64` and `i32`. `int8#` and `int16#` are packed fields.
  - A mixed record gets one final struct type per shape. Unboxed arrays become typed Wasm arrays.
  - Closures have typed slots.
- **Linker.** `wasox/wasox_link.ml` resolves typed imports across units and the runtime. It follows references from unit initializers and requested exports, then writes one Wasm module. Initializers run in command-line order. Without `-opaque`, Flambda 2 can also inline across units during compilation.
- **Runtime.** Wasoxcaml has its own runtime, written in Wasm text (`wasox/runtime/*.wat`): core values, bytes, comparison, hashing, Marshal, channels, objects and callbacks. Only the runtime code a program uses gets linked: a pure arithmetic function links into a module of under 256 bytes, with no imports and no linear memory.

## Benchmarks

These numbers are from 2026-12-21, at `edcb344a72`, on micro-benchmarks. Each test was compiled from the same source four ways: native OxCaml `5.4.0-ox19`, Wasoxcaml, and `-target wasm_of_ocaml` with and without `-link-jsir`, all at `-O3`. Wasoxcaml was linked twice: by default, and with `WASM_OPT=1` (Binaryen 132). Every build printed the same output as native. Times are hyperfine means of 5 runs on Node 26.12, on a busy shared machine, so compare ratios rather than absolute times:

| Test | Native | Wasoxcaml | `WASM_OPT=1` | `wasm_of_ocaml` | `-link-jsir` | Speedup |
|---|---|---|---|---|---|---|
| `fib 30` (mostly startup) | 7 ms | 37 ms | 40 ms | 78 ms | 52 ms | 1.4x / 1.3x |
| `float#` loop, 10⁸ steps | 228 ms | 438 ms | 418 ms | 1420 ms | 1877 ms | 3.2x / 3.4x |
| Mixed record, 1,000 records | 633 ms | 3232 ms | 968 ms | 11438 ms | 11284 ms | 3.5x / 11.7x |
| Mixed record, 1M records | 1123 ms | 3404 ms | 1493 ms | 34160 ms | 35271 ms | 10.0x / 22.9x |
| `float#` array, 1,000 elements | 184 ms | 1070 ms | 815 ms | 2165 ms | 2265 ms | 2.0x / 2.7x |
| `float#` array, 1M elements | 184 ms | 1003 ms | 813 ms | 2111 ms | 2162 ms | 2.1x / 2.6x |
| `int64_u` array, 1,000 elements | 264 ms | 1077 ms | 683 ms | 2874 ms | 2964 ms | 2.7x / 4.2x |
| `int64_u` array, 1M elements | 273 ms | 1173 ms | 664 ms | 23308 ms | 23043 ms | 19.6x / 34.7x |

The speedup is against the faster of the two `wasm_of_ocaml` builds, for the default link and for `WASM_OPT=1`. The table at the top uses `WASM_OPT=1`.

Each loop runs once inside `main`, so V8 keeps it in its baseline compiler. On 2026-12-17, with TurboFan forced (`--no-liftoff --wasm-inlining-ignore-call-counts`), the mixed-record test at 1,000 records took 334 ms, against 4466 ms for the faster `wasm_of_ocaml` build and 400 ms for native.

## Quickstart

You need:

- OxCaml `5.4.0-ox19`, including the standard library sources and interfaces in `lib/ocaml`. Set `OX` to its install prefix.
- Node 26.

Build the compiler and its runtime:

```shell-session
$ export OX=/path/to/oxcaml-5.4.0-ox19
$ wasox/build.sh
```

Compile and run an OCaml program. The Wasm module goes to `_wasox/` next to the source, away from the native `.cmi` and `.cmx` files:

```shell-session
$ echo 'let () = Printf.printf "sum = %d\n" (List.fold_left (+) 0 [10; 20; 12])' > sum.ml
$ wasox/wasoxc sum.ml
$ wasox/runtime/link.sh _wasox/sum.wasm out/sum.js
$ node out/sum.js
sum = 42
```

For multiple units, list the `.wasm` files in dependency order before `out/file.js`. Use `--export SYMBOL` for each function or global the host needs. Use `-o out/file.wasm` before the inputs to produce a module without a JavaScript launcher.

The default build and link work without [Binaryen]. Set `WASM_OPT=1` on `wasox/runtime/link.sh` to run `wasm-opt` on the final module. This can speed up loops that call functions across units. `WASM_OPT=0` keeps the default behavior.

To run on Wasmtime instead of Node, link with `wasox/runtime/link.sh --host wasmtime -o out/sum.wasm _wasox/sum.wasm` and run `wasmtime run -W gc=y,exceptions=y,tail-call=y --dir . out/sum.wasm`. A program that still needs a JavaScript import, such as effects, fails to link with `requires js.NAME`; with `WASMTIME` set or `wasmtime` on `PATH`, `wasox/test/check.sh` runs each program on Wasmtime too and reports those as `not linked, needs js.NAME`.

### Tests

Compare all 21 samples in `wasm/test/*.ml` and 37 regression programs in `wasm/test/regress/` against native OxCaml. Each directory of source files counts as one program. The harness compiles the original sources without a test prelude or C stubs and compares stdout, stderr and exit status. The second command runs a subset in headless Chromium:

```shell-session
$ wasox/test/check.sh --stdlib
$ node wasox/test/browser.mjs --stdlib
```

For a shorter run, pass names after `--stdlib`, for example `wasox/test/check.sh --stdlib fib comp_uncaught`.

`wasox/test/check.sh --no-competitor` compares Wasoxcaml's standard output, standard error and exit code with native OxCaml. A test given as `name:arg` runs with that argument:

```shell-session
$ wasox/test/check.sh --no-competitor fib floatloop:1000 mixed:1000
```

After `wasox/build.sh`, run the full native comparisons, linker checks and Flambda 2 tests without Binaryen:

```shell-session
$ wasox/test/check.sh --no-competitor --full
$ wasox/test/fl/check.sh
```

The Flambda 2 tests compile hand-written terms and run each one as a raw Wasm unit and as a linked program. Set `WASM_OPT=1` to optimize the linked programs only.

Omit `--no-competitor` from `wasox/test/check.sh` to compare against `-target wasm_of_ocaml` with and without `-link-jsir`. Those comparisons require OxCaml's `wasm_of_ocaml` and Binaryen.

## Known gaps

- The standard library covers the sample and regression programs. Raw `Obj` field access and some Bigarray operations remain unsupported. Backtraces and native GC statistics are unavailable.
- Execution is single-domain. `Domain.spawn` raises `Failure`. Deep effect handlers require a host with JSPI. Shallow and preemptible handlers remain unsupported.
- Deep non-tail recursion can exhaust the host stack. The compiler turns direct recursion followed by a tagged integer addition into a loop when it can preserve the exception handler.
- There is no install step or opam package. The compiler runs from the `wasox/` directory.
- `vec128` values are emitted as `v128`, but SIMD is untested.
- `local_` values are allocated on the heap.
- The benchmarks are micro-benchmarks. Larger OxCaml programs, such as n-body with `float#` records and a ray tracer with unboxed vectors, come next.

## References

- [Wasocaml], OCamlPro's OCaml-to-Wasm-GC compiler built on Flambda 1, and its paper [Wasocaml: compiling OCaml to WebAssembly].
- [wasm_of_ocaml], which OxCaml's own Wasm target uses, and the baseline in the benchmarks.

[Binaryen]: https://github.com/WebAssembly/binaryen
[OxCaml]: https://github.com/oxcaml/oxcaml
[Wasm-GC]: https://github.com/WebAssembly/gc
[wasm_of_ocaml]: https://github.com/ocsigen/js_of_ocaml
[Wasocaml]: https://github.com/OCamlPro/wasocaml
[Wasocaml: compiling OCaml to WebAssembly]: https://inria.hal.science/hal-04311345
