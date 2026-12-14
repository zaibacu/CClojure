# cclojure

A compiler from Clojure to C. It reads a Clojure program, translates it into a
single C file, and builds a native executable with the system C compiler,
linked against a small runtime (persistent collections, lazy sequences,
exceptions, a garbage collector).

```clojure
(ns hello)

(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

(println "fib 30 =" (fib 30))
(println (->> (range 10) (filter odd?) (map #(* % %))))
```

```
$ bin/cclj build hello.clj && ./hello
fib 30 = 832040
(1 9 25 49 81)
```

## Requirements

- Clojure CLI (`clojure`) and a JDK: the compiler itself runs on the JVM.
- A C compiler (`cc`; clang or gcc) and `ar`. Generated programs depend only
  on libc, libm and pthreads.

## Usage

```
bin/cclj build   prog.clj [-o prog] [--cc clang] [--keep-c]   # native executable
bin/cclj compile prog.clj [-o prog.c]                          # C source only
bin/cclj run     prog.clj [args...]                            # build in a temp dir and run
bin/cclj runtime DIR                                           # copy the runtime sources
```

To build a generated `.c` file by hand:

```
bin/cclj runtime rt
cc -O2 -std=gnu11 -I rt prog.c rt/*.c -lm -lpthread -o prog
```

`build` compiles the runtime once into `~/.cache/cclojure/<hash>/libcclj.a`
(override the location with `CCLJ_CACHE`).

A program runs its top-level forms in order. If it defines `-main`, `-main` is
then called with the command line arguments.

Runtime environment variables:

| variable | effect |
| --- | --- |
| `CCLJ_STACK_MB` | stack size of the program thread (default 512) |
| `CCLJ_GC_THRESHOLD_MB` | allocation between collections at startup (default 32) |
| `CCLJ_GC_VERBOSE` | log every collection to stderr |
| `CCLJ_NO_GC` | disable the collector |

## What is supported

- Special forms: `def`, `if`, `do`, `let`, `loop`/`recur`, `fn` (multi-arity,
  variadic, named), `letfn`, `quote`, `throw`, `try`/`catch`/`finally`, `var`,
  `set!`.
- Full destructuring (vectors, maps, `:keys`/`:strs`/`:syms`, `:or`, `:as`,
  `&`, nesting) in `let`, `fn`, `loop`, `doseq` and `for`.
- Macros: `defmacro` (macro bodies run on the JVM at compile time with
  `clojure.core` available) and the usual core macros: `when`, `cond`, `case`,
  `condp`, `->`, `->>`, `as->`, `some->`, `cond->`, `if-let`, `when-let`,
  `doseq`, `for` (including `:let`, `:when` and `:while`), `dotimes`, `while`,
  `lazy-seq`, `delay`, `with-out-str`, `time`, `assert`, `binding`,
  `with-redefs`, `defmulti`/`defmethod` and a map-based `defrecord`.
- Data: 63-bit integers (fixnums) with boxed 64-bit overflow, and
  `ArithmeticException` on overflow just like Clojure; doubles; ratios;
  strings (UTF-8); characters; keywords; symbols; lists; vectors; hash maps
  (small array maps keep insertion order, larger ones are a HAMT); hash sets;
  lazy sequences; atoms; volatiles; delays; transducers.
- About 300 `clojure.core` functions, plus `clojure.string`, `clojure.set` and
  `clojure.walk`. Regular expressions are translated to POSIX extended
  regexes (`\d`, `\s`, `\w`, classes, groups, `(?:)`).
- Java interop for the common cases: `Math/*`, `System/*`,
  `Integer/parseInt` and friends, string methods such as `.toUpperCase`,
  exception constructors (`(Exception. "msg")`), `ex-info`, `instance?` on
  common classes, and `line-seq` over `*in*` or a `clojure.java.io/reader`.

Printing follows Clojure: `pr`, `prn`, `println`, `str` and `format` produce
the same text the JVM does (double formatting, `##Inf`, string escapes, map
punctuation). The test suite checks this.

## Not supported

- `deftype`, `defprotocol`, `reify`, `extend-type`, and general Java interop.
- Threads and the STM (`future`, `agent`, `ref`, `pmap`).
- `eval` and `read-string` at runtime.
- BigInt/BigDecimal (`1N`, `1M`); integer overflow throws instead.
- Sorted collections (`sorted-map`, `sorted-set`).
- Metadata: it is accepted and ignored.
- Code that runs at compile time cannot call functions defined in the program
  (a `defmacro` body may only use `clojure.core`, `clojure.string`,
  `clojure.set` and `clojure.walk`).

Behavioural differences from the JVM:

- Hash sets, and hash maps with more than 8 entries, iterate in a different
  order.
- `count` and `subs` on strings work on Unicode code points; Java uses UTF-16
  units, so results differ only for characters outside the BMP.
- `binding` is a global assignment restored on exit, which is equivalent for
  single-threaded programs.

## How it works

```
source ──read──▶ forms ──macroexpand──▶ ──analyze──▶ AST ──emit──▶ C ──cc──▶ executable
                                                                  ▲
                                         runtime (cclj.h, *.c) ───┘
```

| file | role |
| --- | --- |
| `src/cclojure/compiler.clj` | reads the source, analyzes it with the prelude, drops unused prelude definitions, drives `cc` |
| `src/cclojure/macros.clj` | destructuring, `fn`/`let`/`loop`, `doseq`/`for`, `case`, `binding`, ...; a whitelist of simple `clojure.core` macros is expanded by the host |
| `src/cclojure/analyzer.clj` | forms → AST; unique C names for locals, closure conversion, recur targets |
| `src/cclojure/emit.clj` | AST → C |
| `src/cclojure/prims.clj` | the core functions implemented in C, with their arities |
| `resources/cclojure/prelude.clj` | the rest of `clojure.core`, written in Clojure |
| `resources/cclojure/runtime/` | the C runtime: `cclj.h`, `gc.c`, `core.c`, `coll.c`, `str.c` |

Key design points:

- **Values** are one machine word: `NULL` is nil, odd words are fixnums, and
  anything else points to a heap object with a type tag.
- **A-normal form.** Every intermediate result gets its own C variable, which
  preserves Clojure's left-to-right evaluation order. Each expression is
  compiled for a destination (return it, assign it, or discard it), so `if`,
  `let` and `do` become plain C statements and `loop`/`recur` becomes a label
  and a `goto`.
- **Functions** become C functions `V f(V self, int argc, V *argv)` that
  dispatch on `argc`. A closure is a function object holding the values of
  the free variables the analyzer found. Calls to core functions with a known
  arity compile to direct C calls, e.g. `(+ a b)` becomes `rt_add(a, b)`, with
  an inline fixnum fast path.
- **Arguments** travel in a shared buffer that the callee copies out at entry.
  Calls in tail position therefore don't point into the caller's frame, and
  the C compiler turns them into real tail calls.
- **Exceptions** use `setjmp`/`longjmp` with a handler stack; catch clauses
  match on a small model of the JVM exception hierarchy.
- **Garbage collection** is mark & sweep, conservative and non-moving. Small
  objects live in size-classed 64 KiB pages with mark and allocation bitmaps,
  so a sweep just copies bitmaps. Roots are the program stack and the
  program's global and constant tables. Two measures keep lazy sequences from
  being retained by stale stack slots: callees clear their argument arrays
  (a form of locals clearing), and tail calls drop the caller's frame. A
  pipeline like `(reduce + (map f (filter p (range N))))` runs in constant
  memory.
- **Programs run on a thread with a large stack** (512 MB reserved). Stack
  overflow is reported as `StackOverflowError`.

Example output for `(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))`:

```c
static V fn_fib_1246(V self, int argc, V *argv) {
  if (argc == 1) {
    V n_1247 = argv[0];
    for (int i_ = 0; i_ < argc; i_++) argv[i_] = NIL;
    arity_1248: ;
    V v_t77 = rt_lt(n_1247, FIX(INT64_C(2)));
    if (TRUTHY(v_t77)) {
      return n_1247;
    } else {
      V v_t78 = rt_sub(n_1247, FIX(INT64_C(1)));
      rt_argbuf[0] = v_t78;
      V v_t79 = rt_call(G[113], 1, rt_argbuf);
      ...
```

## Tests

```
clojure -M:test                 # build and run every program in tests/programs
clojure -M:test 03 strings      # only tests whose name contains an argument
clojure -M:test --regen         # regenerate expected output with JVM Clojure
CCLJ_GC_THRESHOLD_MB=1 clojure -M:test   # same, with very frequent collections
```

Each test is a Clojure program. Its expected output in `tests/expected` is
what the same program prints on the JVM (`tests/jvm-run.clj`), so the suite
checks the compiled program against real Clojure.

## Performance

Rough numbers on an Apple Silicon laptop, compared with JVM Clojure 1.12 after
warm-up within the same run:

| benchmark | native | JVM |
| --- | --- | --- |
| `(fib 30)` | 4 ms | 12 ms |
| `(reduce + (map sq (filter odd? (range 3e6))))` | ~165 ms | ~50 ms |
| `(frequencies (map #(mod % 1000) (range 1e6)))` | ~130 ms | ~50 ms |

Startup takes a few milliseconds. Lazy-sequence-heavy code is slower than on
the JVM, because Clojure uses chunked sequences there and this compiler does
not yet.
