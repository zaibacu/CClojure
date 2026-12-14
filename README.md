# cclojure

A compiler from Clojure to C. It reads a Clojure program, translates each
namespace into a C module, and builds a native executable or a C library with
the system C compiler. Programs link against a runtime library: the C runtime
(persistent collections, lazy sequences, exceptions, a garbage collector) and
the Clojure-written part of `clojure.core` and friends, precompiled into one
C module and header per namespace.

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

## Why this exists

The usual way to get a native binary from Clojure is GraalVM native-image.
It compiles real Clojure, plus the parts of the JVM it needs, into an
executable. That is the right tool for most applications: everything
Clojure has works, threads and the Java ecosystem included. But the
binaries are large, builds are slow, and the result is hard to combine with
C code.

cclojure takes the opposite approach. It implements a subset of Clojure on
a small C runtime and turns Clojure code into ordinary C. That makes
possible what native-image is bad at:

- **Tiny binaries.** `(println "hi")` builds to about 70 KB, and a program
  contains only the library code it can reach.
- **Fast builds.** A few seconds, most of it the compiler's JVM starting.
- **Living inside C projects.** `cclj lib` builds a static or shared library
  with a plain C API and a generated header, so C (or anything with a C FFI)
  can call Clojure functions.
- **Calling C directly.** Include headers, declare functions and call them.
  The C compiler checks every call against the real prototype. C can call
  Clojure functions back through callbacks.
- **Readable output.** The generated C can be inspected, debugged with
  gdb/lldb, or built by hand on any platform with a C11 compiler.

The price is the subset. Some programs and libraries that run on the JVM
will not compile, and a few behaviours differ.

| | GraalVM native-image | cclojure |
| --- | --- | --- |
| Language | All of Clojure: protocols, `deftype`, BigInt, sorted collections | A subset: ~300 core functions, no protocols, `deftype` or BigInt (see [Not supported](#not-supported)) |
| Libraries | Most of the Clojure and Java ecosystem, with some configuration | Your own Clojure code, plus C libraries |
| Threads | Real JVM threads: futures, agents, core.async | Single-threaded |
| Binary size | Tens of MB | 70–100 KB for small programs |
| Build time | 30 s to minutes, several GB of RAM | Seconds |
| Startup | Milliseconds | About 1 ms |
| Throughput | Close to the JVM; generational GC | Fast function calls; collection-heavy code is about 3× slower than the JVM (see [Performance](#performance)) |
| Calling C | Java annotations or the foreign-function API | `c/include` and `c/defn`, with callbacks |
| Being called from C | Shared libraries whose functions take an extra isolate-thread argument | Plain C API, static or shared library, generated header |
| Output | An opaque binary | Readable C |
| Maturity | Production-grade (babashka, clj-kondo) | A prototype, tested against JVM Clojure output |

The GraalVM figures are typical published ones, not measured here; the
cclojure figures are measured.

Use native-image for real applications that need libraries, threads, or
exact JVM behaviour. Use cclojure for small, fast-building tools, for
Clojure logic embedded in C or C++ code, for code that mostly talks to C
APIs, and for targets where only a C compiler is available.

## Requirements

- Clojure CLI (`clojure`) and a JDK: the compiler itself runs on the JVM.
- A C compiler (`cc`; clang or gcc) and `ar`. Generated programs depend only
  on libc, libm and pthreads.

## Usage

```
bin/cclj build   prog.clj [-o prog] [--src DIR] [--cc clang] [--keep-c]   # native executable
bin/cclj compile prog.clj [-o prog.c] [--src DIR]                        # C source only
bin/cclj run     prog.clj [--src DIR] [args...]                          # build in a temp dir and run
bin/cclj lib     a.clj... [-o libx.a|libx.so|libx.dylib] [--prefix x] [--src DIR]   # C library + x.h
bin/cclj runtime DIR                                                     # copy the runtime sources
```

### Programs with several namespaces

Give the file of the entry namespace; the namespaces it requires are found
and compiled with it. As on the JVM, `app.string-utils` lives in
`app/string_utils.clj` (or `.cljc`) under a source root. The source roots
are the one implied by the entry file (`src/` for `src/app/main.clj`
declaring `app.main`), the entry file's directory, and every `--src DIR`
(also `-I DIR`).

```
bin/cclj build src/app/main.clj -o app
```

Each namespace becomes its own C module: `app_string_utils.c` with a header
`app_string_utils.h` that declares the namespace's public vars
(`extern V app_string_utils__title_case;`) and its init function.
A `:require` becomes an `#include`, and each init function first runs the
init functions of the namespaces it requires. So, as in Clojure, a
namespace's top-level forms run once, after those of its dependencies.
Private definitions (`defn-`, `^:private`) are `static` and left out of the
header. `compile -o out/prog.c` writes the entry namespace to `out/prog.c`
and the other modules next to it.

Requires can be written in the `ns` form (`:require` with `:as`, `:refer`,
`:refer :all` and prefix lists, or `:use` with `:only`) or as top-level
`(require '[...])` calls. Macros defined in one namespace work in the
others. Circular requires, missing namespaces, and uses of another
namespace's private vars are compile errors, reported with the file and line.

A generated program contains only its own code. It `#include`s the headers
of the library namespaces it uses and links against the library:

```c
/* Generated by cclojure. */
#include "cclj.h"            /* runtime: values, collections, C-implemented core fns */
#include "clojure_core.h"    /* extern V clj_core_map; ... void clj_init_core(void); */
```

To build generated C files by hand:

```
bin/cclj compile src/app/main.clj -o out/app.c    # one .c (+ .h) per namespace
bin/cclj runtime rt                               # runtime + library sources and headers
cc -O2 -std=gnu11 -I rt out/*.c rt/*.c -lm -lpthread -Wl,-dead_strip -o app   # Linux: -Wl,--gc-sections
```

`build` compiles the runtime and library once into
`~/.cache/cclojure/<hash>/` (`libcclj.a` plus the headers; override the
location with `CCLJ_CACHE`).

Every library function is its own statically initialized object, compiled
with `-ffunction-sections -fdata-sections`, and programs are linked with dead
stripping. An executable therefore contains only the library functions it can
reach: `(println "hi")` builds to about 70 KB, and `examples/hello.clj`, which
uses `map`, links 14 of the library's 229 functions.

A program runs its top-level forms in order. If it defines `-main`, `-main` is
then called with the command line arguments.

### Calling C

The `cclojure.c` namespace (compiler-provided; require it like any other)
includes C headers, declares C functions and calls them:

```clojure
(ns app.ffi
  (:require [cclojure.c :as c]))

(c/include "<math.h>" "<stdlib.h>" "mylib.h")  ; quoted headers: relative to this file
(c/source "mylib.c")                           ; C files built with the program
(c/link "m")                                   ; -lm (or "-L/opt/x/lib", "libfoo.a")
(c/cflags "-DFAST=1")

(c/defn ^double sqrt [^double x])              ; calls sqrt
(c/defn ^int c-abs "abs" [^int n])             ; Clojure name c-abs, C name abs
(c/defn ^String getenv [^String name])
(c/def ^long int-max "INT_MAX")                ; constant: any C expression

(sqrt 2.0)                                     ; direct C call
(map sqrt [1 4 9])                             ; also a first-class function
(c/expr long "RAND_MAX / 2")                   ; inline C expression
(c/sizeof "struct stat")
```

- **Calls**: a declared function compiles to a small C wrapper that converts
  the arguments, calls the function (or macro), and converts the result. A
  direct call costs one plain C call more than the C function itself. Other
  namespaces use it like any var (`ffi/sqrt`, `:refer [sqrt]`).
- **Includes**: each namespace includes the headers it uses itself. The C
  compiler checks every call against the real prototype. An undeclared
  function or an incompatible type is reported at the `c/defn` line, e.g.
  `ffi.clj:4:41: error: passing 'double' to parameter of incompatible type
  'const char *'`.
- **Types**: hints name C types:
  - `long`, `int`, `short`, `byte`, `char`, the `intN_t`/`uintN_t` types,
    `unsigned` and `size_t`. Arguments are range checked, so `(c-abs
    5000000000)` throws `Value out of range for C int`. Unsigned 64-bit
    results must fit in a long.
  - `double`, `float` and `boolean`.
  - `String`: a `const char *` argument, which must not be kept after the
    call. As a result, the C string is copied, and `NULL` becomes nil.
  - `pointer`: a `void *`, as a Clojure value printing as
    `#object[cclojure.c.Pointer 0x...]`. `NULL` is nil.
  - `value`: a raw runtime value, for C code written against `cclj.h`, which
    is on the include path. Such code must not keep values after the call.
  - `void`: no result, returns nil.
- **Memory**: `(c/malloc n)` gives zeroed C memory, released with
  `(c/free p)`. It is not garbage collected. `(c/peek :double p offset)` and
  `(c/poke! :int32 p offset v)` read and write `int8`..`uint64`, `int`,
  `long`, `float`, `double` and `pointer`. Also `(c/string p)`,
  `(c/string p len)`, `(c/offset p n)`, `(c/null? p)`, `(c/pointer? x)`,
  `(c/address p)` and `(c/errno)`.
- **Building**: `cclj build`/`run` compile the `c/source` files with the
  program and pass the flags on. `cclj compile` prints what else `cc` needs.
  `cclj lib` compiles them into the library. A static library cannot
  contain other libraries, so it prints the `-l` flags its hosts need.
- **Not supported**: C functions with variable arguments (declare one
  signature per use, e.g. `snprintf` with a fixed argument list) and structs
  by value.
- Only an explicit `:refer` makes the forms usable unqualified, so
  `cclojure.c/defn` never shadows `clojure.core/defn`. Programs using
  `cclojure.c` cannot run on the JVM.

### Callbacks

A callback type declares a C function pointer signature. `c/callback` turns
any Clojure function into a C function pointer of that type, and `c/call`
calls a C function pointer of that type:

```clojure
(c/defcallback ^int compar [^pointer a ^pointer b])
(c/defn ^void qsort [^pointer base ^size_t n ^size_t size ^pointer cmp])

(let [cmp (c/callback compar (fn [a b] (compare (c/peek :long a) (c/peek :long b))))]
  (try (qsort p n 8 cmp)
       (finally (c/release cmp))))

(c/defcallback ^long long-fn [^long x])
(c/call long-fn (get-handler) 21)   ; call a C function pointer
```

- **Trampolines**: C function pointers carry no data, so each callback type
  has a fixed pool of C functions (trampolines), 32 by default. Set the size
  with `(c/defcallback ^{:slots 256} ...)`. `c/callback` binds the function
  to a free trampoline and `c/release` frees it again. While bound, the
  function is a GC root. Calling a released callback throws.
- **Types**: as for `c/defn`. Callback results cannot be `String`, because C
  would keep memory the collector may free; return a `^pointer` instead.
  `String` arguments are copied into Clojure strings.
- **Exceptions**: an exception thrown in a callback never unwinds through C
  frames. The trampoline returns 0 to C, and the exception is rethrown when
  the C function that called back returns to Clojure. The first exception
  wins.
- **Threads**: in a program, callbacks must arrive on the thread that called
  into C, as with `qsort`, tree walkers and event loops run in place.
  Calling one from another thread stops the program with an error message,
  since the runtime is single-threaded. In a library (`cclj lib`), a
  callback is an entry point like the exported functions. The host may call
  it any time, from any thread, and it runs under the library's lock. An
  exception there has no Clojure caller, so it is printed to stderr and the
  callback returns 0.
- **Libraries**: exported functions also take and return `^pointer`, so a
  library can hand Clojure functions to its host as plain C function
  pointers and call the host's own (`tests/libs/events`).

### C libraries

`cclj lib` builds a static (`.a`) or shared (`.so`, `.dylib`) library that C
(or anything with a C FFI) can call, plus its header. The files given are the
library's namespaces; the namespaces they require are compiled in too. The C
API is the functions marked `^:export`, with type hints for the C types:

```clojure
(ns mathlib.core)

(defn ^:export ^long add "Adds two numbers." [^long a ^long b] (+ a b))
(defn ^:export greet ^String [^String who] (str "Hello, " who "!"))
(defn ^{:export "mathlib_version"} ^String version [] "1.0")
```

```
$ bin/cclj lib src/mathlib/core.clj -o out/libmathlib.a      # or .so / .dylib
wrote out/libmathlib.a and out/mathlib.h
$ cc -I out host.c out/libmathlib.a -lm -lpthread -o host
```

```c
/* out/mathlib.h (excerpt) */
int mathlib_init(void);
const char *mathlib_last_error(void);
void mathlib_free(void *p);

/* mathlib.core/add
   Adds two numbers. */
int64_t mathlib_add(int64_t a, int64_t b);
char *mathlib_greet(const char *who);
char *mathlib_version(void);
```

- **Names**: `<prefix>_<fn>`, with `-` as `_`, `?` as `_p` and `!` as
  `_bang`. The prefix comes from the library file name (`libmathlib.a` gives
  `mathlib`), or from `--prefix`. `^{:export "c_name"}` sets the C name
  directly.
- **Types**: `long` (`int64_t`), `int` (`int32_t`, range checked), `double`,
  `boolean` (`bool`), `pointer` (`void *`, e.g. a callback) and `String`. A `String` argument is a `const char *`
  that is copied, with `NULL` meaning nil. A `String` result is a malloc'd
  `char *` (any other value is converted with `str`) that the caller frees
  with `<prefix>_free`. `void` is allowed as a result. Exported functions
  must have one arity, no `&` rest arguments and no destructuring, and every
  parameter and the result need a hint. Anything else is a compile error.
- **Initialization**: the first call runs the top-level forms of the
  library's namespaces, dependencies first. `<prefix>_init()` does it
  explicitly and returns -1 if they throw.
- **Errors**: if a call throws, it returns 0, 0.0, false or NULL, and
  `<prefix>_last_error()` describes the exception, e.g.
  `clojure.lang.ExceptionInfo: negative {:x -1}`. After a call that returns
  normally, `<prefix>_last_error()` returns NULL. The error is kept per
  thread.
- **Threads**: any thread may call the library, but calls are serialized,
  because the runtime is single-threaded. Clojure values never leave the
  library, so the host holds no references the garbage collector would need
  to know about.
- **Stack**: calls run on the calling thread's stack. A program gets a 512 MB
  stack, but a library call does not, so deep recursion needs a thread with a
  large stack.
- **Symbols**: only the API is exported. A static library is a single object
  in which every runtime and library symbol is local, so none can clash with
  the host's. A shared library is linked with an export list. Both contain
  only the code the API can reach. Hosts linking the static library need
  `-lm -lpthread`.
- `--keep-c` also writes the generated C next to the library (`<prefix>_c/`).

On Linux, static libraries are made with `ld -r` and `objcopy`, and shared
ones with a version script. These paths are untested; the macOS ones are
tested.

Runtime environment variables:

| variable | effect |
| --- | --- |
| `CCLJ_STACK_MB` | stack size of the program thread (default 512) |
| `CCLJ_GC_THRESHOLD_MB` | allocation between collections at startup (default 32) |
| `CCLJ_GC_VERBOSE` | log every collection to stderr |
| `CCLJ_NO_GC` | disable the collector |
| `CCLJ_GC_STRESS` | collect every n allocations (for testing the collector) |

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

- `deftype`, `defprotocol`, `reify`, `extend-type`, and general Java interop
  (C interop is the native equivalent; see "Calling C").
- Threads and the STM (`future`, `agent`, `ref`, `pmap`).
- `eval` and `read-string` at runtime.
- BigInt/BigDecimal (`1N`, `1M`); integer overflow throws instead.
- Sorted collections (`sorted-map`, `sorted-set`).
- Metadata: it is accepted and ignored, except `^:private`.
- Loading code at runtime: `require` and `use` must be top-level forms with
  quoted literal specs, and are resolved at compile time; `load`,
  `load-file` and `in-ns` are not supported.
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
| `src/cclojure/compiler.clj` | finds and reads the namespaces of a program, compiles them and the library modules, drives `cc` and `ar` |
| `src/cclojure/macros.clj` | destructuring, `fn`/`let`/`loop`, `doseq`/`for`, `case`, `binding`, ...; a whitelist of simple `clojure.core` macros is expanded by the host |
| `src/cclojure/analyzer.clj` | forms → AST; unique C names for locals, closure conversion, recur targets |
| `src/cclojure/emit.clj` | AST → C, one module (and header) per namespace |
| `src/cclojure/prims.clj` | the core functions implemented in C, with their arities |
| `resources/cclojure/prelude.clj` | the rest of `clojure.core` (and `clojure.set`, `clojure.walk`, ...), written in Clojure; compiled into `clojure_core.c`/`.h` etc. |
| `resources/cclojure/runtime/` | the C runtime: `cclj.h`, `gc.c`, `core.c`, `coll.c`, `str.c`, `ffi.c` (C interop) |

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

Each test is a Clojure program: a `.clj` file, or a directory holding a
multi-namespace program whose entry namespace is in `main.clj`
(`tests/programs/16_namespaces`). Its expected output in `tests/expected` is
what the same program prints on the JVM (`tests/jvm-run.clj`), so the suite
checks the compiled program against real Clojure. Programs using C interop
(`17_c_interop`) can't run on the JVM: their expected output is written by
hand, and `--regen` skips them.

Each directory in `tests/libs` is a C library and a C host program
(`host.c`) that uses it. Each library is built both static and shared, and
the host's output must match `expected.out`. `tests/libs/counter` covers
every C type, errors, state across calls, and 4 host threads allocating
heavily through the library.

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
