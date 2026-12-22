![Write In C](docs/after-all.jpg)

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

- **Tiny binaries.** `(println "hi")` builds to about 130 KB, and a program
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
| Language | All of Clojure: protocols, `deftype`, BigInt, sorted collections | A subset: ~300 core functions, protocols, records, `deftype` and `reify` with Clojure's collection interfaces, sorted collections; BigInt and BigDecimal (see [Not supported](#not-supported)) |
| Libraries | Most of the Clojure and Java ecosystem, with some configuration | Your own Clojure code, plus C libraries |
| Threads | Real JVM threads: futures, agents, refs, core.async | Real POSIX threads: futures, promises, `pmap`, agents, `locking`, refs (with a global transaction lock); no core.async |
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

Use native-image for real applications that need libraries, core.async, or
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
bin/cclj test    [file|dir...] [-n NS]                                    # build and run clojure.test tests
bin/cclj lib     a.clj... [-o libx.a|libx.so|libx.dylib] [--prefix x] [--src DIR]   # C library + x.h
bin/cclj runtime DIR                                                     # copy the runtime sources
```

Every command takes `--debug` ([below](#finding-what-crashed---debug)), and
every one except `runtime` also takes `--deps FILE`, `-A:alias...` and
`--no-deps`, which choose the `deps.edn` libraries come from (see
[Libraries from deps.edn](#libraries-from-depsedn)).

`build`, `run` and `test` also take `--release`: clang's ThinLTO
(`-flto=thin`), which optimizes the program and the runtime as one, across
files. Programs run about 7–10% faster; the link takes longer and the
binary is larger (ulthar: 8.8 → 12 MB, a 19 → 31 s build, 24 s when rebuilt).
It needs clang as `cc`, and on Linux lld and llvm-ar. Each module's machine
code is cached in `~/.cache/cclojure/lto`, so a rebuild makes only what
changed. Not with `--debug`, nor for `lib`.

`build`, `run` and `test` also take `--sanitize`: the program is built
with clang's AddressSanitizer and UndefinedBehaviorSanitizer, and stops at
the first memory error (out of bounds, use after free) or undefined
behaviour in C (signed overflow, a bad shift, a misaligned or null access),
saying where. Undefined behaviour is what lets an optimizer change what the
C does, so the build stays `-O2`. It runs slower, and calls in tail
position are no longer jumps (deep recursion through them can overflow).
Not with `--debug` or `--release`, nor for `lib`.

### Finding what crashed: `--debug`

With `--debug`, any of the commands makes a debug build. In it every function
compiled from Clojure, the library's included, notes its name and the line it
is at, so that an uncaught exception prints a stack trace and a crash in C
says which Clojure code was running:

```
$ bin/cclj run app.clj --debug
cclj: segmentation fault at address 0x8 in thread "main"
Clojure stack:
	at C function boom (app.clj:6)
	at my-app/touch/fn (app.clj:20)
	at my-app/touch (app.clj:21)
	at my-app/-main (app.clj:32)
C stack:
3   app      0x000000010222c980 boom + 24
...
```

- A function within another is `outer/fn`, or `outer/name`; a method is
  `Type.method`, a `defmethod` `cost :big`. A function implemented in C
  that is called directly has no line of its own: the trace begins at its
  caller's. A recursion's calls from one line are counted on one line.
- Reported are segmentation faults, bus errors, `abort()`, illegal
  instructions, arithmetic faults and stack overflows, on any thread. The
  process then dies of the signal, so a core dump is still made.
- Exceptions keep the trace of where they were made: `cclj test --debug`
  prints it for errors, a library's `<prefix>_last_error()` ends with it,
  `(exception-trace* e)` gives it as a string (nil in other builds).
- The program has debug symbols, which show the Clojure source: in lldb,
  `breakpoint set -f app.clj -l 20`, `bt` and stepping go by its lines. With
  `--keep-c` (and for `compile`) they show the generated C instead. In the
  debugger `expr cclj_stack()` prints the Clojure stack and `expr cclj_p(x)`
  a value (gdb: `call`).
- It is built with `-Og` and without inlining, and runs some 1.5 to 3 times
  slower. Other builds have none of this in them.
- The debug symbols are beside the program on a Mac (`app.dSYM`); for a
  static library there, keep the `<prefix>_debug` directory next to it.

Building by hand, give `--debug` to both `compile` and `runtime`.

### Programs with several namespaces

Give the file of the entry namespace; the namespaces it requires are found
and compiled with it. As on the JVM, `app.string-utils` lives in
`app/string_utils.clj` (or `.cljc`) under a source root. The source roots
are the one implied by the entry file (`src/` for `src/app/main.clj`
declaring `app.main`), the entry file's directory, and every `--src DIR`
(also `-I DIR`).

Reader conditionals in `.cljc` files see the features `:cclj` and `:clj`,
and take the first branch that names one of them. Portable code written
for the JVM (`:clj`) therefore works unchanged, and a library can give
cclojure its own branch by putting `:cclj` first:

```clojure
(ns lib.host
  #?(:cclj (:require [lib.host.native :as impl])
     :clj  (:require [lib.host.jvm :as impl])))
```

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
reach: `(println "hi")` builds to about 130 KB, and `examples/hello.clj`, which
uses `map`, links 14 of the library's 229 functions.

A program runs its top-level forms in order. If it defines `-main`, `-main` is
then called with the command line arguments.

One namespace can be spread over several files, as `clojure.core` is: a
top-level `(load "part")` with literal paths reads `part.clj` (or `.cljc`)
from the namespace's directory (from the source root for `"/a/part"`) in
its place. The part's `(in-ns 'this.ns)` is dropped, and errors in it are
reported with its own file and line.

`(requiring-resolve 'other.ns/f)` with a quoted symbol is how a namespace
reaches one that requires it back, breaking a load cycle. The compiler adds
`other.ns` to the program, initialized not before the caller but when the
call first runs; the call then gives `f`'s value. With a symbol only known
at run time, `requiring-resolve` looks it up among the public vars of the
namespaces loaded by then, and gives nil for one not found. A program
whose code does this registers its vars when it starts.

### Libraries from deps.edn

Clojure libraries are used as source, declared in `deps.edn` as on the JVM:

```clojure
{:paths ["src"]
 :deps {acme/strings {:local/root "../strings"}               ; a directory
        acme/codec   {:local/root "vendor/codec.jar"}         ; a jar
        acme/geo     {:git/url "https://github.com/acme/geo"
                      :git/sha "4f2c..."}                     ; a git repo
        acme/units   {:mvn/version "1.2.0"}}}                 ; Maven / Clojars
```

```
cd my-app && cclj build src/app/main.clj -o app
```

- **Resolving**: the compiler reads the `deps.edn` of the working directory
  (or `--deps FILE`, with aliases from `-A:dev:test`; `--no-deps` skips it).
  The Clojure CLI resolves it, so git and Maven dependencies are fetched and
  cached as usual. The project's `:paths` are source roots of the program.
  Each library's paths and jars are searched after them, in classpath
  order. A jar is extracted into the cache the first time a namespace is
  found in it. A library may provide `clojure.*` namespaces the compiler
  doesn't (`clojure.data.json`, say): a source file on the path wins.
- **Compiled once**: a library's namespaces are compiled to objects cached
  under `~/.cache/cclojure/<compiler>/libs/<library key>/`. The key covers
  the library's files (every file of a local or git library, the jar of a
  Maven one) and the keys of the libraries it depends on. A rebuild then
  compiles only the program's own namespaces, plus any library that, or
  whose dependencies, changed. A new compiler version or other C flags
  start a fresh cache.
- **C in libraries**: a library can use `cclojure.c` like a program.
  Its `c/source` files are compiled once into its cache. Its `c/link` and
  `c/cflags` apply to every program that uses it, so a library that wraps
  zlib with `(c/link "z")` needs nothing from its users.
- **What compiles**: libraries go through the same compiler as programs, so
  only those within the [supported subset](#what-is-supported) work: no
  Java interop beyond the common cases, and types implement protocols and
  Clojure's own interfaces but no other Java ones. Most Clojars libraries
  go beyond that and won't compile. Libraries written for
  cclojure, or `.cljc` code with a `:cclj` branch, do.
- **Launcher**: `bin/cclj` runs the compiler on its own classpath, so the
  project's `deps.edn` decides what the program is built from, never what
  the compiler runs on.

`test/programs/21_deps` is a project with two local libraries: one provides
a `clojure.*` namespace, the other depends on the first, has its own C file
outside `src/` and links zlib.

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
  - `handle`: any Clojure value as an opaque `void *`, which C may keep (see
    [Handles](#handles)).
  - `void`: no result, returns nil.
- **Memory**: `(c/malloc n)` gives zeroed C memory, released with
  `(c/free p)`. It is not garbage collected. `(c/peek :double p offset)` and
  `(c/poke! :int32 p offset v)` read and write `int8`..`uint64`, `int`,
  `long`, `float`, `double` and `pointer`. Also `(c/string p)`,
  `(c/string p len)`, `(c/offset p n)`, `(c/null? p)`, `(c/pointer? x)`,
  `(c/address p)` and `(c/errno)`.
- **Owners**, after C++'s `unique_ptr`, `shared_ptr` and `weak_ptr`, for
  what the collector does not free: C memory, C handles, anything a deleter
  function releases. An owner runs its deleter once, and never on nil.
  - `(c/unique x)` or `(c/unique x deleter)` owns x alone; the deleter is
    `c/free` unless given. `@u` is x, or nil once the owner is empty.
    Closing it (`.close`, or the end of `with-open`, also on an exception)
    deletes x. `(c/move! u)` is a new owner of x, leaving u empty;
    `(c/disown! u)` returns x undeleted, leaving u empty; `(c/reset! u y)`
    deletes x and owns y, and `(c/reset! u)` owns nothing.
  - `(c/shared x)` or `(c/shared x deleter)` is the first shared owner of x,
    and `(c/share s)` another one. Each owner closes once (closing again
    does nothing, and `@s` is then nil); when the last one closes, the
    deleter runs. `(c/use-count s)` counts the owners. The count is updated
    atomically, so owners can be closed on any thread.
  - `(c/weak s)` refers to x without owning it. `(c/lock w)` is a new
    shared owner, or nil once x is deleted, and `(c/expired? w)` says
    which.

  ```clojure
  (with-open [buf (c/unique (c/malloc 4096))]
    (read-into @buf 4096))                        ; freed here, even on a throw

  (def db (c/shared (open-db "x.db") close-db))   ; closed after the last user
  (future (with-open [d (c/share db)] (query @d)))
  ```

  As in C++, scope ends ownership only where code says so (`with-open`
  here, a destructor there): an owner nobody closes keeps its value
  undeleted, because the collector does not run deleters. Values on the
  collector's heap need no owner, and freeing one by hand is not possible.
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
- **Threads**: C may call a callback from any thread. On the thread that
  called into C (`qsort`, tree walkers, event loops run in place) it runs as
  described above. A thread C started joins the runtime on its first call
  and stays registered until it exits. Such a call has no Clojure caller, so
  an exception there is printed to stderr and the callback returns 0. It
  also starts with no dynamic bindings.
- **Libraries**: exported functions also take and return `^pointer`, so a
  library can hand Clojure functions to its host as plain C function
  pointers and call the host's own (`test/libs/events`).

### Handles

A handle gives C a Clojure value as an opaque pointer that C may keep, as C
libraries keep user data: the value stays alive until the handle is
released.

```clojure
(c/defcallback ^void listener [^handle state ^long event])
(c/defn ^void add-listener "add_listener" [^pointer f ^pointer data])

(def on-event (c/callback listener (fn [state event] (swap! state conj event))))
(def h (c/handle (atom [])))       ; a cclojure.c.Pointer
(add-listener on-event h)          ; C calls back with the handle: state is the atom
(c/handle-value h)                 ; the atom
(c/release h)                      ; C must no longer use it
```

- **Functions**: `(c/handle x)` makes a new handle of x each time (x is not
  nil), `(c/handle-value h)` is its value, `(c/handle? h)` says whether h is
  a live handle, and `(c/release h)` releases it, as it does a callback.
  Using a released handle throws, and so does releasing it twice: a handle
  is never NULL or an aligned address, and a released one is told from the
  handles made later.
- **The `^handle` type** converts by itself, in `c/defn`, `c/defcallback`
  and library exports. A handle C receives (a `c/defn` argument, a
  callback's or an export's result) is new, and C owns it. A handle C
  passes in (a `c/defn` result, a callback's or an export's argument)
  stands for its value, and stays C's. nil is `NULL` both ways. C code
  written against `cclj.h` has `rt_handle_new`, `rt_handle_get` and
  `rt_handle_release`; the last needs no Clojure thread.
- **Cost**: a handle is a slot of a table the collector scans, taken and
  read under a lock. Handles nobody releases keep their values forever.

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
wrote out/libmathlib.a, out/mathlib.h and out/mathlib.pc
$ cc host.c $(PKG_CONFIG_PATH=out pkg-config --cflags --libs mathlib) -o host
$ cc -I out host.c out/libmathlib.a -lm -lpthread -o host     # the same, by hand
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
  `boolean` (`bool`), `pointer` (`void *`, e.g. a callback), `handle` and `String`. A `String` argument is a `const char *`
  that is copied, with `NULL` meaning nil. A `String` result is a malloc'd
  `char *` (any other value is converted with `str`) that the caller frees
  with `<prefix>_free`. `void` is allowed as a result. Exported functions
  must have one arity, no `&` rest arguments and no destructuring, and every
  parameter and the result need a hint. Anything else is a compile error.
- **Handles**: a `^handle` result gives the host any Clojure value as an
  opaque `<prefix>_handle`, which keeps it alive until the host calls
  `<prefix>_release_handle` (from any thread; releasing a released handle
  or `NULL` does nothing). The host passes it back as a `^handle`
  argument, which the function gets as the value; a released one makes the
  call fail. `NULL` is nil. The header declares both only if an export uses
  handles (`test/libs/handles`).
- **Initialization**: the first call runs the top-level forms of the
  library's namespaces, dependencies first. `<prefix>_init()` does it
  explicitly and returns -1 if they throw.
- **Errors**: if a call throws, it returns 0, 0.0, false or NULL, and
  `<prefix>_last_error()` describes the exception, e.g.
  `clojure.lang.ExceptionInfo: negative {:x -1}`. After a call that returns
  normally, `<prefix>_last_error()` returns NULL. The error is kept per
  thread.
- **Threads**: any thread may call the library, and calls run in parallel.
  A host thread joins the runtime on its first call and leaves when it
  exits. Clojure values leave the library only as handles, which the
  collector knows about. The first call
  initializes the library; calls made meanwhile from other threads wait
  for it.
- **Stack**: calls run on the calling thread's stack. A program gets a 512 MB
  stack, but a library call does not, so deep recursion needs a thread with a
  large stack.
- **Symbols**: only the API is exported. A static library is a single object
  in which every runtime and library symbol is local, so none can clash with
  the host's. A shared library is linked with an export list. Both contain
  only the code the API can reach.
- **Linking**: `<prefix>.pc` is a pkg-config file for the library: its
  header directory, the library and the system libraries it needs. For a
  static library, that means `-lm -lpthread` plus whatever `c/link` asked
  for, in the library or in its `deps.edn` dependencies. For a shared
  library on macOS, it also gives the rpath. The paths in it are absolute;
  move the library and its header together, then regenerate it.
- `--keep-c` also writes the generated C next to the library (`<prefix>_c/`).

On Linux, static libraries are made with `ld -r` and `objcopy`, and shared
ones with a version script. These paths are untested; the macOS ones are
tested.

Runtime environment variables:

| variable | effect |
| --- | --- |
| `CCLJ_STACK_MB` | stack size of the program thread (default 512) |
| `CCLJ_THREAD_STACK_MB` | stack size of threads made by `future`, `Thread.`, agents (default 64) |
| `CCLJ_GC_THRESHOLD_MB` | allocation between collections, fixed (default: adaptive, from 32) |
| `CCLJ_GC_MAX_BUDGET_MB` | the most the adaptive allocation between collections grows to (default 512) |
| `CCLJ_GC_VERBOSE` | log every collection to stderr |
| `CCLJ_GC_PROFILE` | at exit, print to stderr what the collections freed, by type (what the program allocates that dies young), and what was live at the last one |
| `CCLJ_GC_THREADS` | how many threads mark during a collection (default: one per core, up to 8; on macOS the performance cores) |
| `CCLJ_NO_GC` | disable the collector |
| `CCLJ_GC_STRESS` | collect every n allocations (for testing the collector) |

## Threads

Clojure code runs on real POSIX threads, in parallel:

```clojure
(def counter (atom 0))
(run! deref (for [_ (range 8)] (future (dotimes [_ 1000] (swap! counter inc)))))
@counter                                         ;; => 8000
(pmap slow-fn inputs)                            ;; f runs on several cores
(def p (promise)) (future (deliver p :done)) @p  ;; => :done
(deref (future (Thread/sleep 1000)) 10 :timeout) ;; => :timeout
(locking lock (swap! log conj x))
(dosync (alter from - 5) (alter to + 5))
(send agent + 1) (await agent)
(doto (Thread. #(println "hi")) (.start) (.join))
```

`examples/threads.clj` shows all of these in one runnable program. It counts
primes below 2,000,000, which takes about 500 ms on one core and 80 ms with
`pmap` on 10 cores:

```
clojure -M -m cclojure.main run examples/threads.clj
```

- **Supported**: `future`, `future-call`, `deref` with a timeout,
  `realized?`, `future-done?`, `future-cancel`, `promise`/`deliver`, `pmap`,
  `pcalls`, `pvalues`, `locking`, atoms (`swap!` retries with
  compare-and-set, as on the JVM), agents (`send`, `send-off`, `await`,
  `agent-error`, `restart-agent`), refs (`dosync`, `ref-set`, `alter`,
  `commute`, `ensure`), `java.lang.Thread` (`Thread.` with an optional
  name, `.start`, `.join`, `.isAlive`, `.setDaemon`, `.isDaemon`,
  `.getName`, `.getId`, `.interrupt`, `.isInterrupted`,
  `Thread/interrupted`, `Thread/currentThread`, which is the same object
  on every call; a new thread is a daemon when its maker is),
  interrupts (`Thread/sleep`, `.wait`, `.join` and `deref` of a future or
  promise throw InterruptedException; `future-cancel` interrupts the
  future's thread),
  `Object.wait`/`notify`/`notifyAll` inside `locking` (`.wait` releases a
  monitor held several times whole, as on the JVM, and takes an optional
  timeout in milliseconds), and
  `(.availableProcessors (Runtime/getRuntime))`.
- **Dynamic vars** (`^:dynamic`) have thread-local bindings, as in Clojure.
  `binding` binds them in the current thread only. `future`, agent
  actions and `bound-fn` carry the bindings of the thread that created
  them. A plain `Thread` starts with none. `set!` changes the current
  thread's binding, and throws outside `binding`. `with-redefs` and
  `alter-var-root` change the root, which all threads see. `binding` a
  var that is not dynamic is a compile error.
- **Lazy sequences and delays** are computed once even when several threads
  force them at the same time. The others wait for the result.
- **Garbage collection** stops all threads. Each thread allocates from its
  own pages without locking. Generated code checks for a pending collection
  at every function entry and `recur`. A thread that is sleeping, waiting
  (`deref`, `await`, a lock) or inside a C function does not hold a
  collection up: it saves its registers and is scanned where it stopped.
- **C calls** made with `c/defn` run outside the runtime, so other threads
  keep running and collecting while one blocks in C. Functions with a
  `^value` parameter or result are the exception, since they may use the
  runtime.

## Protocols and types

`defprotocol`, `defrecord`, `deftype`, `reify`, `extend-type`,
`extend-protocol` and `extend` work as in Clojure:

```clojure
(defprotocol Shape
  (area [this])
  (describe [this] [this prefix]))

(defrecord Circle [r]
  Shape
  (area [_] (* 3.14159 r r))
  (describe [this] (describe this "circle"))
  (describe [_ prefix] (str prefix " r=" r)))

(extend-protocol Shape
  String (area [s] (count s)) (describe [s] s)
  nil    (area [_] 0)         (describe [_] "nothing"))

(area (->Circle 2))        ;; => 12.56636
(map area ["abc" nil])     ;; => (3 0)
```

- **Records** are maps with a type: `get`, `assoc`, keyword lookup,
  destructuring, `seq`, `into` and friends work. `assoc` keeps the type,
  and `dissoc` of a field gives a plain map. A record is `=` to a record of
  the same type with equal fields, never to a plain map. It prints as
  `#app.core.Circle{:r 2}`. `->Circle`, `map->Circle`, `(Circle. 2)`,
  `record?`, `instance?` and `(.-r c)` work, and `(type c)` is `Circle`.
- **`deftype`** makes a type with fields and no map behaviour. Fields are
  read in method bodies by name or with `(.-field x)`. They can't be
  mutable.
- **`reify`** makes an object whose methods close over the locals where it
  is created.
- **Extending**: protocols can be extended to records and types, to `nil`,
  to `Object`, and to the classes and interfaces built-in values have on
  the JVM. Examples are `String`, `Long`, `Double`, `Keyword`,
  `clojure.lang.IPersistentMap`, `clojure.lang.IPersistentVector`,
  `clojure.lang.ISeq`, `java.util.Map`, `clojure.lang.Atom` and exception
  classes. Dispatch tries the value's own class, then its interfaces, then
  `Object`, as on the JVM. `satisfies?` and `extends?` work.
- **Java interfaces**: a `deftype`, `defrecord` or `reify` can implement
  the interfaces Clojure's own collections and references are built on,
  and the core functions call their methods, as on the JVM:
  - `ILookup` (`valAt`), `Counted`, `Seqable`, `IPersistentCollection`
    (`cons`, `empty`, `equiv`), `Associative`, `IPersistentMap`
    (`assocEx`, `without`), `IPersistentSet` (`disjoin`, `contains`,
    `get`), `IPersistentStack`, `IPersistentVector`, `IPersistentList`,
    `ISeq` (`first`, `next`, `more`), `Indexed`, `Reversible`, `Sorted`
    (`subseq` and `rsubseq` work on the type), `Sequential` and
    `MapEquivalence`.
  - `IFn`, `IDeref`, `IPending`, `IAtom`/`IAtom2` (`swap!`, `reset!` and
    `compare-and-set!` call them), `IMeta`/`IObj`, `IHashEq`,
    `IReduceInit`/`IKVReduce` (`reduce` and `reduce-kv` call them),
    `Comparable` (`compare`, `sort`), and `Object` (`toString`, `equals`,
    `hashCode`).
  - `java.util.Map`, `Set`, `List`, `Collection`, `Iterable` and
    `Iterator` are accepted, and their methods kept but unused.
  - `Runnable`, `Callable`, `AutoCloseable`, and of `java.util.function`
    `Supplier`, `Function`, `BiFunction`, `Consumer`, `BiConsumer` and
    `Predicate`, and `java.util.Comparator`: their methods are called by
    name (`(.get supplier)`).

  Interfaces may be named in full or by their simple name. `map?`, `set?`,
  `sorted?`, `seq?`, `counted?` and the other predicates follow from them.
  A map or set type prints as Clojure's do. A type with no `equiv` or
  `equals` is compared as the map, set or sequence it is.
  `(.valAt x k)` and the other interface methods can be called directly.
  An interface not in this list is a compile error.
- **Dispatch** is cached per protocol and type. A call costs about 6–8 ns;
  a plain function call with a map lookup costs about 5 ns, and the JVM
  2–3 ns. Extending a protocol while other threads call it is safe.

`test/programs/22_protocols.clj` and `23_collection_types.clj` cover all
of this and print the same as JVM Clojure.

**Sorted collections** (`sorted-map`, `sorted-map-by`, `sorted-set`,
`sorted-set-by`, `subseq`, `rsubseq`) are deftypes over a persistent AVL
tree, written in the prelude with the interfaces above. They are
`clojure.lang.PersistentTreeMap` and `PersistentTreeSet`, `=` to hash maps
and sets with the same contents, and hash as those do. A comparator may
return a number or a boolean, as on the JVM. They are 2–3× slower than
the JVM's. Building a 200,000-entry map takes 215 ms there and 100 ms on
the JVM; reading it all back takes 54 ms and 50 ms.

## Testing with clojure.test

```
bin/cclj test                          # the *_test.clj and *_test.cljc files under test/
bin/cclj test test/app/core_test.clj   # one file
bin/cclj test -n app.core-test         # one namespace
```

This compiles the test namespaces, and what they require, into one native
program and runs it; the exit status is 1 if a test fails. Sources are found
as for `build`: `--src DIR`, or `deps.edn` (with `-A:alias` for the aliases
tests need).

`clojure.test` is available to any program: `deftest`, `is` (with `thrown?`,
`thrown-with-msg?`, `instance?`), `are`, `testing`, `use-fixtures`,
`with-test`, `test-ns-hook`, `run-tests` and the other functions that run
tests, `report` and `do-report`, and assertions of your own as methods of
`assert-expr` (evaluated by the compiler, like macros). The reports read as
on the JVM. The differences:

- A test is a value that runs when called, and `#'a-test` is the var
  holding it: its `meta` (the value's) has `:name`, `:ns` (a symbol),
  `:file`, `:line`, `:test` and the metadata of the name. `test-vars` and
  `report`'s `:var` work with it.
- The tests of a namespace run in the order they are defined.
- An error shows the exception, its data and its causes, without a stack
  trace. Its line is the assertion's or, for an exception outside any
  assertion, the `deftest`'s.
- One namespace that does not compile stops them all; `-n` picks others.

## What is supported

- Special forms: `def`, `if`, `do`, `let`, `loop`/`recur`, `fn` (multi-arity,
  variadic, named), `letfn`, `quote`, `throw`, `try`/`catch`/`finally`, `var`,
  `set!`.
- Full destructuring (vectors, maps, `:keys`/`:strs`/`:syms`, `:or`, `:as`,
  `&`, nesting) in `let`, `fn`, `loop`, `doseq` and `for`.
- Macros: `defmacro` (macro bodies run on the JVM at compile time; see
  [Macros](#macros)) and the usual core macros: `when`, `cond`, `case`,
  `condp`, `->`, `->>`, `as->`, `some->`, `cond->`, `if-let`, `when-let`,
  `doseq`, `for` (including `:let`, `:when` and `:while`), `dotimes`, `while`,
  `lazy-seq`, `delay`, `with-out-str`, `time`, `assert`, `binding`,
  `with-redefs`, `locking`, `future`, `dosync`, `bound-fn`,
  `defmulti`/`defmethod`, and protocols and types (see
  [Protocols and types](#protocols-and-types)).
- Data: 63-bit integers (fixnums) with boxed 64-bit overflow, and
  `ArithmeticException` on overflow just like Clojure; BigInt and BigInteger
  (`1N`, `+'`, `*'`, ...), BigDecimal (`1.5M`, `with-precision`), their
  arithmetic methods; doubles; ratios;
  strings (UTF-8); characters; keywords; symbols; lists; vectors; hash maps
  (small array maps keep insertion order, larger ones are a HAMT); hash sets;
  lazy sequences; atoms; volatiles; delays; transducers; futures, promises,
  agents and refs (see [Threads](#threads)).
- About 300 `clojure.core` functions, plus `clojure.string`, `clojure.set`,
  `clojure.walk`, `clojure.edn` and most of `clojure.java.io`.
- `clojure.edn/read-string` and `read` (from a `PushbackReader`, one form at
  a time), with `:readers`, `:default` and `:eof`, `#inst`, `#uuid` and the
  JVM reader's error messages. `1N`, `1.5M` and integers
  beyond 64 bits read as BigInt and BigDecimal.
- `print-method`: methods for your own types, built-in classes and
  interfaces are used by everything that prints, at any depth.
- Class names as values: `(= String (class x))`, `(defmethod size String
  [s] ...)`. As on the JVM, they are what `class` returns; here that is a
  symbol, and multimethods don't look at superclasses (`print-method`
  does).
- `java.util.Date` as what `#inst` reads: `(Date.)`, `(Date. ms)`,
  `.getTime`, `inst?`, `inst-ms`, printing and comparing.
- Regular expressions with `java.util.regex`'s syntax and matching rules,
  by the runtime's own backtracking engine (`regex.c`): lazy and possessive
  quantifiers, atomic groups, lookahead and lookbehind, backreferences, named
  groups, inline flags, `\b`, `\G`, `\Q…\E`, class intersection, `\p{…}`
  with the JVM's Unicode tables, and its error messages. `re-matcher`,
  `re-groups` and the `Matcher` methods (`.find`, `.group`, `.start`,
  `.end`, `.matches`, `.lookingAt`, `.region`), `Pattern/compile` with flags,
  `Pattern/quote`. Replacement strings take `$1` and `${name}`.
- Primitive arrays: `byte-array` … `double-array`, `aget`/`aset`/`alength`,
  `aclone`, `areduce`/`amap`, `System/arraycopy`, `java.util.Arrays`'
  `copyOf`/`copyOfRange`/`fill`/`equals`. `byte`, `short`, `int`, `char` and
  `float` check their range as Clojure does; `unchecked-*` wrap, at 64 bits
  and (`unchecked-add-int`, ...) at 32.
- I/O as `java.io` has it: input and output streams, readers and writers
  (UTF-8, UTF-16 with its LE and BE, ISO-8859-1, US-ASCII), `File` with its
  methods (`.exists`, `.mkdirs`, `.listFiles`, `.delete`, ...),
  `File/createTempFile`, `Files/createTempDirectory` (a `Path` is the
  `File`), `System/getProperty` for what has a meaning here (others are nil), `FileInputStream`,
  `ByteArrayOutputStream`, `StringWriter`, buffered and pushback streams;
  `slurp`/`spit` take a stream or a file; `with-open` closes them, and a
  `deftype` or `reify` with `AutoCloseable`'s `close`; `*out*`,
  `*err*` and `*in*` can be rebound. Shutdown hooks
  (`.addShutdownHook (Runtime/getRuntime)`) run at exit.
- Transients change in place: a dropped result of `conj!` counts, as on the
  JVM, and using one after `persistent!` throws. A vector's operations are
  O(1); a map's or set's cost what the persistent ones do.
- `java.util.UUID`: `#uuid` literals, `uuid?`, `random-uuid`,
  `parse-uuid`, `(UUID. msb lsb)`, `UUID/randomUUID`, `UUID/fromString`,
  `UUID/nameUUIDFromBytes` and the bits' getters, printing, hashing and
  comparing as on the JVM.
- `java.security`/`javax.crypto` as functions on byte arrays (`crypto.c`):
  `crypto-digest*`, `crypto-hmac*`, `crypto-equal?*`, `crypto-aes-gcm*`,
  `crypto-pbkdf2*`, `crypto-generate-key*`, `crypto-random-bytes*`,
  `crypto-random-long*`, `crypto-blowfish*` (with `crypto-blowfish-key*`),
  `crypto-modpow*`, `crypto-prime*`, with the JDK's algorithm names and
  exceptions.
- Host objects, for libraries that model a JVM class in Clojure:
  `(host-object* "java.time.Instant" payload)` is `=` to another of its
  class with an `=` payload, hashes and `compare`s by the payload, and
  `(register-host-class!* cls {:str f :print f :compare f :inst-ms f})`
  gives its class `str`, printing, a comparator and `inst?`/`inst-ms`.
- Java classes written in Clojure: the ones above and, from the prelude,
  `CountDownLatch`, `TimeUnit`, `AtomicLong`, `AtomicInteger`,
  `AtomicBoolean`, `AtomicReference`, `java.util.Random` (a seed draws what
  it draws on the JVM), `Base64`, `HashMap`, `ConcurrentHashMap`,
  `ConcurrentSkipListMap`, `ArrayList`, `LinkedBlockingQueue`,
  `PriorityQueue` (the JDK's heap: equal elements leave in its order),
  `ReentrantLock`, `WeakHashMap` (one that forgets all past 4096 entries),
  `Properties`, `ThreadLocal`, `RandomAccessFile`, of `Files` `copy`,
  `move`, `write`, `exists`, `readAllBytes` and `createTempDirectory`;
  `MessageDigest`, `Mac`, `SecretKeySpec`, `SecretKeyFactory` (PBKDF2) with
  `PBEKeySpec`, `SecureRandom`, `KeyPairGenerator` (RSA) and `Cipher`
  (`Blowfish/ECB` and `RSA/ECB/NoPadding`, whole messages by `doFinal`; no
  other) over the functions above. There are no virtual threads: `Thread/startVirtualThread` starts a daemon thread. A
  library adds its own at the top level of a namespace:

  ```clojure
  (java-class* java.time.LocalDate
    {:static {of local-date, EPOCH epoch-date}    ; LocalDate/of, LocalDate/EPOCH
     :methods {plusDays plus-days}                ; (.plusDays d 1) => (plus-days d 1)
     :instance local-date?})                      ; or :type, a deftype; else host objects
  ```

  Code compiled after the form can use the class by its Java name. `:new`
  would name the function that `(LocalDate. ...)` calls. A type the program
  defines goes before a Java class of the same simple name. A namespace
  that imports or names a class another namespace of the program declares
  so depends on that one, as if it required it (unless that one requires
  it): code written for the JVM, which imports `java.time` and requires
  nothing more, compiles after the library that gives the class. A
  library's resource `cclojure/java-classes.edn`, a map from the names of
  classes to the namespaces that declare them, brings such a namespace into
  a program that names the class and does not otherwise load it.
- `(Class/forName name)` finds the classes above, the exceptions, those of
  `java-class*` forms compiled before it, and, when the name is a literal,
  the program's own types; any other is a `ClassNotFoundException`, so the
  usual test for a driver on the classpath works.
- `clojure.java.shell/sh`, `Throwable->map` (with an empty `:trace`), and
  `clojure.java.io/resource`: a file under a directory of
  `$CCLJ_RESOURCE_PATH` (`:`-separated), then under `resources/` beside the
  executable. `cclj run` and `cclj test` put the directories and jars of the
  `deps.edn` classpath on that path, and `cclj build --resources` copies
  their files (but sources and classes) into that `resources/`.
- `hash` gives Clojure's numbers (Murmur3), and `.hashCode` Java's, so hash
  maps and sets have the order they have on the JVM, and what is stored or
  shared out by a hash can be used from both. What hashes by identity there
  (functions, atoms, plain `deftype`s) does here too. The class of
  `register-host-class!*` may give a `:hash` for its objects.
- Metadata on collections, symbols, functions and records, kept by the
  functions that keep it in Clojure.
- Java interop for the common cases: `Math/*` (the last digit of `sin`,
  `cbrt` and the like is the C library's; `StrictMath/log` is Java's),
  `System/*`, the statics of `Long`, `Integer`, `Double` and `Character` for
  parsing, bits and digits, string methods such as `.toUpperCase`,
  exception constructors (`(Exception. "msg")`, `(Exception. "msg" cause)`),
  `ex-info`, `instance?` on common classes and interfaces, `StringBuilder` (`.append`,
  `.length`, `.setLength`, `.toString`, `str`), and `line-seq` over `*in*`
  or a `clojure.java.io/reader`.
- Exceptions are named by their JVM classes, and `catch` follows the JVM's
  class hierarchy: `(catch java.io.IOException e ...)` catches a
  `FileNotFoundException` or a `ConnectException`, `(catch
  IllegalArgumentException e ...)` a `NumberFormatException`. The runtime
  knows the classes of `java.lang`, `java.io`, `java.nio`, `java.net`,
  `java.util.concurrent`, `java.time` and `java.sql` that programs commonly
  throw and catch; any other class is a `RuntimeException` (an `Error` if
  its name ends so). `(make-exception* "java.net.ConnectException" msg
  cause)`, `(exception-instance?* e "java.io.IOException")` and
  `(exception-class* e)` do the same with a class named at run time.

Printing follows Clojure: `pr`, `prn`, `println`, `str` and `format` produce
the same text the JVM does (double formatting, `##Inf`, string escapes, map
punctuation). The test suite checks this. `format` has the conversions `d f e g x o s c b n`
with their flags, widths, precisions and argument indexes (`%2$s`, `%<s`),
and rounds as `java.util.Formatter` does; no dates (`%t`).

### Macros

A macro runs on the JVM when the program is compiled. As on the JVM, its
body may call the functions of its own namespace and of the namespaces that
namespace requires: each program namespace has a twin namespace on the
compiler's JVM, and when a macro is defined or expanded, the definitions
(`def`, `defn`, `declare`, ...) it can see are evaluated there first. A
program without macros evaluates nothing. A definition that cannot run on
the JVM (one using `cclojure.c`, say) is skipped; only a macro that calls
it fails, and its error names what could not be evaluated. Definitions run
with `*out*` and `*err*` discarded and an empty `*in*`.

## Not supported

- General Java interop (C interop is the native equivalent; see "Calling
  C"), including Java interfaces in `deftype`, `defrecord` and `reify`
  beyond Clojure's own (see [Protocols and types](#protocols-and-types));
  `definterface`, `proxy`, `gen-class`.
- Mutable `deftype` fields (`^:volatile-mutable`); use an atom.
- core.async, executors and most of the rest of `java.util.concurrent`.
- `eval`; `read-string` reads data as `clojure.edn` does, not code (`'x`,
  `#()`, `@x`).
- Parts of `java.math`: prime tests and random BigIntegers, `sqrt`, the
  `...ValueExact` methods. A `RoundingMode` is a symbol (`'HALF_UP`) and a
  `MathContext` a vector (`[10 HALF_UP]`), though both are written as on the
  JVM.
- Primitive vectors: `vector-of` makes a plain vector.
- `clojure.test.junit` and `clojure.test.tap`; stack traces, so also in test
  reports (see [Testing with clojure.test](#testing-with-clojuretest)).
- Metadata of vars, namespaces, atoms and the empty list `()`. A var's
  metadata is its value's, plus `:name` and `:ns`; namespaces do not exist
  at runtime; atoms and `()` give none. `alter-meta!` and `reset-meta!`
  return the metadata they would have set, and keep nothing.
- `*print-length*`, `*print-level*`, `*print-meta*` and friends can be
  bound, but printing ignores them.
- Loading code at runtime: `require` and `use` must be top-level forms with
  quoted literal specs, and are resolved at compile time; `load` only at
  top level with literal paths (see
  [Programs with several namespaces](#programs-with-several-namespaces)),
  `requiring-resolve` of a run-time symbol only among the namespaces in the
  program; `load-file` and `in-ns` are not supported.

Behavioural differences from the JVM:

- Hash sets, and hash maps with more than 8 entries, iterate in a different
  order.
- A string is UTF-8 inside, its characters code points. The two halves of a
  surrogate pair become one character where they meet (`(str \uD83D \uDE00)`,
  a `StringBuilder`, a writer); a half alone is written as `?`, as in Java.
- `count` and `subs` on strings work on Unicode code points; Java uses UTF-16
  units, so results differ only for characters outside the BMP. Regex match
  offsets count code points too, and an empty match never falls between
  the two halves of a surrogate pair.
- A namespace is its name, a symbol: `*ns*` is the one the code is in, and
  `ns-name` and `the-ns` return the symbol.
- `eduction` gives a sequence, computed once, not a reducible that runs
  its transducers again each time it is reduced.
- `#'x` is a var: `var?`, `deref`/`var-get` (this thread's binding of a
  dynamic one), calling it, `=` and printing (`#'ns/x`) work as on the JVM.
  It is made where `#'x` is written, so `identical?` on two of them is
  false.
- Thread-local bindings are keyed by the var's name: `get-thread-bindings`
  returns a map of symbols, and `with-bindings` takes such a map (not one
  keyed by `#'vars`).
- Transactions (`dosync`) never retry: they run one at a time under a global
  lock, so `commute` is the same as `alter`. Refs are consistent, but
  transactions do not run in parallel.
- Agents run their actions on a thread started for the purpose, not a pool;
  `await-for` ignores its timeout, `agent` takes no options and
  `future-cancel` does not interrupt the thread, it only drops its result.
- Calls in tail position are jumps, so recursion through them, self or
  mutual, runs in constant stack at any depth, where the JVM throws
  `StackOverflowError`. Not in a `--debug` build, which keeps every frame
  for its stack traces, and not inside `try`, whose handler runs after the
  call.
- Futures and agent threads do not keep the program alive: it ends when its
  top-level forms are done, after waiting for every started non-daemon
  `Thread`, as the JVM does. (On the JVM, idle future and agent threads
  delay exit by up to a minute unless the program calls `shutdown-agents`.)

## How it works

```
source ──read──▶ forms ──macroexpand──▶ ──analyze──▶ AST ──emit──▶ C ──cc──▶ executable
                                                                  ▲
                                         runtime (cclj.h, *.c) ───┘
```

| file | role |
| --- | --- |
| `src/cclojure/compiler.clj` | finds and reads the namespaces of a program, compiles them and the library modules, drives `cc` and `ar` |
| `src/cclojure/deps.clj` | resolves `deps.edn` through the Clojure CLI into source roots and library cache keys; extracts jars |
| `src/cclojure/macros.clj` | destructuring, `fn`/`let`/`loop`, `doseq`/`for`, `case`, `binding`, ...; a whitelist of simple `clojure.core` macros is expanded by the host |
| `src/cclojure/analyzer.clj` | forms → AST; unique C names for locals, closure conversion, recur targets |
| `src/cclojure/types.clj`, `versions.clj`, `escape.clj` | what is known of values when compiling: their types, the functions calls reach and what they return, and which values stay in their frame |
| `src/cclojure/emit.clj` | AST → C, one module (and header) per namespace |
| `src/cclojure/prims.clj` | the core functions implemented in C, with their arities |
| `resources/cclojure/prelude.clj` | the rest of `clojure.core` (and `clojure.set`, `clojure.walk`, ...), written in Clojure; compiled into `clojure_core.c`/`.h` etc. |
| `resources/cclojure/lib/` | namespaces compiled only into programs that require them: `clojure.test`, whose macros are in `src/cclojure/test_macros.clj` |
| `resources/cclojure/runtime/` | the C runtime: `cclj.h`, `gc.c` (collector, thread registry), `core.c`, `num.c` (the numeric tower: longs, ratios, BigInt, BigDecimal), `coll.c`, `str.c`, `ffi.c` (C interop), `thread.c` (futures, agents, refs, bindings), `proto.c` (protocols, types), `edn.c` (the EDN reader, dates), `jdk.c` (statics of `Math`, `Long`, `Double`, `Character`, Base64) |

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
  are compiled as jumps (`rt_tailcall`, `musttail`), as is `apply` in tail
  position (`rt_apply_tail`). A frame value (see below) that the call does not
  read is cleared first; a call that reads one stays a call. A version of a
  function for direct calls (whose C signature differs) leaves the jump to the
  C compiler.
- **Exceptions** use `setjmp`/`longjmp` with a handler stack; catch clauses
  match by class name along a table of the JVM exception hierarchy
  (`core.c`).
- **Garbage collection** is mark & sweep, conservative and non-moving. Small
  objects live in size-classed 64 KiB pages with mark and allocation bitmaps,
  so a sweep just copies bitmaps. A thread claims a run of free slots (up to
  2 KiB, marked allocated and zeroed at once), and an allocation of a size
  known when compiling is an inline pointer bump through it; the runtime's
  thread pointer is read inline too (on Apple arm64 from the thread's
  pthread data, once per function). Marking runs on several threads (by
  default one per core, up to 8; on macOS the performance cores), which
  share work through a pool, and it prefetches each object before scanning
  it. Objects that hold no pointers (strings, primitive arrays, boxed
  numbers, big integers) are marked but never scanned. A page lookup is a
  two-level table indexed by address. Roots are the program stack and the
  program's global and constant tables, and every thread's stack and
  registers (see [Threads](#threads)). Two measures keep lazy sequences from
  being retained by stale stack slots: callees clear their argument arrays
  (a form of locals clearing), and tail calls drop the caller's frame. A
  pipeline like `(reduce + (map f (filter p (range N))))` runs in constant
  memory.
- **Generic arithmetic** (`+`, `-`, `*` on values of unknown type) has
  inline paths for two fixnums and for doubles mixed with fixnums, and
  boxing a double is an inline allocation. Generic `-` is the JVM's generic
  minus, `x + (- y)`: `(- x Long/MIN_VALUE)` overflows and `(- -0.0 0)` is
  `0.0`, while typed longs and doubles subtract, as the JVM's primitive
  minus does.
- **Numbers and booleans in C types.** A type inference
  (`src/cclojure/types.clj`) finds the values of a function known to be
  longs, doubles or booleans: literals, `^long` / `^double` parameters,
  the results of arithmetic and comparisons on them, and loop locals every
  `recur` keeps the type of. Those live in `int64_t`, `double` and `bool`
  C variables, the arithmetic is C's, and a test like `(< i n)` is a C
  comparison. A double then costs no allocation, and the C compiler
  optimizes the loop as it would C. Values are boxed only where they meet
  generic code: an argument to another function, a collection, the
  function's result. The rules follow Clojure's: long op long is a long
  (overflow throws), a double in it makes a double, `(/ 1 2)` is a ratio
  so `/` of two longs stays generic, and `(= 1 1.0)` is false. Where the
  generic operation would throw or do something special (overflow,
  division by zero, a value out of range) it is called instead, so the
  result or exception is the same.
  Setting `CCLJ_NO_TYPES=1` while compiling turns this off, and what
  follows.
- **Direct calls.** A call whose function is known when compiling calls a
  version of it (`src/cclojure/versions.clj`): a C function with one C
  parameter per argument, compiled for the types the call has, e.g.
  `(dist 0.5 1.5 x 2.0)` with `x` a double calls a `dist` taking four
  `double`s. Known are the functions a `defn` of the same namespace
  defines, a `let` or `letfn` binds, and a function's own name in it. C can
  then inline the call. One whose arguments have no known type gets a version
  if it is small, or its result is typed.
  - **Results.** A version returns a C `int64_t`, `double` or `bool` when all
    its branches give that type, recursion included: `(fib (- n 1))` of a
    long is a long, as the type of its other branch and of `+` say. The
    result is then not boxed, and what is computed from it is typed too.
  - **Redefinition.** A var can be given another function, which returns
    anything. The whole program is analyzed before C is written, so the
    compiler knows the vars it may happen to: those it takes as a value
    (`#'f`, so `with-redefs` and `alter-var-root` too), sets, or defines
    twice, and every public one if it looks vars up at run time (`resolve`,
    `ns-publics`, ...). A call of one checks that it still holds that
    function, otherwise calls what it holds, and its result is a generic
    value. So does every call of a `defn` in a library from `deps.edn`,
    which is compiled once for all programs, and in `clojure.core`.
  - **Tail calls** stay jumps: C makes them so in a version whose frame
    nothing points into. A function that makes a call in tail position and
    has an array, a frame value or a `try` gets no version for arguments of
    no known type.
- **Keyword lookups.** `(:k m)`, `(get m :k)` and so `{:keys [k]}` are not
  calls but a lookup, which compares addresses in a small map or a record:
  keywords are interned.
- **Values that never leave their function live in its frame.** An escape
  analysis (`src/cclojure/escape.clj`) looks at each closure, vector
  literal and map literal with constant keys that a function binds with
  `let`. When every use of it is one that cannot keep it, it is built in
  the function's C frame instead of the heap, and goes away with the
  frame, as a C++ object owned by a `unique_ptr` in that scope would.
  The uses that cannot keep it are: being bound to another local, being
  tested by `if`, being called (`(f x)`, `(v 0)`, `(m :k)`), being the
  map of `(:k m)`, and being the collection of `nth`, `get`, `count`,
  `contains?`, `first`, `empty?` and the type predicates. Any other use
  counts as escaping: returning it, passing it to a function (which could
  keep it), putting it in a collection or a closure, `recur`, `throw`,
  `def`. So `(let [[a b] [x y]] ...)`, `(let [{:keys [a]} {:a x}] ...)`
  and local helper functions that are only called, never passed on, cost
  no allocation. The frame is scanned with the stack, so what these values
  hold stays alive. Before a tail call, the frame's values the call does
  not use are cleared, so the frame keeps nothing alive while the call
  runs. Setting `CCLJ_NO_STACK=1` while compiling turns this off.
- **Programs run on a thread with a large stack** (512 MB reserved). Stack
  overflow is reported as `StackOverflowError`.

Example output for `(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))`,
the version that `(fib 30)` calls:

```c
static int64_t fn_fib_4778__s1(V self, int64_t n_4779) {
  (void)self;
  RT_POLL();
  arity_4780: ;
  bool n_t19 = (n_4779 < INT64_C(2));
  if (n_t19) {
    return n_4779;
  } else {
    int64_t n_t20 = rt_l_sub(n_4779, INT64_C(1));
    int64_t v_t21 = fn_fib_4778__s1(self, n_t20);
    int64_t n_t22 = rt_l_sub(n_4779, INT64_C(2));
    int64_t v_t23 = fn_fib_4778__s1(self, n_t22);
    int64_t n_t24 = rt_l_add(v_t21, v_t23);
    return n_t24;
  }
}
```

## Tests

```
clojure -M:test                 # build and run every program in test/programs
clojure -M:test 03 strings      # only tests whose name contains an argument
clojure -M:test --debug         # the same programs as --debug builds
clojure -M:test --release       # ... as --release builds
clojure -M:test --sanitize      # ... as --sanitize builds (not test/libs, debug/crash)
clojure -M:test --regen         # regenerate expected output with JVM Clojure
CCLJ_GC_THRESHOLD_MB=1 clojure -M:test   # same, with very frequent collections
```

Each test is a Clojure program: a `.clj` file, or a directory holding a
multi-namespace program whose entry namespace is in `main.clj`
(`test/programs/16_namespaces`). Its expected output in `test/expected` is
what the same program prints on the JVM (`test/jvm-run.clj`), so the suite
checks the compiled program against real Clojure. Programs using C interop
(`17_c_interop`) can't run on the JVM, nor can those with the line
`;; test: native only` (`55_tail_calls`, which recurses deeper than a JVM
stack allows): their expected output is written by hand, and `--regen`
skips them. One with `;; test: not with --debug` is skipped by `--debug`,
and one with `;; test: not with --sanitize` by `--sanitize`. A directory with a `deps.edn` is a project
(`21_deps`): its entry is `src/**/main.clj`, and its libraries come from
that `deps.edn`. Other tests ignore the repository's own `deps.edn`.

Each directory in `test/libs` is a C library and a C host program
(`host.c`) that uses it. Each library is built both static and shared, and
the host's output must match `expected.out`. The host is linked with the
flags of the library's `.pc` file. `test/libs/counter` covers
every C type, errors, state across calls, and 4 host threads allocating
heavily through the library, in parallel.

### Fuzzing against the JVM

```
clojure -M:fuzz                    # 100 random programs of up to 40 expressions
clojure -M:fuzz -n 500 --forms 60  # more, longer
clojure -M:fuzz --seed 42          # the same programs as an earlier run
clojure -M:fuzz --sanitize         # built with --sanitize (or --release)
```

`test/cclojure/fuzz.clj` generates random programs with test.check:
typed expressions over arithmetic (overflow, division by zero, bit
operations, BigInt, ratios, doubles), strings, collections, transients,
lazy seqs, `let`, `fn`, `loop` and hashing. Each expression prints one
line, its value or the class of the exception it threw. The fuzzer
evaluates them on the JVM and compiles them with cclojure, and the two
outputs must be equal. It stops at the first program where they differ,
shrinks it to a small one, prints it, and writes it with both outputs to
`fuzz-failures/seed-<seed>.clj` (`.expected`, `.actual`). Expressions the
JVM cannot compile are the generator's mistakes and are skipped. Doubles
print as the JVM running the fuzzer prints them: JDK 19 changed
`Double.toString` to the shortest form, which cclojure follows.

## Benchmarks

`bench/programs` holds benchmarks of the compiled code, one program per
area: numbers, sequences, collections, strings, dispatch (protocols,
multimethods, closures, exceptions), the collector and concurrency. Run them
with every change:

```sh
clojure -M:bench                      # all programs, 3 runs each
clojure -M:bench seqs strings         # programs whose name contains an argument
clojure -M:bench --only "sort"        # benchmarks whose name contains it
clojure -M:bench --against main       # compare with the compiler at a git revision
clojure -M:bench --jvm                # compare with JVM Clojure, check results agree
clojure -M:bench --save base.edn      # write the results to a file ...
clojure -M:bench --baseline base.edn  # ... and compare with them later
clojure -M:bench --check              # exit 1 if anything got slower
clojure -M:bench --quick              # one short run, for a smoke test
```

A program defines `benchmarks`, a seq of `[name thunk]`. The runner appends
`bench/harness.clj` to it, which times each thunk after a warm-up and
prints the median, so the same file runs natively and on the JVM. Each
binary runs `--runs` times. A benchmark's time is the median over the runs,
shown with their range. For each program the runner also shows its build
time, the number of collections, their total and longest pause, and peak
memory.

`--against REV` builds the same programs with the compiler checked out at
REV (in a temporary git worktree) and runs the two binaries in turn, so
both see the same machine. A change is marked `SLOWER` or `faster` only
when the medians differ by more than `--threshold` percent (default 5) and
the ranges of the runs do not overlap. Results that differ, from the JVM's
or the other revision's, are listed too: a benchmark's result is part of
what it checks. A whole run takes about 5 minutes, twice that with
`--against`.

## Performance

Rough numbers on an Apple Silicon laptop, compared with JVM Clojure 1.12 after
warm-up within the same run:

| benchmark | native | JVM |
| --- | --- | --- |
| `(fib 30)` | 7 ms | 7 ms |
| a loop of double arithmetic calling a 4-argument `defn` (2M iterations) | 54 ms | 59 ms |
| Mandelbrot set, 300×300, up to 200 iterations | 17 ms | 18 ms |
| `(reduce + (map sq (filter odd? (range 3e6))))` | 64 ms | 46 ms |
| `(count (filter even? (range 1e6)))` | 12 ms | 19 ms |
| `(doseq [x (range 1e6)] ...)` | 12 ms | 12 ms |
| `(count (for [x (range 1e6) :when (odd? x)] (* x 2)))` | 16 ms | 8 ms |
| `(reduce + (for [x (range 1000) y (range 1000)] (+ x y)))` | 15 ms | 11 ms |
| `(frequencies (map #(mod % 1000) (range 1e6)))` | 70 ms | 67 ms |
| `(set (range 5e5))` | 75 ms | 86 ms |
| `(zipmap (range 2e5) (range 2e5))` | 34 ms | 34 ms |

Thread support costs about 10% here: per-thread state is reached through
thread-local storage, and functions check for a pending collection on
entry. Startup takes a few milliseconds.

Sequences are chunked as Clojure's are: `range`, a vector's seq, `map`,
`filter`, `keep`, `concat`, `mapcat`, `for`, `doseq`, `reduce`, `count`
and `nth` go 32 items at a time, and the chunk functions (`chunk-first`, `chunk-cons`, ...) are
there for code of its own. As on the JVM, taking the first item of
`(map f (range 100))` calls `f` on 32.

Transients change their hash maps and sets in place, as Clojure's do: a
node remembers the transient that made it, which alone may change it, and
any other node is copied once. Its nodes have room to grow, so a new key
usually goes in without a copy. `into`, `frequencies`, `group-by`, `mapv`,
`filterv`, `zipmap`, `set`, `update-vals` and `update-keys` build with
them.

## License

cclojure is released under the MIT license (see [LICENSE](LICENSE)), except
for `resources/cclojure/prelude.clj`.

The prelude, the part of `clojure.core` written in Clojure, contains code
adapted from [Clojure](https://github.com/clojure/clojure), Copyright (c)
Rich Hickey. It is distributed under the
[Eclipse Public License 1.0](https://opensource.org/license/epl-1-0/), as
Clojure is.

Programs and libraries built with cclojure contain the C runtime
(`resources/cclojure/runtime/`, MIT) and the compiled prelude (EPL 1.0).
If you distribute binaries, keep the MIT copyright notice with them (in
documentation is enough) and follow the EPL's terms for the prelude: say
that this part is under the EPL, and tell recipients where its source code
is available.
