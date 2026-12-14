# Regression tests

These tests lock what `sdfast` emits and what the four-bar example does,
without changing the generator.

CMake 3.21 or newer is required. The generator (`calc/`, `libs/`, `sdfast`) is built as ISO C17.

```
cmake -S . -B build -DCMAKE_BUILD_TYPE=Release
cmake --build build
ctest --test-dir build --output-on-failure
```

`SDFAST_WARNINGS_AS_ERRORS` defaults on, so that configure line builds the generator and `sdfast_tests` with `-Werror` or `/WX`. Generated `sdlib` and dynamics files are compiled by the tests and are not under that flag. Pass `-DSDFAST_WARNINGS_AS_ERRORS=OFF` to turn it off.

`-lc` writes `{basename}_defs.h` by default (the default set is `dish`;
the same name on every platform). `-ge` includes it as well. That header
is part of the C golden comparison. It is the only generated header: there
is no `sdlib.h`, and `sdlib.c` includes nothing. Size macros in the header
use the uppercased `-p` prefix (`SD_NQ`, `SD_NU`). Two models in one
program need distinct prefixes. The sphere build test compiles
`examples/c/sphere.c`, which includes the generated `sphere_defs.h` and
sizes state with `NQ` and `NU` (`SD_NQ` and `SD_NU`). The generated
directory is on the include path. It also compiles a small translation
unit that includes only that header. Both use the strict C17 warning set.
The generated `.c` files are compiled as strict C17 (`-std=c17 -Wall
-Wextra -Wpedantic -Werror`, or `cl /std:c17 /W4 /WX`).

`ctest` runs these tests:

| Test | What it checks |
| --- | --- |
| `sdfast_selfcheck` | The comparator itself (last-digit pass, 1e-6 fail, token fail) |
| `sdfast_golden` | C (`-lc`) and Fortran (`-lfortran`) for pend, fbar, and humpage, plus Order(N) fbar |
| `sdfast_numeric` | Build and run fbar, C and Fortran, and compare the trajectory |
| `sdfast_cpp` | C++20 generation against the C goldens, a strict compile, and fbar runs |
| `sdfast_build` | The older compile-the-examples driver |
| `sdfast_options` | Language and header messages (`-l`, `-gh`, the C default) |
| `sdfast_lang_extensions` | The language table and the declaration printer |

The example-compile test still builds every driver under `examples/`. Sphere is not executed: its driver reads stdin. The golden and numeric tests do not read those `.sd` files.

## Golden comparison

Each baseline directory holds the `.sd` that produced it (`fbar.sd`,
`pend.sd`, or `humpage.sd`). `sdfast` is run on that copy, not on
`examples/`, so a later edit of the examples does not move the baseline.
C is the generator's default language. The harness still passes `-lc` and
`-lfortran` explicitly.
The files it writes (`{basename}_dyn`, `{basename}_sar`, `{basename}_info`,
`sdlib`, and for C `{basename}_defs.h`) use those names on every platform
and are compared with `tests/golden/<lang>/<kane|ordern>/<model>/`. The
defs header is C only. `sdlib` is not stored per model. Across these
models the library is byte-identical after timestamp stripping; Kane
versus Order(N) differs only by the banner word `Kane's formulation`
versus `Order(N) formulation`. One copy per language lives in
`tests/golden/lib/` (`sdlib.c`, `sdlib.f`), taken from Kane fbar (`-lc` /
`-lfortran` `-ge` on that directory's `fbar.sd`). Every model's generated
library is compared to that copy after the banner is folded to
`FORMULATION`.

Models: Kane pend, fbar, and humpage, plus Order(N) fbar. The fbar numeric reference is `tests/golden/numeric/fbar_c_stdout.txt`.

Before compare, both sides are normalized:

- newlines become `\n`
- the absolute input path becomes the file name
- `Generated <date time> by SD/FAST` becomes `Generated TIMESTAMP by SD/FAST`
- the `sdgentime` value, and the `if (i != HHMMSS)` / `IF (I .NE. HHMMSS)` checks that compare the analysis file to that clock, become `TIMESTAMP`. The serial check (`sdserialno`, currently `10001`) is not a clock and is compared exactly
- `(sdfast <version> #<serial>)` becomes `(sdfast VERSION #<serial>)`.
  The version may contain digits, dots, and letters (`2.2`, `B.2.8`).
  The serial number is compared exactly
- the trailer `CPU seconds used` / `Memory used`, and each routine footer `Used N seconds CPU time` / `N additional bytes of memory`. Those byte counts are a host statistic (`BYTES_USED`, now always 0; it used to be an `sbrk` delta). The add/multiply/divide/assignment counts in that footer stay exact

The comparator then tokenizes the text. Whitespace only separates tokens, so a line wrap caused by a slightly wider literal does not fail by itself. Every other token must match exactly. Numeric literals (`1.5`, `.5`, `0D0`, `-9.8D0`, `1.25e-10`) compare by value:

- relative tolerance `1e-10`
- absolute floor `1e-12`

Fifteen-digit `printf` noise is about `1e-15` relative. `1e-10` is above glibc / macOS libc / MSVC CRT disagreement and below a `1e-6` relative edit, which fails. `1.25D0` and `1.25E0` are the same value. A renamed identifier fails.

The test forces `LC_ALL=C` so a comma decimal locale cannot rewrite constants.

## Numeric fbar run

`examples/c/fbarc.c` and `examples/fortran/fbar.f` are built against a fresh generate of the stored `tests/golden/c/kane/fbar/fbar.sd` and run with no stdin. Fortran is skipped when no Fortran compiler was found (MSVC). The C stdout is stored at `tests/golden/numeric/fbar_c_stdout.txt`. C, Fortran, and that reference are compared as sequences of numbers:

- relative tolerance `1e-3`
- absolute floor `1e-4`

The drivers only print about five or six digits (`%g` and `f12.5`). On Linux the C and Fortran listings differ by at most about `5e-6` absolute because of that rounding. This check is not a 15-digit lock; the golden source test is.

## C++20

`-lcpp` writes `{basename}_defs.hpp`, `{basename}_dyn.cpp`, and
`{basename}_sar.cpp`. There is no generated library header. Library
declarations live in `{basename}_defs.hpp`, the same place C puts them
in `{basename}_defs.h`. `-gl` or `-ge` writes only `{prefix}lib.cpp`
(default `sdlib.cpp`). That file includes no generated header.
`-p xx` names the library `xxlib.cpp`. Error state is the private
members `lasterr_` and `lastrou_`, each initialized to 0.
`sdseterr`, `sderror`, `sdprinterr`, and `sdclearerr` are class
methods. `sdprerrmsg` stays a library function with its C signature.
`sdvrot` stays a library function and reports a zero axis through
`int* lasterr` and `int* lastrou`. `{prefix}lib.cpp` has no
`#define`. There is no separate C++ golden
tree. `sdfast_cpp` generates the same four models as the C golden
test and compares the numerical code to those C files.

C instance names now end in `_` (`sdgtopo_`, `sdgstate_`, `sdgerror_`),
matching C++. The `#define` aliases are the same text in both languages
(`#define q (sdgstate_.q_)`). Fortran does not use these names.

C and C++ use the same block comments (`/* ... */`). The namespace
close is `} /* namespace sdfast */`. Those comment tokens are compared,
not stripped.

What the comparator checks strictly, after the usual timestamp and path
normalization:

- each function body, token by token, including comments and numeric
  literals
- the `sdgtopo_` and `sdginput_` initializer values (the C++ constructor
  against the C file-scope aggregates), comments included
- the dyn-file field aliases
- the info file

What it rewrites before that compare, so those differences are not
duplicated into a second golden:

- `std::span<T, E>(std::span(name).subspan(off).data(), E)` becomes
  `&name[off]`, which is what C prints for a `%R` argument, including
  offset 0
- `std::span<T, E>(std::span(name).data(), E)` becomes `name`, which is
  what C prints for a whole object
- `name.data()` becomes `name`
- a `[this]` lambda passed to `sdroot`, `sdvinteg`, or `sdfinteg`
  becomes the function it calls
- `if (sduforce) sduforce(*this, ...)` becomes `sduforce(...)`
- `#define` / `#undef` lines inside a function, and C's
  `static double step` local (C++ keeps that value in the member `step_`)
- C++ `sdvrot`'s first-error stores (`*lasterr = errnum` and
  `*lastrou = routine`) become `sdseterr(routine, errnum)`, the C call

`sdseterr`, `sderror`, `sdprinterr`, and `sdclearerr` are not compared.
C defines them in the library against `sdgerror_`. C++ defines them as
class methods. Signatures, class wrappers, `namespace sdfast`, and the
`std::function` callbacks are not part of that compare. The same test
checks those directly in the header and compiles every generated C++ file
as C++20 with `-Wall -Wextra -Wpedantic -Werror` (MSVC: `/std:c++20 /W4
/WX /EHsc`).

It then runs the four-bar model two ways. A C driver and a C++ driver,
both built with the C++ compiler so the math library matches, print 40
steps with `%.17g`. The text must match. A second C++ program steps two
`Fbar` objects interleaved, one of them with `sduforce` set, and checks
each against its own solo run.

## Regenerating the baselines

Do this on Linux with glibc and commit the result. It reruns `sdfast` on the `.sd` files already stored under `tests/golden/` and rewrites the outputs. It does not copy a new input from `examples/`. Other platforms should match within the tolerances, not rewrite the files.

```
cmake --build build --target update-golden
```

That runs `SDFAST_UPDATE_GOLDEN=1 sdfast_tests update`.

## MSVC

Fortran examples are skipped there because they use gfortran flags. Golden generation still runs, including Fortran source, which does not need a Fortran compiler. The C examples and the fbar C trajectory compile generated C with `cl /std:c17 /W4 /WX`.
