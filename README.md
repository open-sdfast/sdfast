# sdfast

SD/FAST is a symbolic multibody dynamics program. It reads a system
description and writes the equations of motion as source code you
compile and link with your own driver.

It was written by Dan Rosenthal, Michael Hollars, and Michael Sherman
at Symbolic Dynamics in the 1990s, sold by PTC through 2025, and
released under the Apache License 2.0 in 2026. Questions and problems
belong in GitHub Discussions and Issues.

The manuals in `doc/` predate the behavior described here: the default
language, the generated names, and the model header. This file matches
the program as it runs now.

## Build

CMake 3.21 or newer and a C17 compiler:

```
cmake -S . -B build
cmake --build build
ctest --test-dir build --output-on-failure
```

If you omit `-DCMAKE_BUILD_TYPE`, single-config generators (Makefiles,
Ninja, MinGW) use `RelWithDebInfo`. Generator and test-harness warnings
are errors unless you pass `-DSDFAST_WARNINGS_AS_ERRORS=OFF`. Generated
sources are not under that flag. `tests/README.md` describes the tests.

To build a model, compile your driver with the generated model files
and the numeric library, then link them. Generate that library once
per language and precision with `-gl`. `-ge` includes it; the default
`dish` set does not. The default prefix writes `sdlib.c` for C and
`sdlib.f` for Fortran. MSVC compiles it to `sdlib.obj`; gcc and clang,
including MinGW, compile it to `sdlib.o`.

## Usage

```
sdfast [options] [infile [basename]]
```

`infile` is the system description (`.sd`). `basename` is the stem of
the generated names. When you omit it, sdfast uses the input file's
stem. With no language option the output is C:

```
sdfast model.sd
```

That writes `model_dyn.c`, `model_sar.c`, `model_info`, and
`model_defs.h`, not the library. Fortran is selected explicitly:

```
sdfast -lfortran model.sd
```

## Options

`-s` and `-d` select single or double precision. Double is the default.

`-k` and `-n` select Kane's formulation or Order(N). Kane's is the
default.

`-v` prints a roadmap and statistics. `-vv` also echoes the input file.

`-b` splits the dynamics file into smaller files. Those extra files are
numbered from the dynamics name (`model_dyn01.c`, and so on).

`-l` selects the output language. `c` is the default. `fortran` and
`c++` are the other languages. `ansic`, `f`, and `cpp` are accepted
spellings of those three. A bare `-l`, or a name sdfast does not know,
is an error and the message lists `c`, `fortran`, and `c++`.

`-p` sets the prefix on generated symbols. The default is `sd`, so the
library file is `sdlib.c` and the size macros are `SD_NQ`, `SD_NU`, and
the rest. Two models in one program need two prefixes.

`-g` chooses which files to write. The letters are `d` dynamics, `i`
information, `s` analysis, `l` library, `h` header, and `e` everything
(`d`, `i`, `s`, `l`, and `h`). There is no separate `-e` switch. The
default, when you do not pass `-g`, is `dish`: dynamics, information,
analysis, and the header. The header is written only for C. A Fortran
or C++ run that does not mention `h` stays quiet and simply omits it.
If the `-g` letters include `h`, sdfast warns that the header was
skipped. If `h` is the only file requested, that is an error and
nothing is written.

The generated names are the same on every platform:

- C: `{basename}_dyn.c`, `{basename}_sar.c`, `{basename}_info`,
  `{basename}_defs.h`, and `{prefix}lib.c` when the library is
  requested
- Fortran: the same stems with `.f` (`{basename}_dyn.f`,
  `{basename}_sar.f`, `{prefix}lib.f`) and no header
- C++: `{basename}_dyn.cpp`, `{basename}_sar.cpp`, `{prefix}lib.cpp`,
  and no header

`{basename}_defs.h` declares the dynamics and analysis routines, the
user routines this model calls, and the public library routines. It
`#define`s the model sizes (`SD_NQ`, `SD_NU`, `SD_NBOD`, `SD_NC`,
`SD_NUSERC`, `SD_NPRESC`, and the other counts from the information
file). `-s` uses `float`; the default uses `double`. The dynamics file,
the analysis file, and any `-b` pieces include the header. The library
file does not, and there is no `{prefix}lib.h`.

An input file may say `language = c`, `language = fortran`, or
`language = c++` before any body. A `-l` option overrides that, and
sdfast prints a warning. With neither, the language is C.

## Examples and tests

`examples/c` has the C sphere and four-bar drivers. `examples/fortran`
is the Fortran tutorial set; its notes pass `-lfortran`.
`examples/cpp` is a C++ pendulum driver. `tests/README.md` describes
the regression tests.

Object files are `.obj` with MSVC and `.o` with gcc and clang,
including MinGW.
