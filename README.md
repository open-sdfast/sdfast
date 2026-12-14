# sdfast

SD/FAST is a symbolic multibody dynamics program. It reads a system
description and writes the equations of motion as source code you
compile and link with your own driver.

It was written by Dan Rosenthal, Michael Hollars, and Michael Sherman
at Symbolic Dynamics in the 1990s, sold by PTC through 2025, and
released to open source under the Apache License 2.0 in 2026. Please
ask questions or report problems via GitHub Discussions and Issues.

These instructions apply to SD/FAST 2.3. The manuals in `doc/` predate
the behavior described here: the default language, the generated names,
and the model header. This file matches the program as it runs now.

## Build

CMake 3.21 or newer, a C17 compiler, and a C++ 20 compiler:

```
cmake -S . -B build
cmake --build build
ctest --test-dir build --output-on-failure
```

If you omit `-DCMAKE_BUILD_TYPE`, single-config generators (Makefiles,
Ninja, MinGW) use `RelWithDebInfo`. Generator and test-harness warnings
are errors unless you pass `-DSDFAST_WARNINGS_AS_ERRORS=OFF`. Generated
sources are not under that flag. `tests/README.md` describes the tests.

## Usage

```
sdfast [options] [infile [basename]]
```

`infile` is the system description (`.sd`). `basename` is the stem of
the generated names. When you omit it, sdfast uses the input file's
stem. With no language option the output is C 17:

```
sdfast model.sd
```

That writes `model_dyn.c`, `model_sar.c`, `model_info`, and
`model_defs.h`, not the library. Fortran and C++ are selected explicitly:

```
sdfast -lfortran model.sd
sdfast -lc++ model.sd
```

SD/FAST also generates a model-independent library file. The first time
you run it you'll need to generate it, but then it can be reused:

```
# -gl == generate library
sdfast -gl             # generate C library
sdfast -lc++ -gl       # generate C++ library
```

Those generate `sdlib.c` or `sdlib.cpp`.

## Options

`-s` and `-d` select single or double precision. Double is the default.

`-k` and `-n` select Kane's formulation or Order(N). Kane's is the
default.

`-v` prints a roadmap and statistics. `-vv` also echoes the input file.

`-b` splits the dynamics file into smaller files. Those extra files are
numbered from the dynamics name (`model_dyn01.c`, and so on).

`-l` selects the output language. `c` is the default. `fortran` and
`c++` are the other languages. `ansic`, `f`, and `cpp` are accepted
spellings of those three. 

`-p` sets the prefix on generated symbols. The default is `sd`, so the size
macros are `SD_NQ`, `SD_NU`, etc. and the library is `sdlib`. In C or Fortran,
two models in one program need two prefixes. In C++ they will have different
classnames so can coexist with the same prefix.

`-g` chooses which files to write. The letters are `d` dynamics, `i`
information, `s` (simplified) analysis, `l` library, `h` header, and `e` 
everything (`d`, `i`, `s`, `l`, and `h`). The default, when you do not pass 
`-g`, is `dish`: dynamics, information, analysis, and the header (not the 
model-independent library). `-gl` writes only the numeric library, and `-ge`
includes it. Generate `sdlib.c` (C), `sdlib.cpp` (C++), or `sdlib.f` (Fortran) 
once per language and precision, and link that object with the model files.

The generated names are the same on every platform:

- C: `{basename}_dyn.c`, `{basename}_sar.c`, `{basename}_info`,
  `{basename}_defs.h`, and `{prefix}lib.c` when the library
  is requested
- C++: `{basename}_dyn.cpp`, `{basename}_sar.cpp`, `{basename}_info`,
  `{basename}_defs.hpp`, and `{prefix}lib.cpp` when the library is requested
- Fortran: `{basename}_dyn.f`, `{basename}_sar.f`, `{basename}_info`,
  `{prefix}lib.f` and no header

`{basename}_defs.h` declares the dynamics and analysis routines, the
user routines this model calls, and the public library routines. It
`#define`s the model sizes (`SD_NQ`, `SD_NU`, `SD_NBOD`, `SD_NC`,
`SD_NUSERC`, `SD_NPRESC`, and the other counts from the information
file) or in C++ the equivalent static constants. `-s` uses `float`; the default 
uses `double`. The dynamics file, the analysis file, and any `-b` pieces 
include the header.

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
