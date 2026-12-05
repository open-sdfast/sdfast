# sdfast
SD/FAST open source code

## WORK IN PROGRESS

SD/FAST is a symbolic multibody dynamics code developed by Dan Rosenthal, Michael Hollars,
and Michael Sherman (Sherm) at Symbolic Dynamics Inc. in the 1990s. 

SD/FAST was acquired by PTC (formerly Parametric Technology Corp.) and sold by PTC until 2025. 
PTC has generously contributed it to open source in 2026, in exchange for Sherm's promise to
create the open source organization on GitHub and get the code working again with no need for
security keys or paying money! The license is Apache 2.0 which is the most permissive
(non-viral) open source license (even better than BSD or MIT in some ways).

Please use the GitHub Discussion feature for questions, or file Issues if you have requests or
find problems. Pull requests would be greatly appreciated if you fix problems or want to make
updates.

### Build

CMake 3.21 or newer and a C17 compiler. See `tests/README.md` for the configure, build, and test commands. If you do not pass `-DCMAKE_BUILD_TYPE`, single-config generators use `RelWithDebInfo`. A local build treats generator and test-harness warnings as errors (`SDFAST_WARNINGS_AS_ERRORS` defaults on). Pass `-DSDFAST_WARNINGS_AS_ERRORS=OFF` to disable that. Generated sources are not under that flag.

### Generated C

`-lc` writes ANSI C. The default generation set is `dish`: dynamics
(`{basename}_dyn.c`), information (`{basename}_info`), analysis
(`{basename}_sar.c`), and one user header, `{basename}_defs.h`. Fortran
uses the same stems with `.f` (`{basename}_dyn.f`, `{basename}_sar.f`,
`{basename}_info`, `{prefix}lib.f`). Those names are the same on every
platform. The header is emitted only for ANSI C. The dynamics file, the
analysis file, and any `-b` auxiliary files include it. `{prefix}lib.c`
does not include a header, and no `{prefix}lib.h` is written.

`{basename}_defs.h` declares the public dynamics and analysis routines, the user routines this model calls, and every public library routine (integrator, root finder, LU/QR helpers, and the rest), with the `-p` prefix and the selected precision. It also `#define`s the model sizes as integer constant expressions (`SD_NQ`, `SD_NU`, `SD_NBOD`, `SD_NC`, `SD_NUSERC`, `SD_NPRESC`, and the other counts reported by the information file and `sdgtopo`). The macro prefix is the uppercased `-p` prefix, so `-p xx` produces `XX_NQ`. Two models in one program need distinct `-p` prefixes.

`SD_NU` is the number of rate coordinates (the information file's `nu` line). User constraints are `SD_NUSERC` (the `nuserc` line). `-s` prototypes use `float`; the default precision uses `double`.

### Note from Sherm 20261114

Version 2.1 is now available. The main update is that both the source code and 
generated code compile without warnings in C17. A header file is generated and is now
required. If your basename is foo (typically because you started with foo.sd)
then the header file is foo_defs.h. All the generated files include it and
your driver program should also include it. Macros for all the various system
size constants are in the header along with function prototypes.

### Note from Sherm 20260412

Thanks to @esba1ley for adding Mac support and @DonyDominic for a first crack at CI.

### Note from Sherm 20260119

Version 2.0 of open SD/FAST is posted now and still has a lot of ancient cruft. I added
a CMakeLists.txt to get the code to build, and successfully built it on Linux and
Windows. The old examples and a pdf of the manual are there,
unchanged from circa 1998.

Other than removing the security code and a few minor formatting fixups, this is SD/FAST
B.2.9 from 1998 which is what PTC has been selling for the last 20+ years.

Please let me know what problems you run into. I think there may be some modernizing
needed of the generated code, at least to avoid warnings from modern C compilers.
