#ifndef SDFAST_REGRESS_H
#define SDFAST_REGRESS_H

// Golden source comparison and the fbar numeric trajectory.
// When SDFAST_UPDATE_GOLDEN is set (not "0"), rewrite tests/golden
// instead of comparing. The CMake target update-golden sets that.
int golden_test(bool update);
int numeric_test(bool update);

// C++20 generation: shared golden compare against the C baselines,
// a strict compile, and bit-for-bit / multi-instance runs of fbar.
int cpp_test();

#endif
