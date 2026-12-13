add_executable(sdfast_tests
    buildtest.cpp
    compare.cpp
    goldentest.cpp
    testrunner.cpp
)

target_compile_features(sdfast_tests PRIVATE cxx_std_17)

# getenv and _putenv are the portable way to pin LC_ALL. MSVC marks
# them deprecated under /W4; the replacement is not portable.
if(MSVC)
    target_compile_definitions(sdfast_tests PRIVATE _CRT_SECURE_NO_WARNINGS)
endif()

target_link_libraries(sdfast_tests
    PRIVATE
        calc
        libs
)

# Each piece is its own ctest so a Fortran skip or an MSVC compile
# failure does not hide a golden mismatch.
add_test(NAME sdfast_selfcheck COMMAND sdfast_tests selfcheck)
add_test(NAME sdfast_golden COMMAND sdfast_tests golden)
add_test(NAME sdfast_numeric COMMAND sdfast_tests numeric)
# C++20 output compared to the C goldens, then compiled and run.
add_test(NAME sdfast_cpp COMMAND sdfast_tests cpp)
# The build test compiles examples/c/sphere.c against the generated
# sphere_defs.h. buildtest.cpp adds that output directory to the include path.
add_test(NAME sdfast_build COMMAND sdfast_tests build)
add_test(NAME sdfast_options COMMAND sdfast_tests options)

# Direct checks of the C vs C++ language table and declaration printer.
# The smoke half runs sdfast -lc++ on the pendulum model.
add_executable(sdfast_lang_extensions test_lang_extensions.c)
set_target_properties(sdfast_lang_extensions PROPERTIES
    C_STANDARD 17
    C_STANDARD_REQUIRED ON
    C_EXTENSIONS OFF
)
sdfast_set_warnings(sdfast_lang_extensions)
target_link_libraries(sdfast_lang_extensions PRIVATE calc)
if(UNIX)
    target_link_libraries(sdfast_lang_extensions PRIVATE m)
endif()
target_compile_definitions(sdfast_lang_extensions PRIVATE
    SDFAST_BIN_PATH="$<TARGET_FILE:sdfast>"
    SDFAST_SOURCE_DIR="${CMAKE_SOURCE_DIR}"
)
add_dependencies(sdfast_lang_extensions sdfast)
add_test(NAME sdfast_lang_extensions COMMAND sdfast_lang_extensions)

# Rerun sdfast on the .sd files stored under tests/golden and rewrite
# the outputs. The shared library golden is rewritten once, from Kane
# fbar. Linux/glibc is the reference checked in; other platforms compare
# with tolerance. This does not refresh the .sd inputs.
add_custom_target(update-golden
    COMMAND ${CMAKE_COMMAND} -E env SDFAST_UPDATE_GOLDEN=1
            $<TARGET_FILE:sdfast_tests> update
    DEPENDS sdfast sdfast_tests
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
    COMMENT "Regenerate tests/golden (timestamps and input paths stripped)"
)
