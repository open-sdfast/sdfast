#ifndef SDFAST_BUILDTEST_H
#define SDFAST_BUILDTEST_H

#include <cctype>
#include <cstdlib>
#include <filesystem>
#include <iostream>
#include <sstream>
#include <string>
#include <vector>

struct test_program {
  std::string lang;
  std::string base;
  std::string driver;
};

// Names the generator writes on every platform: {base}_dyn, {base}_sar,
// {base}_info, sdlib, and {base}_defs.h. Fortran sources use .f.
struct SdOutputNames {
  std::string dyn;
  std::string sar;
  std::string info;
  std::string lib;
  std::string defs;
  std::string ext;
};

inline SdOutputNames sd_output_names(const std::string& lang,
                                     const std::string& base) {
  SdOutputNames n;
  n.ext = (lang == "fortran") ? ".f" : (lang == "cpp" ? ".cpp" : ".c");
  n.dyn = base + "_dyn" + n.ext;
  n.sar = base + "_sar" + n.ext;
  n.info = base + "_info";
  n.lib = "sdlib" + n.ext;
  n.defs = base + (lang == "cpp" ? "_defs.hpp" : "_defs.h");
  return n;
}

inline bool compiler_is_msvc(const std::string& compiler) {
#ifdef _MSC_VER
  (void)compiler;
  return true;
#else
  std::string name = std::filesystem::path(compiler).stem().string();
  for (char& c : name)
    c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
  return name == "cl";
#endif
}

// stdout_path, when non-empty, is a file that receives the child stdout.
// The path is opened by the parent, so it is relative to the parent's cwd.
int run_program(const std::string& executable,
                const std::vector<std::string>& args,
                const std::string& workdir = "",
                const std::string& stdout_path = "",
                const std::string& stderr_path = "",
                bool log_errors = true);

int build_test();

// Command-line errors: unknown -l, a bare -l, and a header request
// for a language that does not write one.
int option_test();

// Object file for a generated source. MSVC writes .obj; gcc and clang,
// including MinGW, write .o. The stem is the source stem.
inline std::string generated_object(const std::string& compiler,
                                    const std::string& source) {
  const char* ext = compiler_is_msvc(compiler) ? ".obj" : ".o";
  return std::filesystem::path(source).stem().string() + ext;
}

// Compile generated ANSI C as strict C17. sources are names relative to workdir.
int compile_generated_c(const std::string& compiler,
                        const std::string& workdir,
                        const std::vector<std::string>& sources);

// Compile generated C++20. sources are names relative to workdir.
int compile_generated_cpp(const std::string& compiler,
                          const std::string& workdir,
                          const std::vector<std::string>& sources);

// ANSI C model header: prefix_NQ / prefix_NU and the other size macros
// must match sdinfo and the sdgtopo initializer.
int check_model_defs(const std::filesystem::path& defs,
                     const std::filesystem::path& info,
                     const std::filesystem::path& dyn,
                     const std::string& prefix);
#endif // !SDFAST_BUILDTEST_H
