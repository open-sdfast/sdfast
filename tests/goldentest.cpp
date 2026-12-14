#include "buildtest.h"
#include "compare.h"
#include "regress.h"

#include <fstream>
#include <iostream>

namespace {

struct Model {
  const char* id;
  bool order_n;
};

// Three models, each with its .sd stored next to the golden output so a
// later edit under examples/ does not move the baseline. Kane is the
// generator default. Order(N) fbar locks -n as well.
const Model kModels[] = {
    {"fbar", false},
    {"pend", false},
    {"humpage", false},
    {"fbar", true},
};

std::string read_file(const std::filesystem::path& path) {
  std::ifstream in(path, std::ios::binary);
  if (!in)
    return {};
  std::ostringstream buf;
  buf << in.rdbuf();
  return buf.str();
}

bool write_file(const std::filesystem::path& path, const std::string& text) {
  std::filesystem::create_directories(path.parent_path());
  std::ofstream out(path, std::ios::binary);
  if (!out)
    return false;
  out << text;
  return static_cast<bool>(out);
}

std::vector<std::string> path_spellings(const std::filesystem::path& sd) {
  std::vector<std::string> out;
  std::error_code ec;
  std::filesystem::path abs = std::filesystem::absolute(sd, ec);
  if (!ec)
    out.push_back(abs.string());
  out.push_back(sd.string());
  std::string generic = sd.generic_string();
  if (generic != sd.string())
    out.push_back(generic);
  if (!ec) {
    std::string abs_generic = abs.generic_string();
    if (abs_generic != abs.string())
      out.push_back(abs_generic);
  }
  return out;
}

int run_sdfast(const std::filesystem::path& bin, const std::string& lang,
               bool order_n, const std::filesystem::path& sd,
               const std::string& base, const std::filesystem::path& workdir) {
  std::vector<std::string> args;
  // C is the generator's default language. Both flags are still explicit.
  if (lang == "c")
    args.push_back("-lc");
  else if (lang == "fortran")
    args.push_back("-lfortran");
  else
    args.push_back("-l" + lang);
  if (order_n)
    args.push_back("-n");
  args.push_back("-ge");
  args.push_back(sd.string());
  args.push_back(base);
  return run_program(bin.string(), args, workdir.string());
}

int check_one(bool update, const std::filesystem::path& source,
              const std::filesystem::path& sdfast, const std::string& lang,
              const Model& model) {
  const char* formulation = model.order_n ? "ordern" : "kane";
  std::filesystem::path golden_dir =
      source / "tests" / "golden" / lang / formulation / model.id;
  // The input that produced this directory lives beside the outputs.
  std::filesystem::path sd = golden_dir / (std::string(model.id) + ".sd");
  std::string base = sd.stem().string();
  std::filesystem::path work =
      std::filesystem::path("generated/golden") / lang / formulation / model.id;
  std::filesystem::remove_all(work);
  std::filesystem::create_directories(work);

  std::string label = std::string(lang) + "/" + formulation + "/" + model.id;
  if (!std::filesystem::exists(sd)) {
    std::cerr << "[FAIL] " << label << " missing input " << sd << "\n";
    return 1;
  }
  if (run_sdfast(sdfast, lang, model.order_n, sd, base, work) != 0) {
    std::cerr << "[FAIL] " << label << " sdfast\n";
    return 1;
  }

  SdOutputNames names = sd_output_names(lang, base);
  std::vector<std::string> produced = {names.dyn, names.sar, names.info,
                                       names.lib};
  if (lang == "c")
    produced.push_back(names.defs);
  auto spellings = path_spellings(sd);
  // One library golden per language. Written from Kane fbar; every model
  // is compared to it. The formulation banner is normalized away.
  const bool library_source =
      std::string(model.id) == "fbar" && !model.order_n;

  int rc = 0;
  for (const auto& filename : produced) {
    std::filesystem::path actual_path = work / filename;
    const bool is_lib = filename == names.lib;
    std::filesystem::path golden_path =
        is_lib ? source / "tests" / "golden" / "lib" / filename
               : golden_dir / filename;
    if (!std::filesystem::exists(actual_path)) {
      std::cerr << "[FAIL] " << label << " did not write " << filename << "\n";
      rc = 1;
      continue;
    }
    std::string actual = is_lib
                             ? normalize_library(read_file(actual_path), spellings)
                             : normalize_generated(read_file(actual_path), spellings);
    if (update) {
      if (is_lib && !library_source)
        continue;
      // Store the Kane banner in the shared library; compare normalizes it.
      std::string stored = is_lib ? normalize_generated(read_file(actual_path),
                                                        spellings)
                                  : actual;
      if (!write_file(golden_path, stored)) {
        std::cerr << "[FAIL] cannot write " << golden_path << "\n";
        rc = 1;
      } else {
        std::cout << "[WROTE] " << golden_path.lexically_relative(source) << "\n";
      }
      continue;
    }
    if (!std::filesystem::exists(golden_path)) {
      std::cerr << "[FAIL] " << label << " missing golden " << golden_path
                << "\n        run: cmake --build <build> --target update-golden\n";
      rc = 1;
      continue;
    }
    // Goldens are stored already normalized. Running the same pass again
    // is idempotent and still catches a clock stamp if one was missed.
    std::string golden_raw = read_file(golden_path);
    std::string golden = is_lib ? normalize_library(golden_raw, {})
                                : normalize_generated(golden_raw, {});
    std::string report;
    if (!compare_texts(actual, golden, {}, report)) {
      std::cerr << "[FAIL] " << label << " " << filename << "\n" << report;
      rc = 1;
    }
  }
  if (lang == "c" &&
      check_model_defs(work / names.defs, work / names.info, work / names.dyn,
                       "sd") != 0) {
    std::cerr << "[FAIL] " << label << " size macros\n";
    rc = 1;
  }
  if (lang == "c" &&
      compile_generated_c(SDFAST_C_COMPILER, work.string(),
                          {names.dyn, names.sar, names.lib}) != 0) {
    std::cerr << "[FAIL] " << label << " strict C17\n";
    rc = 1;
  }
  if (rc == 0 && !update)
    std::cout << "[PASS] " << label << "\n";
  return rc;
}

bool compile_and_run_fbar(const std::string& lang, const std::filesystem::path& source,
                          const std::filesystem::path& sdfast,
                          const std::filesystem::path& work,
                          const std::filesystem::path& stdout_path) {
  // Same locked input as the fbar golden, not examples/c/fbar.sd.
  std::filesystem::path sd =
      source / "tests" / "golden" / "c" / "kane" / "fbar" / "fbar.sd";
  std::filesystem::remove_all(work);
  std::filesystem::create_directories(work);
  if (run_sdfast(sdfast, lang, false, sd, "fbar", work) != 0)
    return false;

  SdOutputNames names = sd_output_names(lang, "fbar");
  std::filesystem::path driver =
      lang == "fortran" ? source / "examples/fortran/fbar.f"
                        : source / "examples/c/fbarc.c";

  std::vector<std::string> args;
  std::string compiler;
  if (lang == "c") {
    compiler = SDFAST_C_COMPILER;
    const std::string include_dir = std::filesystem::absolute(work).string();
    if (compile_generated_c(compiler, work.string(),
                            {names.dyn, names.sar, names.lib}) != 0)
      return false;
    if (compiler_is_msvc(compiler)) {
      args = {"/nologo", "/std:c17", "/W4", "/WX", "/TC", "/c",
              "/I", include_dir, "/Fodriver.obj", driver.string()};
      if (run_program(compiler, args, work.string()) != 0)
        return false;
      args = {"/nologo", "/Fe:fbar.exe", "driver.obj",
              generated_object(compiler, names.dyn),
              generated_object(compiler, names.sar),
              generated_object(compiler, names.lib)};
    } else {
      args = {"-std=c17", "-Wall", "-Wextra", "-Wpedantic", "-Werror",
              "-I", include_dir, "-c", driver.string(), "-o", "driver.o"};
      if (run_program(compiler, args, work.string()) != 0)
        return false;
      args = {"-o", "fbar", "driver.o",
              generated_object(compiler, names.dyn),
              generated_object(compiler, names.sar),
              generated_object(compiler, names.lib), "-lm"};
    }
  } else {
    compiler = SDFAST_FORTRAN_COMPILER;
    if (compiler.empty()) {
      std::cout << "[SKIP] fbar fortran numeric: no Fortran compiler\n";
      return true;
    }
    args = {"-std=legacy",
            "-ffixed-form",
            "-ffixed-line-length-none",
            "-fallow-argument-mismatch",
            "-fno-automatic",
            driver.string(),
            names.dyn,
            names.sar,
            names.lib,
            "-o",
            "fbar"};
  }

  if (run_program(compiler, args, work.string()) != 0) {
    std::cerr << "[FAIL] compile fbar (" << lang << ")\n";
    return false;
  }

  std::filesystem::path exe = std::filesystem::absolute(work / "fbar");
#ifdef _WIN32
  if (!std::filesystem::exists(exe))
    exe = std::filesystem::absolute(work / "fbar.exe");
#endif
  // Absolute path: run_program chdirs to the work directory first.
  if (run_program(exe.string(), {}, work.string(), stdout_path.string()) != 0) {
    std::cerr << "[FAIL] run fbar (" << lang << ")\n";
    return false;
  }
  return true;
}

} // namespace

namespace {

bool require_text(const std::string& label, const std::string& text,
                  const char* needle, bool present) {
  bool found = text.find(needle) != std::string::npos;
  if (found != present) {
    std::cerr << "[FAIL] " << label << (present ? " missing " : " has ")
              << needle << "\n";
    return false;
  }
  return true;
}

std::string class_name_of(const std::string& base) {
  std::string name = base;
  if (!name.empty())
    name[0] = static_cast<char>(std::toupper(
        static_cast<unsigned char>(name[0])));
  return name;
}

bool write_text(const std::filesystem::path& path, const std::string& text) {
  std::ofstream out(path, std::ios::binary);
  if (!out)
    return false;
  out << text;
  return static_cast<bool>(out);
}

int compile_as(const std::string& compiler, const std::string& work,
               const std::string& src, bool as_c) {
  const std::string obj = generated_object(compiler, src);
  std::vector<std::string> args;
  if (compiler_is_msvc(compiler)) {
    args = {"/nologo", as_c ? "/std:c17" : "/std:c++20", "/W4", "/WX",
            as_c ? "/TC" : "/TP", "/c"};
    if (!as_c)
      args.push_back("/EHsc");
    args.push_back("/Fo" + obj);
    args.push_back(src);
  } else if (as_c) {
    args = {"-std=c17", "-Wall", "-Wextra", "-Wpedantic", "-Werror",
            "-x", "c", "-c", src, "-o", obj};
  } else {
    args = {"-std=c++20", "-Wall", "-Wextra", "-Wpedantic", "-Werror",
            "-c", src, "-o", obj};
  }
  return run_program(compiler, args, work);
}

int link_objects(const std::string& compiler, const std::string& work,
                 const std::string& exe, const std::vector<std::string>& objs) {
  std::vector<std::string> args;
  if (compiler_is_msvc(compiler)) {
    args = {"/nologo", "/Fe:" + exe};
    args.insert(args.end(), objs.begin(), objs.end());
  } else {
    args = {"-o", exe};
    args.insert(args.end(), objs.begin(), objs.end());
    args.push_back("-lm");
  }
  return run_program(compiler, args, work);
}

const char* kParityC = R"cpp(
#include <stdio.h>
#include "fbar_defs.h"

void sduforce(double t, double* q, double* u)
{
    (void)t;
    (void)q;
    sdhinget(0, 0, -3.0 * u[0]);
}

int main(void)
{
    double t = 0.0;
    double state[6] = {0.0, 0.0, 0.0, 10.0, 1.0, -1.0};
    double dstate[6];
    double frc[4][3], trq[4][3];
    int lock[3] = {1, 0, 0};
    int flag = 1, err = 0, fcnt = 0, step, i;

    sdinit();
    sdassemble(t, state, lock, 1e-6, 1000, &fcnt, &err);
    if (err) return 1;
    sdinitvel(t, state, lock, 1e-6, 1000, &fcnt, &err);
    if (err) return 1;
    sdstab(2.0, 1.0);
    for (step = 0; step < 40; step++) {
        sdmotion(&t, state, dstate, 0.05, 1e-5, 1e-6, &flag, &err);
        sdreac(frc, trq);
        printf("%.17g", t);
        for (i = 0; i < 6; i++) printf(" %.17g", state[i]);
        printf(" %.17g %.17g %d\n", frc[0][0], frc[0][1], err);
        if (err) return 1;
    }
    return 0;
}
)cpp";

const char* kParityCpp = R"cpp(
#include <cstdio>
#include <span>
#include "fbar_defs.hpp"

int main()
{
    Fbar model;
    model.sduforce = [](Fbar& m, double, std::span<const double, Fbar::kNq>,
                        std::span<const double, Fbar::kNu> u) {
        m.sdhinget(0, 0, -3.0 * u[0]);
    };
    double t = 0.0;
    double state[6] = {0.0, 0.0, 0.0, 10.0, 1.0, -1.0};
    double dstate[6] = {};
    double frc[4][3], trq[4][3];
    int lock[3] = {1, 0, 0};
    int flag = 1, err = 0, fcnt = 0;

    model.sdinit();
    model.sdassemble(t, state, lock, 1e-6, 1000, &fcnt, &err);
    if (err) return 1;
    model.sdinitvel(t, state, lock, 1e-6, 1000, &fcnt, &err);
    if (err) return 1;
    model.sdstab(2.0, 1.0);
    for (int step = 0; step < 40; step++) {
        model.sdmotion(&t, state, dstate, 0.05, 1e-5, 1e-6, &flag, &err);
        model.sdreac(frc, trq);
        std::printf("%.17g", t);
        for (int i = 0; i < 6; i++) std::printf(" %.17g", state[i]);
        std::printf(" %.17g %.17g %d\n", frc[0][0], frc[0][1], err);
        if (err) return 1;
    }
    return 0;
}
)cpp";

const char* kMultiCpp = R"cpp(
#include <cstdio>
#include <cstring>
#include <span>
#include "fbar_defs.hpp"

struct Run {
    Fbar model;
    double t;
    double state[6];
    double dstate[6];
    int flag;
    int err;
};

void arm(Run* run, int damp)
{
    if (damp) {
        run->model.sduforce =
            [](Fbar& m, double, std::span<const double, Fbar::kNq>,
               std::span<const double, Fbar::kNu> u) {
                m.sdhinget(0, 0, -3.0 * u[0]);
            };
    }
    run->t = 0.0;
    double ic[6] = {0.0, 0.0, 0.0, 10.0, 1.0, -1.0};
    for (int i = 0; i < 6; i++) run->state[i] = ic[i];
    for (int i = 0; i < 6; i++) run->dstate[i] = 0.0;
    run->flag = 1;
    run->err = 0;
    int fcnt = 0;
    int lock[3] = {1, 0, 0};
    run->model.sdinit();
    run->model.sdassemble(run->t, run->state, lock, 1e-6, 1000, &fcnt, &run->err);
    if (run->err) return;
    run->model.sdinitvel(run->t, run->state, lock, 1e-6, 1000, &fcnt, &run->err);
    if (run->err) return;
    run->model.sdstab(2.0, 1.0);
}

void step_run(Run* run)
{
    if (run->err) return;
    run->model.sdmotion(&run->t, run->state, run->dstate, 0.05, 1e-5, 1e-6,
                        &run->flag, &run->err);
}

int same(const Run* a, const Run* b)
{
    if (a->err != b->err) return 0;
    if (a->t != b->t) return 0;
    return std::memcmp(a->state, b->state, sizeof a->state) == 0;
}

int errors_stay_on_one_instance()
{
    Fbar a, b;
    double ivec[3] = {1.0, 0.0, 0.0};
    double zero[3] = {0.0, 0.0, 0.0};
    double ovec[3] = {9.0, 9.0, 9.0};
    int routine = -1, errnum = -1;

    a.sdvrot(ivec, zero, 0.0, ovec);
    a.sderror(&routine, &errnum);
    /* sdseterr(62, 46) stores errnum 46 and routine 62. */
    if (errnum != 46 || routine != 62) return 1;
    if (ovec[0] != 1.0 || ovec[1] != 0.0 || ovec[2] != 0.0) return 2;
    b.sderror(&routine, &errnum);
    if (errnum != 0 || routine != 0) return 3;

    a.sdclearerr();
    a.sdseterr(1, 2);
    a.sdvrot(ivec, zero, 1.0, ovec);
    a.sderror(&routine, &errnum);
    if (routine != 1 || errnum != 2) return 4;
    b.sderror(&routine, &errnum);
    if (routine != 0 || errnum != 0) return 5;

    a.sdclearerr();
    a.sdseterr(7, 25);
    a.sdseterr(8, 99);
    a.sderror(&routine, &errnum);
    if (routine != 7 || errnum != 25) return 6;
    b.sdseterr(3, 4);
    a.sderror(&routine, &errnum);
    if (routine != 7 || errnum != 25) return 7;
    b.sderror(&routine, &errnum);
    if (routine != 3 || errnum != 4) return 8;
    return 0;
}

int main()
{
    if (errors_stay_on_one_instance()) {
        std::printf("error state leaked across instances\n");
        return 1;
    }
    Run a, b, solo_a, solo_b;
    arm(&a, 1);
    arm(&b, 0);
    arm(&solo_a, 1);
    arm(&solo_b, 0);
    if (a.err || b.err || solo_a.err || solo_b.err) return 1;
    for (int step = 0; step < 20; step++) {
        step_run(&a);
        step_run(&b);
    }
    for (int step = 0; step < 20; step++) step_run(&solo_a);
    for (int step = 0; step < 20; step++) step_run(&solo_b);
    if (a.err || b.err || solo_a.err || solo_b.err) {
        std::printf("integration returned an error\n");
        return 1;
    }
    if (!same(&a, &solo_a) || !same(&b, &solo_b)) {
        std::printf("interleaved instance diverged from its solo run\n");
        return 1;
    }
    if (same(&a, &b)) {
        std::printf("damping callback did not change the trajectory\n");
        return 1;
    }
    std::printf("multi-instance ok\n");
    return 0;
}
)cpp";

int run_fbar_parity(const std::filesystem::path& source,
                    const std::filesystem::path& sdfast) {
  const std::string cxx = SDFAST_CXX_COMPILER;
  std::filesystem::path sd =
      source / "tests" / "golden" / "c" / "kane" / "fbar" / "fbar.sd";
  std::filesystem::path cwork = "generated/cpp/parity-c";
  std::filesystem::path pwork = "generated/cpp/parity-cpp";
  std::filesystem::remove_all(cwork);
  std::filesystem::remove_all(pwork);
  std::filesystem::create_directories(cwork);
  std::filesystem::create_directories(pwork);
  if (run_sdfast(sdfast, "c", false, sd, "fbar", cwork) != 0 ||
      run_sdfast(sdfast, "cpp", false, sd, "fbar", pwork) != 0)
    return 1;
  if (!write_text(cwork / "parity.c", kParityC) ||
      !write_text(pwork / "parity.cpp", kParityCpp) ||
      !write_text(pwork / "multi.cpp", kMultiCpp)) {
    std::cerr << "[FAIL] cannot write fbar drivers\n";
    return 1;
  }
  const char* c_sources[] = {"fbar_dyn.c", "fbar_sar.c", "sdlib.c", "parity.c"};
  for (const char* src : c_sources) {
    if (compile_as(cxx, cwork.string(), src, true) != 0)
      return 1;
  }
  const char* p_sources[] = {"fbar_dyn.cpp", "fbar_sar.cpp", "sdlib.cpp",
                             "parity.cpp", "multi.cpp"};
  for (const char* src : p_sources) {
    if (compile_as(cxx, pwork.string(), src, false) != 0)
      return 1;
  }
  const std::string dyn_o = generated_object(cxx, "fbar_dyn.c");
  const std::string sar_o = generated_object(cxx, "fbar_sar.c");
  const std::string lib_o = generated_object(cxx, "sdlib.c");
  const std::string parity_o = generated_object(cxx, "parity.c");
  const std::string multi_o = generated_object(cxx, "multi.cpp");
  if (link_objects(cxx, cwork.string(), "parity",
                   {dyn_o, sar_o, lib_o, parity_o}) != 0)
    return 1;
  if (link_objects(cxx, pwork.string(), "parity",
                   {dyn_o, sar_o, lib_o, parity_o}) != 0)
    return 1;
  if (link_objects(cxx, pwork.string(), "multi",
                   {dyn_o, sar_o, lib_o, multi_o}) != 0)
    return 1;

  std::filesystem::path c_out = std::filesystem::absolute("generated/cpp/c.out");
  std::filesystem::path p_out = std::filesystem::absolute("generated/cpp/cpp.out");
  std::filesystem::path c_exe = std::filesystem::absolute(cwork / "parity");
  std::filesystem::path p_exe = std::filesystem::absolute(pwork / "parity");
  std::filesystem::path m_exe = std::filesystem::absolute(pwork / "multi");
#ifdef _WIN32
  if (!std::filesystem::exists(c_exe))
    c_exe = std::filesystem::absolute(cwork / "parity.exe");
  if (!std::filesystem::exists(p_exe))
    p_exe = std::filesystem::absolute(pwork / "parity.exe");
  if (!std::filesystem::exists(m_exe))
    m_exe = std::filesystem::absolute(pwork / "multi.exe");
#endif
  if (run_program(c_exe.string(), {}, cwork.string(), c_out.string()) != 0 ||
      run_program(p_exe.string(), {}, pwork.string(), p_out.string()) != 0) {
    std::cerr << "[FAIL] fbar parity run\n";
    return 1;
  }
  if (read_file(c_out) != read_file(p_out)) {
    std::cerr << "[FAIL] fbar C and C++ trajectories differ\n";
    std::string a = read_file(c_out);
    std::string b = read_file(p_out);
    size_t n = std::min(a.size(), b.size());
    size_t i = 0;
    while (i < n && a[i] == b[i])
      ++i;
    std::cerr << "first difference at byte " << i << "\n";
    return 1;
  }
  std::cout << "[PASS] fbar C++ matches C bit for bit\n";
  if (run_program(m_exe.string(), {}, pwork.string()) != 0) {
    std::cerr << "[FAIL] fbar multi-instance\n";
    return 1;
  }
  std::cout << "[PASS] fbar multi-instance\n";
  return 0;
}

} // namespace

bool any_lib_header(const std::filesystem::path& dir) {
  for (const auto& ent : std::filesystem::directory_iterator(dir)) {
    const std::string name = ent.path().filename().string();
    if (name.size() >= 7 && name.compare(name.size() - 7, 7, "lib.hpp") == 0)
      return true;
  }
  return false;
}

int link_sources(const std::string& cxx, const std::filesystem::path& dir,
                 const std::string& exe,
                 const std::vector<std::string>& sources) {
  std::vector<std::string> objs;
  objs.reserve(sources.size());
  for (const auto& src : sources)
    objs.push_back(generated_object(cxx, src));
  return link_objects(cxx, dir.string(), exe, objs);
}

int cpp_edge_cases(const std::filesystem::path& source,
                   const std::filesystem::path& sdfast,
                   const std::string& cxx) {
  std::filesystem::path pend =
      source / "tests" / "golden" / "c" / "kane" / "pend" / "pend.sd";
  std::filesystem::path sphere = source / "examples" / "c" / "sphere.sd";
  int rc = 0;

  std::filesystem::path dish = "generated/cpp/edges/dish";
  std::filesystem::remove_all(dish);
  std::filesystem::create_directories(dish);
  if (run_program(sdfast.string(), {"-lcpp", pend.string(), "pend"},
                  dish.string()) != 0) {
    std::cerr << "[FAIL] default -lcpp pend\n";
    return 1;
  }
  if (std::filesystem::exists(dish / "sdlib.cpp") ||
      std::filesystem::exists(dish / "sdlib.hpp") ||
      any_lib_header(dish)) {
    std::cerr << "[FAIL] default -lcpp wrote the library\n";
    rc = 1;
  }
  std::string dish_dyn = read_file(dish / "pend_dyn.cpp");
  std::string dish_defs = read_file(dish / "pend_defs.hpp");
  bool dish_ok = true;
  dish_ok &= require_text("dish dyn", dish_dyn, "#include \"pend_defs.hpp\"",
                          true);
  dish_ok &= require_text("dish defs", dish_defs, "#include \"sdlib.hpp\"",
                          false);
  dish_ok &= require_text("dish defs", dish_defs, "SDFAST_ERROR_DEFINED",
                          false);
  dish_ok &= require_text("dish defs", dish_defs, "namespace sdfast", true);
  dish_ok &= require_text("dish defs", dish_defs, "struct Error", false);
  dish_ok &= require_text("dish defs", dish_defs, "Error&", false);
  dish_ok &= require_text("dish defs", dish_defs, "int lasterr_{0}", true);
  dish_ok &= require_text("dish defs", dish_defs, "int lastrou_{0}", true);
  dish_ok &= require_text("dish defs", dish_defs,
                          "if (lasterr_ == 0)", true);
  const char* dish_main =
      "#include \"pend_defs.hpp\"\n"
      "int main()\n"
      "{\n"
      "    Pend model;\n"
      "    model.sdinit();\n"
      "    return 0;\n"
      "}\n";
  const std::vector<std::string> dish_srcs = {
      "pend_dyn.cpp", "pend_sar.cpp", "sdlib.cpp", "main.cpp"};
  if (!dish_ok)
    rc = 1;
  else if (run_program(sdfast.string(),
                       {"-lcpp", "-gl", pend.string(), "pend"},
                       dish.string()) != 0) {
    std::cerr << "[FAIL] -gl pend\n";
    rc = 1;
  } else if (std::filesystem::exists(dish / "sdlib.hpp") ||
             !std::filesystem::exists(dish / "sdlib.cpp") ||
             any_lib_header(dish)) {
    std::cerr << "[FAIL] -gl did not write only sdlib.cpp\n";
    rc = 1;
  } else {
    std::string dish_lib = read_file(dish / "sdlib.cpp");
    bool lib_ok = true;
    lib_ok &= require_text("dish lib", dish_lib, "SDFAST_ERROR_DEFINED", false);
    lib_ok &= require_text("dish lib", dish_lib, "struct Error", false);
    lib_ok &= require_text("dish lib", dish_lib, "void sdseterr", false);
    lib_ok &= require_text("dish lib", dish_lib, "#define", false);
    lib_ok &= require_text("dish lib", dish_lib, "*lasterr = 46", true);
    lib_ok &= require_text("dish lib", dish_lib, "*lastrou = 62", true);
    lib_ok &= require_text("dish lib", dish_lib, "int *lasterr", true);
    lib_ok &= require_text("dish lib", dish_lib, "#include \"", false);
    if (!lib_ok)
      rc = 1;
    else if (!write_file(dish / "main.cpp", dish_main) ||
             compile_generated_cpp(cxx, dish.string(), dish_srcs) != 0 ||
             link_sources(cxx, dish, "pend_link", dish_srcs) != 0) {
      std::cerr << "[FAIL] -lcpp model plus library link\n";
      rc = 1;
    }
  }

  std::filesystem::path prefixed = "generated/cpp/edges/prefix";
  std::filesystem::remove_all(prefixed);
  std::filesystem::create_directories(prefixed);
  const char* prefix_main =
      "#include \"pend_defs.hpp\"\n"
      "int main()\n"
      "{\n"
      "    Pend model;\n"
      "    model.xxinit();\n"
      "    return 0;\n"
      "}\n";
  const std::vector<std::string> prefix_srcs = {
      "pend_dyn.cpp", "pend_sar.cpp", "xxlib.cpp", "main.cpp"};
  if (run_program(sdfast.string(),
                  {"-lcpp", "-p", "xx", pend.string(), "pend"},
                  prefixed.string()) != 0) {
    std::cerr << "[FAIL] -p xx -lcpp pend\n";
    rc = 1;
  } else if (!require_text("prefix defs", read_file(prefixed / "pend_defs.hpp"),
                           "#include \"xxlib.hpp\"", false) ||
             !require_text("prefix defs", read_file(prefixed / "pend_defs.hpp"),
                           "int lasterr_{0}", true) ||
             !require_text("prefix defs", read_file(prefixed / "pend_defs.hpp"),
                           "SDFAST_ERROR_DEFINED", false) ||
             std::filesystem::exists(prefixed / "xxlib.hpp") ||
             std::filesystem::exists(prefixed / "xxlib.cpp") ||
             any_lib_header(prefixed)) {
    std::cerr << "[FAIL] -p xx model run wrote a library header\n";
    rc = 1;
  } else if (run_program(sdfast.string(),
                         {"-lcpp", "-p", "xx", "-gl", pend.string(), "pend"},
                         prefixed.string()) != 0 ||
             std::filesystem::exists(prefixed / "xxlib.hpp") ||
             !std::filesystem::exists(prefixed / "xxlib.cpp") ||
             any_lib_header(prefixed)) {
    std::cerr << "[FAIL] -p xx -gl did not write only xxlib.cpp\n";
    rc = 1;
  } else if (!write_file(prefixed / "main.cpp", prefix_main) ||
             compile_generated_cpp(cxx, prefixed.string(), prefix_srcs) != 0 ||
             link_sources(cxx, prefixed, "xx_link", prefix_srcs) != 0) {
    std::cerr << "[FAIL] -p xx model plus library link\n";
    rc = 1;
  }

  std::filesystem::path dynonly = "generated/cpp/edges/dyn";
  std::filesystem::remove_all(dynonly);
  std::filesystem::create_directories(dynonly);
  if (run_program(sdfast.string(), {"-lcpp", "-gd", pend.string(), "pend"},
                  dynonly.string()) != 0) {
    std::cerr << "[FAIL] -gd pend crashed or failed\n";
    rc = 1;
  } else if (!require_text("dyn-only", read_file(dynonly / "pend_dyn.cpp"),
                           "#include \"pend_defs.hpp\"", true) ||
             std::filesystem::exists(dynonly / "sdlib.hpp") ||
             std::filesystem::exists(dynonly / "sdlib.cpp")) {
    std::cerr << "[FAIL] -gd wrote the library or omitted the include\n";
    rc = 1;
  }

  std::filesystem::path hdr = "generated/cpp/edges/hdr";
  std::filesystem::remove_all(hdr);
  std::filesystem::create_directories(hdr);
  if (run_program(sdfast.string(), {"-lcpp", "-gh", pend.string(), "pend"},
                  hdr.string()) != 0) {
    std::cerr << "[FAIL] -gh pend\n";
    rc = 1;
  } else {
    std::string text = read_file(hdr / "pend_defs.hpp");
    bool hdr_ok = true;
    hdr_ok &= require_text("header-only", text, "struct sdgtopo_t", true);
    hdr_ok &= require_text("header-only", text, "int lasterr_{0}", true);
    hdr_ok &= require_text("header-only", text, "int lastrou_{0}", true);
    hdr_ok &= require_text("header-only", text, "private:", true);
    hdr_ok &= require_text("header-only", text, "#include \"sdlib.hpp\"",
                           false);
    hdr_ok &= require_text("header-only", text, "SDFAST_ERROR_DEFINED", false);
    hdr_ok &= require_text("header-only", text, "Error&", false);
    hdr_ok &= require_text("header-only", text, "void sdseterr(int routine",
                           true);
    if (!hdr_ok)
      rc = 1;
    else if (std::filesystem::exists(hdr / "sdlib.hpp") ||
             std::filesystem::exists(hdr / "sdlib.cpp") ||
             any_lib_header(hdr)) {
      std::cerr << "[FAIL] -gh wrote the library\n";
      rc = 1;
    }
  }

  std::filesystem::path both = "generated/cpp/edges/both";
  std::filesystem::remove_all(both);
  std::filesystem::create_directories(both);
  const char* both_main =
      "#include \"aa_defs.hpp\"\n"
      "#include \"bb_defs.hpp\"\n"
      "int main()\n"
      "{\n"
      "    Aa a;\n"
      "    Bb b;\n"
      "    a.aainit();\n"
      "    b.bbinit();\n"
      "    return 0;\n"
      "}\n";
  const std::vector<std::string> both_srcs = {
      "both.cpp", "aa_dyn.cpp", "aa_sar.cpp", "aalib.cpp",
      "bb_dyn.cpp", "bb_sar.cpp", "bblib.cpp"};
  if (run_program(sdfast.string(),
                  {"-lcpp", "-p", "aa", "-ge", pend.string(), "aa"},
                  both.string()) != 0 ||
      run_program(sdfast.string(),
                  {"-lcpp", "-p", "bb", "-ge", pend.string(), "bb"},
                  both.string()) != 0) {
    std::cerr << "[FAIL] two prefixed models\n";
    rc = 1;
  } else if (std::filesystem::exists(both / "aalib.hpp") ||
             std::filesystem::exists(both / "bblib.hpp") ||
             !std::filesystem::exists(both / "aalib.cpp") ||
             !std::filesystem::exists(both / "bblib.cpp") ||
             any_lib_header(both)) {
    std::cerr << "[FAIL] prefixed library run wrote a header\n";
    rc = 1;
  } else if (!write_file(both / "both.cpp", both_main) ||
             compile_generated_cpp(cxx, both.string(), both_srcs) != 0 ||
             link_sources(cxx, both, "both_link", both_srcs) != 0) {
    std::cerr << "[FAIL] two prefixed models in one TU\n";
    rc = 1;
  }

  const char* weld_sd =
      "gravity = 0 -9.8 0\n"
      "body = block inb = $ground joint = weld\n"
      "  mass = 1\n"
      "  inertia = 1 1 1\n"
      "  bodytojoint = 0 0 0\n";
  std::filesystem::path weld = "generated/cpp/edges/weld";
  std::filesystem::remove_all(weld);
  std::filesystem::create_directories(weld);
  if (!write_file(weld / "weld.sd", weld_sd) ||
      run_program(sdfast.string(), {"-lcpp", "-ge", "weld.sd", "weld"},
                  weld.string()) != 0) {
    std::cerr << "[FAIL] weld model generation\n";
    rc = 1;
  } else if (std::filesystem::exists(weld / "sdlib.hpp") ||
             any_lib_header(weld) ||
             compile_generated_cpp(cxx, weld.string(),
                                   {"weld_dyn.cpp", "weld_sar.cpp",
                                    "sdlib.cpp"}) != 0) {
    std::cerr << "[FAIL] weld model C++20 compile\n";
    rc = 1;
  }

  std::filesystem::path sph = "generated/cpp/edges/sphere";
  std::filesystem::remove_all(sph);
  std::filesystem::create_directories(sph);
  if (run_program(sdfast.string(),
                  {"-lcpp", "-ge", sphere.string(), "sphere"},
                  sph.string()) != 0) {
    std::cerr << "[FAIL] sphere generation\n";
    rc = 1;
  } else if (std::filesystem::exists(sph / "sdlib.hpp") ||
             any_lib_header(sph) ||
             compile_generated_cpp(cxx, sph.string(),
                                   {"sphere_dyn.cpp", "sphere_sar.cpp",
                                    "sdlib.cpp"}) != 0) {
    std::cerr << "[FAIL] sphere C++20 compile\n";
    rc = 1;
  }

  if (rc == 0)
    std::cout << "[PASS] cpp edge cases\n";
  return rc;
}

int cpp_test() {
  std::filesystem::path source = SDFAST_SOURCE_DIR;
  std::filesystem::path sdfast = SDFAST_BIN_PATH;
  const std::string cxx = SDFAST_CXX_COMPILER;
  int rc = 0;
  for (const Model& model : kModels) {
    const char* formulation = model.order_n ? "ordern" : "kane";
    std::filesystem::path golden_dir =
        source / "tests" / "golden" / "c" / formulation / model.id;
    std::filesystem::path sd = golden_dir / (std::string(model.id) + ".sd");
    std::string base = sd.stem().string();
    std::string cls = class_name_of(base);
    std::filesystem::path work =
        std::filesystem::path("generated/cpp") / formulation / model.id;
    std::filesystem::remove_all(work);
    std::filesystem::create_directories(work);
    std::string label = std::string("cpp/") + formulation + "/" + model.id;
    int model_rc = 0;
    if (run_sdfast(sdfast, "cpp", model.order_n, sd, base, work) != 0) {
      std::cerr << "[FAIL] " << label << " sdfast\n";
      rc = 1;
      continue;
    }
    SdOutputNames names = sd_output_names("cpp", base);
    auto spellings = path_spellings(sd);
    struct Piece {
      std::string filename;
      std::filesystem::path golden;
      bool inits;
      bool library;
    };
    std::vector<Piece> pieces = {
        {names.dyn, golden_dir / (base + "_dyn.c"), true, false},
        {names.sar, golden_dir / (base + "_sar.c"), false, false},
        {names.lib, source / "tests" / "golden" / "lib" / "sdlib.c", false,
         true},
        {names.info, golden_dir / (base + "_info"), false, false},
    };
    for (const auto& piece : pieces) {
      std::filesystem::path actual_path = work / piece.filename;
      if (!std::filesystem::exists(actual_path) ||
          !std::filesystem::exists(piece.golden)) {
        std::cerr << "[FAIL] " << label << " missing " << piece.filename
                  << "\n";
        model_rc = 1;
        continue;
      }
      std::string actual = piece.library
                               ? normalize_library(read_file(actual_path),
                                                   spellings)
                               : normalize_generated(read_file(actual_path),
                                                     spellings);
      std::string golden = piece.library
                               ? normalize_library(read_file(piece.golden), {})
                               : normalize_generated(read_file(piece.golden),
                                                     {});
      std::string report;
      bool ok = piece.filename == names.info
                    ? compare_texts(actual, golden, {}, report)
                    : compare_cpp_to_c(actual, golden, {}, report, piece.inits);
      if (!ok) {
        std::cerr << "[FAIL] " << label << " " << piece.filename << "\n"
                  << report;
        model_rc = 1;
      }
    }
    if (compile_generated_cpp(cxx, work.string(),
                              {names.dyn, names.sar, names.lib}) != 0) {
      std::cerr << "[FAIL] " << label << " strict C++20\n";
      model_rc = 1;
    }
    std::string defs = read_file(work / names.defs);
    std::string dyn = read_file(work / names.dyn);
    std::string sar = read_file(work / names.sar);
    std::string lib = read_file(work / names.lib);
    bool structure = true;
    structure &= require_text(label, defs, ("class " + cls).c_str(), true);
    structure &= require_text(label, defs, "static constexpr int kNq", true);
    structure &= require_text(label, defs, "std::span<double, kNq>", true);
    structure &= require_text(label, defs, "struct sdgtopo_t", true);
    structure &= require_text(label, defs, "sduforce", true);
    structure &= require_text(label, defs, "int lasterr_{0}", true);
    structure &= require_text(label, defs, "int lastrou_{0}", true);
    structure &= require_text(label, defs, "step_{}", true);
    structure &= require_text(label, defs, "#include \"sdlib.hpp\"", false);
    structure &= require_text(label, defs, "SDFAST_ERROR_DEFINED", false);
    structure &= require_text(label, defs, "namespace sdfast", true);
    structure &= require_text(label, defs, "struct Error", false);
    structure &= require_text(label, defs, "Error&", false);
    structure &= require_text(label, defs, "void sdseterr(int routine", true);
    structure &= require_text(label, defs, "&lasterr_", true);
    structure &= require_text(label, defs, "#define q ", false);
    structure &= require_text(label, defs, "sdgstate_.q_", false);
    structure &= require_text(label, defs, "[[maybe_unused]]", false);
    structure &= require_text(label, dyn, (cls + "::").c_str(), true);
    structure &= require_text(label, dyn, "using namespace sdfast;", true);
    structure &= require_text(label, dyn, "#define sdseterr", false);
    structure &= require_text(label, dyn, "sdseterr(", true);
    structure &= require_text(label, dyn, (cls + "::" + cls + "()").c_str(),
                              true);
    structure &= require_text(label, sar, "#define step step_", true);
    structure &= require_text(label, lib, "namespace sdfast", true);
    structure &= require_text(label, lib, "struct Error", false);
    structure &= require_text(label, lib, "Error&", false);
    structure &= require_text(label, lib, "SDFAST_ERROR_DEFINED", false);
    structure &= require_text(label, lib, "void sdseterr", false);
    structure &= require_text(label, lib, "#define", false);
    structure &= require_text(label, lib, "int *lasterr", true);
    structure &= require_text(label, lib, "*lasterr = 46", true);
    structure &= require_text(label, lib, "*lastrou = 62", true);
    structure &= require_text(label, lib, "#include \"", false);
    if (std::filesystem::exists(work / "sdlib.hpp") || any_lib_header(work)) {
      std::cerr << "[FAIL] " << label << " wrote a library header\n";
      structure = false;
    }
    if (!structure)
      model_rc = 1;
    rc |= model_rc;
    if (model_rc == 0)
      std::cout << "[PASS] " << label << "\n";
  }
  rc |= run_fbar_parity(source, sdfast);
  rc |= cpp_edge_cases(source, sdfast, cxx);
  return rc;
}

int golden_test(bool update) {
  std::filesystem::path source = SDFAST_SOURCE_DIR;
  std::filesystem::path sdfast = SDFAST_BIN_PATH;
  int rc = 0;
  for (const char* lang : {"c", "fortran"}) {
    for (const Model& model : kModels)
      rc |= check_one(update, source, sdfast, lang, model);
  }
  return rc;
}

int numeric_test(bool update) {
  std::filesystem::path source = SDFAST_SOURCE_DIR;
  std::filesystem::path sdfast = SDFAST_BIN_PATH;
  std::filesystem::path stdout_c = std::filesystem::absolute("generated/numeric/fbar_c.out");
  std::filesystem::path stdout_f = std::filesystem::absolute("generated/numeric/fbar_f.out");
  std::filesystem::create_directories(stdout_c.parent_path());

  if (!compile_and_run_fbar("c", source, sdfast, "generated/numeric/c", stdout_c))
    return 1;

  std::string c_text = read_file(stdout_c);
  std::filesystem::path reference =
      source / "tests/golden/numeric/fbar_c_stdout.txt";

  if (update) {
    if (!write_file(reference, c_text)) {
      std::cerr << "[FAIL] cannot write " << reference << "\n";
      return 1;
    }
    std::cout << "[WROTE] " << reference.lexically_relative(source) << "\n";
  } else if (!std::filesystem::exists(reference)) {
    std::cerr << "[FAIL] missing " << reference << "\n";
    return 1;
  }

  bool have_fortran = std::string(SDFAST_FORTRAN_COMPILER).size() > 0;
  bool fortran_ok = true;
  if (have_fortran) {
    fortran_ok = compile_and_run_fbar("fortran", source, sdfast,
                                      "generated/numeric/fortran", stdout_f);
    if (!fortran_ok)
      return 1;
  }

  if (update)
    return 0;

  CompareOptions traj;
  traj.rel_tol = kTrajectoryRelTol;
  traj.abs_tol = kTrajectoryAbsTol;

  auto c_nums = extract_numbers(c_text);
  auto ref_nums = extract_numbers(read_file(reference));
  std::string report;
  if (!compare_number_lists(c_nums, ref_nums, traj, report)) {
    std::cerr << "[FAIL] fbar C stdout vs reference\n" << report;
    return 1;
  }
  std::cout << "[PASS] fbar C trajectory (" << c_nums.size() << " values)\n";

  if (have_fortran) {
    auto f_nums = extract_numbers(read_file(stdout_f));
    if (!compare_number_lists(f_nums, ref_nums, traj, report)) {
      std::cerr << "[FAIL] fbar Fortran stdout vs reference\n" << report;
      return 1;
    }
    if (!compare_number_lists(c_nums, f_nums, traj, report)) {
      std::cerr << "[FAIL] fbar C vs Fortran\n" << report;
      return 1;
    }
    std::cout << "[PASS] fbar Fortran trajectory (" << f_nums.size()
              << " values)\n";
  }
  return 0;
}
