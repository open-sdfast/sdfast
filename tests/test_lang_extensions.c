/* Copyright 2026 Michael Sherman
 *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may not
 * use this file except in compliance with the License. You may obtain a copy
 * of the License at http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

/* Exercises the LANG_CLASS parameterization. ANSI C must keep the
 * historical declaration text. C++ must print spans, constexpr names,
 * and Class:: qualifiers. A pendulum smoke run checks that sdfast -lc++
 * finishes and writes those forms into the generated files. */

#include "calc.h"
#include "calcprot.h"
#include "decl.h"
#include "language.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32)
#include <direct.h>
#define change_dir _chdir
#else
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>
#define change_dir chdir
#endif

static int g_failures;

static void fail_msg(const char* what, const char* detail)
{
    fprintf(stderr, "FAIL %s: %s\n", what, detail);
    g_failures++;
}

static void expect_true(const char* what, int cond)
{
    if (!cond)
        fail_msg(what, "condition is false");
}

static void expect_streq(const char* what, const char* got, const char* want)
{
    if (got == NULL || strcmp(got, want) != 0) {
        fprintf(stderr, "FAIL %s:\n got: %s\nwant: %s\n",
                what, got ? got : "(null)", want);
        g_failures++;
    }
}

static void expect_contains(const char* what, const char* text,
                            const char* needle)
{
    if (text == NULL || strstr(text, needle) == NULL) {
        fprintf(stderr, "FAIL %s: missing [%s]\n----- text -----\n%s\n"
                "----------------\n",
                what, needle, text ? text : "(null)");
        g_failures++;
    }
}

/* fopen("w") stores CRLF on Windows. A definition's '{' is the first
 * character of the next line for either ending. */
static int brace_follows(const char* text, const char* signature)
{
    const char* at;

    if (text == NULL || signature == NULL)
        return 0;
    at = strstr(text, signature);
    if (at == NULL)
        return 0;
    at += strlen(signature);
    if (*at == '\r')
        at++;
    return *at == '\n' && at[1] == '{';
}

static void expect_absent(const char* what, const char* text,
                          const char* needle)
{
    if (text != NULL && strstr(text, needle) != NULL) {
        fprintf(stderr, "FAIL %s: unexpected [%s]\n----- text -----\n%s\n"
                "----------------\n",
                what, needle, text);
        g_failures++;
    }
}

/* A prototype's ';' shares the line with the closing ')'. A line that
 * is only ';' is the old artifact. Lines that contain '(' and end in
 * ';' must end in ");", so constexpr members and "};" are left alone.
 * prototypes_only: every ';' in the text is a prototype terminator. */
static void expect_prototypes_same_line(const char* what, const char* text,
                                        int prototypes_only)
{
    const char* p;
    int closers = 0;

    if (text == NULL) {
        fail_msg(what, "no text");
        return;
    }
    for (p = text; *p != '\0';) {
        const char* nl = strchr(p, '\n');
        const char* end = nl != NULL ? nl : p + strlen(p);
        const char* s = p;
        const char* e = end;
        int has_paren = 0;

        while (s < e && (*s == ' ' || *s == '\t' || *s == '\r'))
            s++;
        while (e > s && (e[-1] == ' ' || e[-1] == '\t' || e[-1] == '\r'))
            e--;
        if (e == s + 1 && *s == ';') {
            fail_msg(what, "semicolon is on its own line");
            if (nl == NULL)
                break;
            p = nl + 1;
            continue;
        }
        if (e > s) {
            const char* r;
            for (r = s; r < e; r++) {
                if (*r == '(')
                    has_paren = 1;
            }
        }
        /* "};" ends a class or a default lambda, not a prototype. */
        if (e > s && e[-1] == ';' && !(e >= s + 2 && e[-2] == '}')) {
            int closed = e >= s + 2 && e[-2] == ')';

            if (prototypes_only && !closed)
                fail_msg(what, "';' is not immediately after ')'");
            if (has_paren && !closed)
                fail_msg(what, "prototype does not end with );");
            if (closed)
                closers++;
        }
        if (nl == NULL)
            break;
        p = nl + 1;
    }
    if (closers == 0)
        fail_msg(what, "no prototype ending in );");
}

static char* capture_decl(void (*emit)(FILE* fp))
{
    FILE* fp;
    long n;
    char* buf;

    efprintf_reset_state();
    model_header = NULL;
    proto_only = 0;
    lexlev = Lang->stmt_lexlev;
    fp = fopen("lang_ext_capture.txt", "wb+");
    if (!fp) {
        perror("lang_ext_capture.txt");
        fail_msg("capture", "fopen failed");
        return NULL;
    }
    emit(fp);
    if (fflush(fp) != 0) {
        fail_msg("capture", "fflush failed");
        fclose(fp);
        return NULL;
    }
    n = ftell(fp);
    if (n < 0) {
        fail_msg("capture", "ftell failed");
        fclose(fp);
        return NULL;
    }
    buf = (char*)malloc((size_t)n + 1);
    if (!buf) {
        fail_msg("capture", "malloc failed");
        fclose(fp);
        return NULL;
    }
    rewind(fp);
    if (fread(buf, 1, (size_t)n, fp) != (size_t)n) {
        fail_msg("capture", "fread failed");
        free(buf);
        fclose(fp);
        return NULL;
    }
    buf[n] = '\0';
    fclose(fp);
    return buf;
}

static void check_table(void)
{
    char buf[256];
    const unsigned cpp_need =
        LANG_C_FAMILY | LANG_DECL_IN_ARGLIST | LANG_MODEL_HEADER |
        LANG_TRIM_FUNC_TYPE | LANG_ZERO_UNINIT | LANG_EMPTY_RANGE |
        LANG_CLASS;

    expect_true("C++ flags", (Cpp_language.flags & cpp_need) == cpp_need);
    expect_true("C++ uses block comments",
                (Cpp_language.flags & LANG_LINE_COMMENTS) == 0);
    expect_true("ANSI has no LANG_CLASS",
                (ANSIC_language.flags & LANG_CLASS) == 0);
    expect_true("Fortran has no LANG_CLASS",
                (FORTRAN_language.flags & LANG_CLASS) == 0);

    expect_streq("ANSI header suffix", ANSIC_language.header_suffix, ".h");
    expect_streq("C++ header suffix", Cpp_language.header_suffix, ".hpp");
    expect_streq("ANSI inst suffix", ANSIC_language.inst_suffix, "_");
    expect_streq("C++ inst suffix", Cpp_language.inst_suffix, "_");

    expect_streq("ANSI header open", ANSIC_language.header_b,
                 "#ifdef __cplusplus\nextern \"C\" {\n#endif\n");
    expect_streq("ANSI header close", ANSIC_language.header_e,
                 "#ifdef __cplusplus\n}\n#endif\n");
    expect_streq("C++ header open", Cpp_language.header_b,
                 "class %s {\npublic:\n");
    expect_streq("C++ header close", Cpp_language.header_e, "};\n");

    expect_streq("ANSI lib open", ANSIC_language.lib_b, "");
    expect_streq("ANSI lib close", ANSIC_language.lib_e, "");
    expect_streq("C++ lib open", Cpp_language.lib_b, "namespace sdfast {\n");
    expect_streq("C++ comment open", Cpp_language.begin_cmt, "/* ");
    expect_streq("C++ comment close", Cpp_language.end_cmt, " */\n");
    expect_true("C++ comment indent", Cpp_language.cmt_indent == -3);
    expect_streq("C++ lib close", Cpp_language.lib_e,
                 "} /* namespace sdfast */\n");

    expect_streq("ANSI casts", ANSIC_language.single_ptr_cast, "(float*)");
    expect_streq("ANSI double cast", ANSIC_language.double_ptr_cast,
                 "(double*)");
    expect_streq("C++ casts", Cpp_language.single_ptr_cast, "(float*)");
    expect_streq("C++ double cast", Cpp_language.double_ptr_cast, "(double*)");
    expect_streq("ANSI nest open", ANSIC_language.nest_b, "{\n");
    expect_streq("C++ nest close", Cpp_language.nest_e, "},\n");
    expect_true("shared diag preamble",
                ANSIC_language.diag_preamble == Cpp_language.diag_preamble);
    expect_contains("diag unused-parameter", ANSIC_language.diag_preamble,
                    "-Wunused-parameter");
    expect_absent("diag maybe_unused", ANSIC_language.diag_preamble,
                  "maybe_unused");

    snprintf(buf, sizeof buf, ANSIC_language.const_int_decl, "SD", "NQ", 3);
    expect_streq("ANSI size constant", buf, "#define SD_NQ 3\n");
    snprintf(buf, sizeof buf, Cpp_language.const_int_decl, "Nq", 3);
    expect_streq("C++ size constant", buf,
                 "    static constexpr int kNq = 3;\n");

    SET_PREFIX("sd");
    gSinglePrecision = 0;

    SET_LANGUAGE(&ANSIC_language);
    efprintf_reset_state();
    esprintf(buf, ANSIC_language.field_define_fmt, "q", "gstate", "q");
    expect_streq("ANSI field define", buf, "#define q (sdgstate_.q_)\n");
    efprintf_reset_state();
    esprintf(buf, ANSIC_language.integ_func_type);
    expect_streq("ANSI integ func", buf,
                 "double , double [], double [], double [], int*");
    efprintf_reset_state();
    esprintf(buf, ANSIC_language.root_func_type);
    expect_streq("ANSI root func", buf, "double [], double [], double []");

    SET_LANGUAGE(&Cpp_language);
    efprintf_reset_state();
    esprintf(buf, Cpp_language.field_define_fmt, "q", "gstate", "q");
    expect_streq("C++ field define", buf, "#define q (sdgstate_.q_)\n");
    efprintf_reset_state();
    esprintf(buf, Cpp_language.integ_func_type);
    expect_streq("C++ integ func", buf,
                 "const std::function<void(double , double *, "
                 "double *, double *, int*)>&");
    efprintf_reset_state();
    esprintf(buf, Cpp_language.root_func_type);
    expect_streq("C++ root func", buf,
                 "const std::function<void(double *, double *, double *)>&");
}

static struct user_type g_arr;

static void prepare_extent_type(void)
{
    memset(&g_arr, 0, sizeof g_arr);
    declare_type(NULL, DECL_NOPRINT,
                 &g_arr, VT_ARRAY, "tArr_nq", (unsigned)7, (unsigned)0,
                 (struct user_type*)NULL);
    g_arr.extent = "kNq";
}

static void emit_ansi_qualified_attempt(FILE* fp)
{
    declare_proc(fp, DECL_FORWARD, "state",
                 VT_ARRAY, "qin", (unsigned)3, (unsigned)0,
                 VT_REAL | VT_BYREF, "err",
                 0);
}

static void emit_forward_init(FILE* fp)
{
    declare_proc(fp, DECL_FORWARD, "init", 0);
}

static void emit_define_init(FILE* fp)
{
    declare_proc(fp, 0, "init", 0);
}

static void emit_forward_spans(FILE* fp)
{
    declare_proc(fp, DECL_FORWARD, "state",
                 VT_USER, &g_arr, "qin",
                 VT_USER | VT_CONST, &g_arr, "qc",
                 VT_VECTOR, "v",
                 VT_MATRIX, "mmat",
                 VT_SARRAY, "name", "neq", (char*)NULL,
                 VT_REAL | VT_BYREF, "err",
                 VT_ARRAY, "grid", (unsigned)2, (unsigned)4, (unsigned)0,
                 0);
}

static void emit_outline_spans(FILE* fp)
{
    declare_proc(fp, 0, "state",
                 VT_USER, &g_arr, "qin",
                 VT_DUP, "dqin",
                 0);
}

static void emit_unqualified_outline(FILE* fp)
{
    declare_proc(fp, 0, "state",
                 VT_USER, &g_arr, "qin",
                 0);
}

static void emit_struct_and_local(FILE* fp)
{
    declare_vars(fp, DECL_STRUCT, VT_VECTOR, "q", 0);
    declare_vars(fp, 0, VT_ARRAY, "work", (unsigned)6, (unsigned)0, 0);
}

static void emit_instance(FILE* fp)
{
    declare_vars(fp, DECL_GLOBAL | DECL_EXTERN,
                 VT_TYPENAME, "gstate_t", "gstate",
                 0);
}

static char g_func_proto[256];

static void emit_callback(FILE* fp)
{
    declare_proc(fp, DECL_PACKED, "vinteg",
                 pack_func_param("func", g_func_proto),
                 packvar(0));
}

static void check_declarations(void)
{
    char* text;

    prepare_extent_type();
    SET_PREFIX("sd");
    gSinglePrecision = 0;

    SET_LANGUAGE(&ANSIC_language);
    SET_CLASS_NAME("Fbar");
    text = capture_decl(emit_ansi_qualified_attempt);
    expect_contains("ANSI proc", text, "void sdstate(");
    expect_contains("ANSI array", text, "double qin[3]");
    expect_contains("ANSI byref", text, "double *err");
    expect_absent("ANSI no class", text, "Fbar::");
    expect_absent("ANSI no span", text, "span");
    expect_prototypes_same_line("ANSI forward", text, 1);
    free(text);

    text = capture_decl(emit_forward_init);
    expect_contains("ANSI no-arg prototype", text, "void sdinit(void);");
    expect_prototypes_same_line("ANSI no-arg prototype", text, 1);
    free(text);

    text = capture_decl(emit_define_init);
    expect_contains("ANSI no-arg definition", text, "void sdinit(void)\n{");
    free(text);

    text = capture_decl(emit_instance);
    expect_contains("ANSI instance", text, "sdgstate_");
    free(text);

    SET_LANGUAGE(&Cpp_language);
    SET_CLASS_NAME("Fbar");
    text = capture_decl(emit_forward_spans);
    expect_contains("forward proc", text, "void sdstate(");
    expect_absent("forward unqualified", text, "Fbar::sdstate");
    expect_contains("forward span", text, "std::span<double, kNq> qin");
    expect_contains("forward const span", text,
                    "std::span<const double, kNq> qc");
    expect_contains("forward vector", text, "std::span<double, 3> v");
    expect_contains("forward matrix", text, "double mmat[3][3]");
    expect_contains("forward sarray", text, "double name[]");
    expect_contains("forward byref", text, "double *err");
    expect_contains("forward rank2", text, "double grid[2][4]");
    expect_absent("forward no qualified extent", text, "Fbar::kNq");
    expect_prototypes_same_line("C++ forward", text, 1);
    free(text);

    text = capture_decl(emit_forward_init);
    expect_contains("C++ no-arg prototype", text, "void sdinit();");
    expect_prototypes_same_line("C++ no-arg prototype", text, 1);
    free(text);

    text = capture_decl(emit_define_init);
    expect_contains("C++ no-arg definition", text, "void Fbar::sdinit()\n{");
    free(text);

    text = capture_decl(emit_outline_spans);
    expect_contains("outline proc", text, "void Fbar::sdstate(");
    expect_contains("outline extent", text,
                    "std::span<double, Fbar::kNq> qin");
    expect_contains("outline dup", text,
                    "std::span<double, Fbar::kNq> dqin");
    expect_contains("outline body", text, ")\n{");
    free(text);

    SET_CLASS_NAME(NULL);
    text = capture_decl(emit_unqualified_outline);
    expect_contains("library proc", text, "void sdstate(");
    expect_absent("library no qualifier", text, "Fbar::");
    expect_contains("library extent token", text, "std::span<double, kNq> qin");
    free(text);

    SET_CLASS_NAME("Fbar");
    text = capture_decl(emit_struct_and_local);
    expect_contains("struct field", text, "double q_[3]");
    expect_contains("local array", text, "double work[6]");
    expect_absent("owning arrays stay arrays", text, "span");
    free(text);

    text = capture_decl(emit_instance);
    expect_contains("C++ instance", text, "sdgstate_");
    free(text);

    SET_CLASS_NAME(NULL);
    efprintf_reset_state();
    esprintf(g_func_proto, Cpp_language.integ_func_type);
    text = capture_decl(emit_callback);
    /* The std::function type is longer than the line limit, so the
     * name can sit on the following line. */
    expect_contains("C++ callback type", text,
                    "const std::function<void(double , double *, "
                    "double *, double *, int*)>&");
    expect_contains("C++ callback name", text, "func");
    expect_absent("C++ callback not a pointer", text, "(*func)");
    expect_absent("C++ library callback unqualified", text, "::sdvinteg");
    free(text);

    SET_LANGUAGE(&ANSIC_language);
    efprintf_reset_state();
    esprintf(g_func_proto, ANSIC_language.integ_func_type);
    text = capture_decl(emit_callback);
    expect_contains("ANSI callback", text,
                    "void (*func)(double , double [], double [], "
                    "double [], int*)");
    free(text);
}

static int command_status(int st)
{
    if (st < 0)
        return -1;
#if defined(_WIN32)
    return st;
#else
    if (WIFEXITED(st))
        return WEXITSTATUS(st);
    return -1;
#endif
}

static char* read_file(const char* path)
{
    FILE* fp;
    long n;
    char* buf;

    fp = fopen(path, "rb");
    if (!fp)
        return NULL;
    if (fseek(fp, 0, SEEK_END) != 0) {
        fclose(fp);
        return NULL;
    }
    n = ftell(fp);
    if (n < 0) {
        fclose(fp);
        return NULL;
    }
    buf = (char*)malloc((size_t)n + 1);
    if (!buf) {
        fclose(fp);
        return NULL;
    }
    rewind(fp);
    if (fread(buf, 1, (size_t)n, fp) != (size_t)n) {
        free(buf);
        fclose(fp);
        return NULL;
    }
    buf[n] = '\0';
    fclose(fp);
    return buf;
}

static int write_text(const char* path, const char* text)
{
    FILE* fp = fopen(path, "wb");
    size_t n;
    if (!fp)
        return -1;
    n = strlen(text);
    if (fwrite(text, 1, n, fp) != n) {
        fclose(fp);
        return -1;
    }
    return fclose(fp);
}

/* Both smoke runs use the basename "pend", so a run that does not
 * rewrite these files would otherwise be graded on the previous run. */
static int clear_smoke_outputs(const char* work)
{
    static const char* const names[] = {
        "pend_defs.hpp", "pend_dyn.cpp", "pend_sar.cpp", "pend_info",
        "sdlib.cpp", "stdout.txt", "stderr.txt",
        "pend_defs.h", "pend_dyn.c", "pend_sar.c", "sdlib.c",
        NULL
    };
    const char* const* name;

    for (name = names; *name; name++) {
        char path[1024];
        int n = snprintf(path, sizeof path, "%s/%s", work, *name);

        if (n < 0 || (size_t)n >= sizeof path) {
            fail_msg("smoke cleanup", "path is too long");
            return -1;
        }
        if (remove(path) != 0 && errno != ENOENT) {
            perror(path);
            fail_msg("smoke cleanup", "cannot remove output");
            return -1;
        }
    }
    return 0;
}

static int run_sdfast(const char* work, const char* extra_args,
                      const char* sd_path, const char* base)
{
    char cmd[4096];
    int n;

#if defined(_WIN32)
    n = snprintf(cmd, sizeof cmd,
                 "cd /d \"%s\" && \"%s\" %s \"%s\" %s >stdout.txt 2>stderr.txt",
                 work, SDFAST_BIN_PATH, extra_args, sd_path, base);
#else
    n = snprintf(cmd, sizeof cmd,
                 "cd \"%s\" && \"%s\" %s \"%s\" %s >stdout.txt 2>stderr.txt",
                 work, SDFAST_BIN_PATH, extra_args, sd_path, base);
#endif
    if (n < 0 || (size_t)n >= sizeof cmd) {
        fail_msg("smoke command", "path is too long");
        return -1;
    }
    return command_status(system(cmd));
}

static void check_smoke_texts(const char* tag, const char* defs_name,
                              const char* dyn_name)
{
    char* defs = read_file(defs_name);
    char* dyn = read_file(dyn_name);
    char* lib = read_file("sdlib.cpp");

    if (!defs)
        fail_msg(tag, "missing defs header");
    if (!dyn)
        fail_msg(tag, "missing dyn cpp");
    expect_contains(tag, defs, "class Pend");
    expect_contains(tag, defs, "static constexpr int kNq");
    expect_contains(tag, defs, "std::span<");
    expect_contains(tag, defs, "void sdstate(");
    expect_contains(tag, defs, "void sdinit();");
    expect_contains(tag, defs, "int lasterr_{0}");
    expect_contains(tag, defs, "int lastrou_{0}");
    expect_contains(tag, defs, "void sdseterr(int routine");
    expect_contains(tag, defs, "namespace sdfast");
    expect_absent(tag, defs, "SDFAST_ERROR_DEFINED");
    expect_absent(tag, defs, "struct Error");
    expect_prototypes_same_line(tag, defs, 0);
    expect_absent(tag, defs, "Pend::sd");
    expect_absent(tag, defs, "[[maybe_unused]]");
    expect_absent(tag, defs, "-Wunused-parameter");
    expect_absent(tag, defs, "sdlib.hpp");
    if (!brace_follows(dyn, "void Pend::sdinit()"))
        fail_msg(tag, "'{' is not on the line after void Pend::sdinit()");
    expect_contains(tag, dyn, "Pend::sd");
    expect_contains(tag, dyn, "std::span<");
    expect_contains(tag, dyn, "Pend::kNq");
    expect_contains(tag, dyn, "-Wunused-parameter");
    expect_contains(tag, lib, "#include <span>");
    expect_contains(tag, lib, "#include <functional>");
    expect_contains(tag, lib, "namespace sdfast {");
    expect_contains(tag, lib, "} /* namespace sdfast */");
    expect_contains(tag, lib, "int *lasterr");
    expect_contains(tag, lib, "*lasterr = 46");
    expect_absent(tag, lib, "SDFAST_ERROR_DEFINED");
    expect_absent(tag, lib, "void sdseterr");
    expect_absent(tag, lib, "#define");
    expect_absent(tag, lib, "Pend::");
    expect_absent(tag, lib, "#include \"");
    expect_absent(tag, lib, "sdlib.hpp");
    free(defs);
    free(dyn);
    free(lib);
}

static void check_smoke(void)
{
    char src[1024];
    char work_defs[1024];
    char* pend;
    char* lang;
    int st;
    const char* work = "lang_smoke";

    snprintf(src, sizeof src, "%s/examples/cpp/pend.sd", SDFAST_SOURCE_DIR);
#if defined(_WIN32)
    if (_mkdir(work) != 0 && errno != EEXIST) {
#else
    if (mkdir(work, 0755) != 0 && errno != EEXIST) {
#endif
        perror(work);
        fail_msg("smoke", "mkdir failed");
        return;
    }

    if (clear_smoke_outputs(work) != 0)
        return;
    st = run_sdfast(work, "-lc++ -ge", src, "pend");
    if (st != 0) {
        char* err = read_file("lang_smoke/stderr.txt");
        fprintf(stderr, "sdfast -lc++ failed (%d)\n%s\n", st,
                err ? err : "(no stderr)");
        free(err);
        fail_msg("smoke -lc++", "generator failed");
        return;
    }

    if (change_dir(work) != 0) {
        perror(work);
        fail_msg("smoke", "change_dir failed");
        return;
    }
    check_smoke_texts("pend -lc++", "pend_defs.hpp", "pend_dyn.cpp");
    if (change_dir("..") != 0) {
        fail_msg("smoke", "change_dir back failed");
        return;
    }
    pend = read_file(src);
    if (!pend) {
        fail_msg("smoke", "cannot read pend.sd");
        return;
    }
    lang = strstr(pend, "language = c\n");
    if (!lang) {
        fail_msg("smoke", "pend.sd has no language = c line");
        free(pend);
        return;
    }
    {
        char* rewritten;
        size_t head = (size_t)(lang - pend);
        const char* repl = "language = c++\n";
        size_t old_n = strlen("language = c\n");
        rewritten = (char*)malloc(strlen(pend) + 8);
        if (!rewritten) {
            fail_msg("smoke", "malloc failed");
            free(pend);
            return;
        }
        memcpy(rewritten, pend, head);
        memcpy(rewritten + head, repl, strlen(repl));
        strcpy(rewritten + head + strlen(repl), pend + head + old_n);
        snprintf(work_defs, sizeof work_defs, "%s/pend_cxx.sd", work);
        if (write_text(work_defs, rewritten) != 0) {
            fail_msg("smoke", "cannot write pend_cxx.sd");
            free(rewritten);
            free(pend);
            return;
        }
        free(rewritten);
    }
    free(pend);

    /* The command cds into the work directory, so the input is the leaf. */
    if (clear_smoke_outputs(work) != 0)
        return;
    st = run_sdfast(work, "-ge", "pend_cxx.sd", "pend");
    if (st != 0) {
        char* err = read_file("lang_smoke/stderr.txt");
        fprintf(stderr, "language = c++ failed (%d)\n%s\n", st,
                err ? err : "(no stderr)");
        free(err);
        fail_msg("smoke language=c++", "generator failed");
        return;
    }
    if (change_dir(work) != 0) {
        fail_msg("smoke", "change_dir failed");
        return;
    }
    check_smoke_texts("pend language=c++", "pend_defs.hpp", "pend_dyn.cpp");
    if (change_dir("..") != 0) {
        fail_msg("smoke", "change_dir back failed");
        return;
    }

    /* two-link is a file-style basename. The class identifier maps
     * the hyphen to an underscore. */
    if (remove("lang_smoke/two-link_defs.hpp") != 0 && errno != ENOENT) {
        fail_msg("smoke", "cannot remove two-link header");
        return;
    }
    st = run_sdfast(work, "-lc++ -gh", src, "two-link");
    if (st != 0) {
        char* err = read_file("lang_smoke/stderr.txt");
        fprintf(stderr, "two-link -lc++ failed (%d)\n%s\n", st,
                err ? err : "(no stderr)");
        free(err);
        fail_msg("smoke two-link", "generator failed");
        return;
    }
    {
        char* header = read_file("lang_smoke/two-link_defs.hpp");
        expect_contains("hyphen class", header, "class Two_link");
        expect_absent("hyphen class", header, "Two-link");
        free(header);
    }
}

int main(void)
{
    expect_true("LF definition brace",
                brace_follows("void Pend::sdinit()\n{", "void Pend::sdinit()"));
    expect_true("CRLF definition brace",
                brace_follows("void Pend::sdinit()\r\n{",
                              "void Pend::sdinit()"));
    expect_true("glued brace rejected",
                !brace_follows("void Pend::sdinit(){", "void Pend::sdinit()"));

    check_table();
    check_declarations();
    check_smoke();
    if (g_failures) {
        fprintf(stderr, "%d language-extension check(s) failed\n", g_failures);
        return 1;
    }
    printf("language extensions: ok\n");
    return 0;
}
