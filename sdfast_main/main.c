/* Copyright 2026 Michael Sherman
 * Copyright 1989-2025 PTC Inc.; 1984-1988 Symbolic Dynamics, Inc.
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

#define SDMAIN

#include "sdfast.h"
#include "sdfaprot.h"
#include "sderror.h"
#include <ctype.h>
#include <locale.h>
#include <stdarg.h>
#include <string.h>

/* These declarations are for the fussy SGI compiler which
 * can't find these static routines otherwise.
 */
static void adj_stats(opstats_t opstats[],  int which);
static void forward_fprintf(FILE* fp, char* fmt, ...);
static int open_defs_header(void);
static void close_defs_header(int announce);
static void include_defs(FILE* F);
static void derive_lib_header(void);
static int open_lib_header(void);
static void close_lib_header(void);
static void emit_lib_prototypes(FILE* hdr);
static void emit_class_public_tail(FILE* hdr);
static void note_defs_leaf(void);

/* Leaf name of {basename}_defs.h, for #include in dyn/sar/aux. */
static char defs_leaf[256];
static char defs_guard[320];
static char lib_hdr_leaf[128];
static char lib_hdr_path[512];
static char lib_hdr_guard[160];
static FILE* lib_header;

static void ident_upper(char* out, size_t n, const char* in)
{
    size_t i = 0;
    int first = 1;

    if (!in || !in[0])
        in = "SD";
    for (; *in && i + 1 < n; in++) {
        unsigned char c = (unsigned char)*in;

        if (c >= 'a' && c <= 'z')
            c = (unsigned char)(c - 'a' + 'A');
        else if (!((c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')))
            c = '_';
        if (first && c >= '0' && c <= '9') {
            if (i + 2 >= n)
                break;
            out[i++] = '_';
        }
        first = 0;
        out[i++] = (char)c;
    }
    out[i] = '\0';
}

static const char* path_leaf(const char* path)
{
    const char* leaf = path;
    const char* p;

    for (p = path; *p; p++) {
        if (*p == '/' || *p == '\\' || *p == ':')
            leaf = p + 1;
    }
    return leaf[0] ? leaf : path;
}

static void emit_one_size(FILE* hdr, const char* pfx,
                         const char* c_name, const char* cxx_stem, int value)
{
    if (Lang->flags & LANG_CLASS)
        fprintf(hdr, Lang->const_int_decl, cxx_stem, value);
    else
        fprintf(hdr, Lang->const_int_decl, pfx, c_name, value);
}

static void emit_size_defines(FILE* hdr, const char* pfx)
{
    if (Lang->flags & LANG_CLASS) {
        fprintf(hdr,
            "\n/* Model sizes. These are static constexpr members, so user\n"
            " * code can use them as array bounds.\n"
            " *\n"
            " * NU (kNu) is the number of rate coordinates, not the number\n"
            " * of user constraints (kNuserc).\n"
            " */\n");
    } else {
        fprintf(hdr,
            "\n/* Model sizes. These are integer constant expressions, so user\n"
            " * code can use them as array bounds.\n"
            " *\n"
            " * The macro prefix is the uppercased -p prefix (SD_NQ, or XX_NQ\n"
            " * with -p xx). Two models in one program need distinct prefixes.\n"
            " *\n"
            " * NU is the number of rate coordinates (the sdinfo \"nu\" line),\n"
            " * not the number of user constraints (NUSERC, sdinfo \"nuserc\").\n"
            " */\n");
    }
    emit_one_size(hdr, pfx, "NBOD", "Nbod", SysI.n);
    emit_one_size(hdr, pfx, "NJNT", "Njnt", SysI.nj);
    emit_one_size(hdr, pfx, "NDOF", "Ndof", SysI.s);
    emit_one_size(hdr, pfx, "NLOOP", "Nloop", SysI.nl);
    emit_one_size(hdr, pfx, "NLDOF", "Nldof", SysI.sl);
    emit_one_size(hdr, pfx, "NBALL", "Nball", SysI.nb);
    emit_one_size(hdr, pfx, "NLBALL", "Nlball", SysI.nlb);
    emit_one_size(hdr, pfx, "NQ", "Nq", SysI.nq);
    emit_one_size(hdr, pfx, "NU", "Nu", SysI.s);
    emit_one_size(hdr, pfx, "NLQ", "Nlq", SysI.nlq);
    emit_one_size(hdr, pfx, "NLU", "Nlu", SysI.sl);
    emit_one_size(hdr, pfx, "NC", "Nc", SysI.nc);
    emit_one_size(hdr, pfx, "NLC", "Nlc", SysI.nlc);
    emit_one_size(hdr, pfx, "NXC", "Nxc", SysI.nxc);
    emit_one_size(hdr, pfx, "NPRESC", "Npresc", SysI.np);
    emit_one_size(hdr, pfx, "NUSERC", "Nuserc", SysI.nu);
}

/* Basename leaf, initial capital, for class Fbar. Hyphens are common
 * in file names and are not legal in an identifier, so two-link
 * becomes Two_link. Other punctuation and a leading digit are left
 * alone. */
static void set_class_from_basename(void)
{
    char name[64];
    const char* base = sdfast_opt.basename ? sdfast_opt.basename : "model";
    const char* leaf = base;
    const char* p;
    size_t n, i;

    for (p = base; *p; p++) {
        if (*p == '/' || *p == '\\')
            leaf = p + 1;
    }
    if (!leaf[0])
        leaf = "Model";
    n = strlen(leaf);
    if (n >= sizeof name)
        n = sizeof name - 1;
    for (i = 0; i < n; i++)
        name[i] = (leaf[i] == '-') ? '_' : leaf[i];
    name[0] = (char)toupper((unsigned char)name[0]);
    name[n] = '\0';
    SET_CLASS_NAME(name);
}

/* User routines this model calls. Types follow the calls
 * (VT_REAL / %t), so -s uses float and the default stays double. */
static void emit_user_prototypes(FILE* hdr)
{
    const char* unk = Lang->unknown_len;

    declare_proc(hdr, DECL_FORWARD, "uforce",
      VT_REAL, "t",
      VT_SARRAY, "q", unk, NULL,
      VT_SARRAY, "u", unk, NULL,
      0);
    if (SysI.np)
        declare_proc(hdr, DECL_FORWARD, "umotion",
          VT_REAL, "t",
          VT_SARRAY, "q", unk, NULL,
          VT_SARRAY, "u", unk, NULL,
          0);
    if (SysI.nu) {
        declare_proc(hdr, DECL_FORWARD, "uperr",
          VT_REAL, "t",
          VT_SARRAY, "q", unk, NULL,
          VT_SARRAY, "errs", unk, NULL,
          0);
        declare_proc(hdr, DECL_FORWARD, "uverr",
          VT_REAL, "t",
          VT_SARRAY, "q", unk, NULL,
          VT_SARRAY, "u", unk, NULL,
          VT_SARRAY, "errs", unk, NULL,
          0);
        declare_proc(hdr, DECL_FORWARD, "uconsfrc",
          VT_REAL, "t",
          VT_SARRAY, "q", unk, NULL,
          VT_SARRAY, "u", unk, NULL,
          VT_SARRAY, "mults", unk, NULL,
          0);
        declare_proc(hdr, DECL_FORWARD, "uaerr",
          VT_REAL, "t",
          VT_SARRAY, "q", unk, NULL,
          VT_SARRAY, "u", unk, NULL,
          VT_SARRAY, "udot", unk, NULL,
          VT_SARRAY, "errs", unk, NULL,
          0);
    }
}

/* Library source name -> declaration header, keeping the directory.
 * libname is set only when this run writes the library source. Otherwise
 * use the same prefix + "lib" + suffix that -gl would choose. */
static void derive_lib_header(void)
{
    char fallback[256];
    const char* libname = sdfast_opt.libname;
    const char* prefix;
    const char* suf;

    if (!libname || !libname[0]) {
        prefix = (sdfast_opt.prefix && sdfast_opt.prefix[0])
                     ? sdfast_opt.prefix : "sd";
        suf = Lang->file_suffix;
        snprintf(fallback, sizeof fallback, "%slib%s", prefix, suf);
        libname = fallback;
    }
    const char* slash = libname;
    const char* p;
    const char* dot;
    size_t dir_n, stem_n;
    char pfx[64];

    for (p = libname; *p; p++) {
        if (*p == '/' || *p == '\\')
            slash = p + 1;
    }
    dir_n = (size_t)(slash - libname);
    dot = strrchr(slash, '.');
    stem_n = (dot && dot != slash) ? (size_t)(dot - slash) : strlen(slash);
    if (stem_n + 5 >= sizeof lib_hdr_leaf)
        stem_n = sizeof lib_hdr_leaf - 5;
    memcpy(lib_hdr_leaf, slash, stem_n);
    memcpy(lib_hdr_leaf + stem_n, ".hpp", 5);
    if (dir_n + strlen(lib_hdr_leaf) + 1 > sizeof lib_hdr_path)
        dir_n = 0;
    memcpy(lib_hdr_path, libname, dir_n);
    memcpy(lib_hdr_path + dir_n, lib_hdr_leaf, strlen(lib_hdr_leaf) + 1);

    ident_upper(pfx, sizeof pfx, lib_hdr_leaf);
    snprintf(lib_hdr_guard, sizeof lib_hdr_guard, "SDFAST_%s", pfx);
}

static int open_lib_header(void)
{
    if (lib_hdr_leaf[0] == '\0')
        derive_lib_header();
    if (openw(&lib_header, lib_hdr_path))
        return 1;
    fprintf(lib_header, "#ifndef %s\n#define %s\n", lib_hdr_guard, lib_hdr_guard);
    fprintf(lib_header, "#include <stdio.h>\n");
    fprintf(lib_header, "#include <span>\n");
    fprintf(lib_header, "#include <functional>\n");
    fputs("\nnamespace sdfast {\n\n", lib_header);
    /* One definition when two prefixed models are included together.
     * The function prototypes below still differ by prefix. */
    fputs("#ifndef SDFAST_ERROR_DEFINED\n"
          "#define SDFAST_ERROR_DEFINED\n"
          "struct Error {\n    int lasterr_;\n    int lastrou_;\n};\n"
          "#endif\n\n",
          lib_header);
    efprintf_reset_state();
    model_header = lib_header;
    return 0;
}

static void close_lib_header(void)
{
    if (!lib_header)
        return;
    fputs("\n} /* namespace sdfast */\n", lib_header);
    fprintf(lib_header, "#endif /* %s */\n", lib_hdr_guard);
    CLOSE_FILE(lib_header);
    lib_header = NULL;
    model_header = NULL;
    efprintf_reset_state();
}

static void emit_one_callback(FILE* hdr, const char* name, const char* params)
{
    const char* cls = gClassName[0] ? gClassName : "Model";

    fprintf(hdr, "    std::function<void(%s&%s)> %s =\n", cls, params, name);
    fprintf(hdr, "        [](%s&%s) {};\n", cls, params);
}

/* Callbacks and error wrappers. Written after the method prototypes,
 * still inside the class. Lambda parameters are unnamed so the header
 * does not need an unused-parameter diagnostic. */
static void emit_class_public_tail(FILE* hdr)
{
    const char* t = gSinglePrecision ? "float" : "double";
    char qsig[80], usig[80], uc[80], ud[80], e[80];

    snprintf(qsig, sizeof qsig, ", %s, std::span<const %s, kNq>", t, t);
    snprintf(usig, sizeof usig, ", std::span<%s, kNu>", t);
    snprintf(uc, sizeof uc, ", std::span<const %s, kNu>", t);
    snprintf(ud, sizeof ud, ", std::span<const %s, kNu>", t);
    snprintf(e, sizeof e, ", std::span<%s, kNuserc>", t);

    fprintf(hdr, "\n");
    {
        char force[240], motion[240], perrsig[240], verrsig[280];
        char cons[280], aerrsig[320];
        snprintf(force, sizeof force, "%s%s", qsig, uc);
        snprintf(motion, sizeof motion, "%s%s", qsig, usig);
        snprintf(perrsig, sizeof perrsig, "%s%s", qsig, e);
        snprintf(verrsig, sizeof verrsig, "%s%s%s", qsig, uc, e);
        snprintf(cons, sizeof cons, "%s%s%s", qsig, uc, e);
        snprintf(aerrsig, sizeof aerrsig, "%s%s%s%s", qsig, uc, ud, e);
        {
            char nm[64];
            snprintf(nm, sizeof nm, "%suforce", gPrefix);
            emit_one_callback(hdr, nm, force);
            snprintf(nm, sizeof nm, "%sumotion", gPrefix);
            emit_one_callback(hdr, nm, motion);
            snprintf(nm, sizeof nm, "%superr", gPrefix);
            emit_one_callback(hdr, nm, perrsig);
            snprintf(nm, sizeof nm, "%suverr", gPrefix);
            emit_one_callback(hdr, nm, verrsig);
            snprintf(nm, sizeof nm, "%suconsfrc", gPrefix);
            emit_one_callback(hdr, nm, cons);
            snprintf(nm, sizeof nm, "%suaerr", gPrefix);
            emit_one_callback(hdr, nm, aerrsig);
        }
    }

    fprintf(hdr, "    void %serror(int* routine, int* errnum)\n", gPrefix);
    fprintf(hdr, "    {\n        sdfast::%serror(err_, routine, errnum);\n    }\n",
            gPrefix);
    fprintf(hdr, "    void %sprinterr(FILE* fnum)\n", gPrefix);
    fprintf(hdr, "    {\n        sdfast::%sprinterr(err_, fnum);\n    }\n",
            gPrefix);
    fprintf(hdr, "    void %sclearerr()\n", gPrefix);
    fprintf(hdr, "    {\n        sdfast::%sclearerr(err_);\n    }\n", gPrefix);
    fprintf(hdr,
            "    void %svrot(std::span<%s, 3> ivec, std::span<%s, 3> rvec,\n"
            "                %s theta, std::span<%s, 3> ovec)\n"
            "    {\n        sdfast::%svrot(err_, ivec, rvec, theta, ovec);\n"
            "    }\n",
            gPrefix, t, t, t, t, gPrefix);
}

static int open_defs_header(void)
{
    FILE* hdr;
    char pfx[64];
    char base_id[64];
    const char* prefix = sdfast_opt.prefix ? sdfast_opt.prefix : "sd";
    const char* base = sdfast_opt.basename ? sdfast_opt.basename : "model";

    if (openw(&hdr, sdfast_opt.hdrname))
        return 1;
    ident_upper(pfx, sizeof pfx, prefix);
    ident_upper(base_id, sizeof base_id, base);
    snprintf(defs_guard, sizeof defs_guard, "SDFAST_%s_%s_DEFS_H", pfx, base_id);
    strncpy(defs_leaf, path_leaf(sdfast_opt.hdrname), sizeof defs_leaf - 1);
    defs_leaf[sizeof defs_leaf - 1] = '\0';

    fprintf(hdr, "#ifndef %s\n#define %s\n", defs_guard, defs_guard);
    fprintf(hdr, "/*\n");
    PRINT_SUBR_STAMP(hdr);
    fprintf(hdr,
        "Public declarations for this model. This is the header to include\n"
        "from user code. Single-precision (-s) prototypes use float.\n"
        "*/\n");
    fprintf(hdr, "#include <stdio.h>\n");
    if (Lang->flags & LANG_CLASS) {
        derive_lib_header();
        fprintf(hdr, "#include <span>\n");
        fprintf(hdr, "#include <functional>\n");
        fprintf(hdr, "#include \"%s\"\n", lib_hdr_leaf);
        fprintf(hdr, Lang->header_b,
                gClassName[0] ? gClassName : "Model");
        emit_size_defines(hdr, pfx);
        fprintf(hdr, "    %s();\n",
                gClassName[0] ? gClassName : "Model");
        /* Structs and method prototypes are filled in as the model is
         * generated. Library prototypes live in sdlib.hpp, not the class. */
        efprintf_reset_state();
        model_header = hdr;
        return 0;
    } else {
        fputs(Lang->header_b, hdr);
    }
    emit_size_defines(hdr, pfx);

    /* Library prototypes come from the same declare_proc lists as the
     * definitions. Bodies are skipped so the calculator state is unchanged.
     * Every public library routine is declared, whether or not this model
     * calls it. The library file itself includes no header. */
    efprintf_reset_state();
    model_header = NULL;
    proto_only = 1;
    PRINT_SDPRERRMSG(hdr);
    PRINT_ERRSTUFF(hdr);
    PRINT_SDLDUSLV(hdr);
    PRINT_SDQRSLV(hdr);
    PRINT_SDLSSLV(hdr);
    PRINT_SDROOT(hdr);
    PRINT_SDINTEG(hdr);
    PRINT_SDDC2ANG(hdr);
    PRINT_SDDC2QUAT(hdr);
    PRINT_SDANG2DC(hdr);
    PRINT_SDQUAT2DC(hdr);
    PRINT_VECSUBS(hdr);
    PRINT_SDSERIALNO(hdr);
    proto_only = 0;
    efprintf_reset_state();
    emit_user_prototypes(hdr);
    efprintf_reset_state();
    model_header = hdr;
    return 0;
}

static void close_defs_header(int announce)
{
    proto_only = 0;
    if (!model_header)
        return;
    if (Lang->flags & LANG_CLASS) {
        /* Header-only runs never enter the dynamics file, which is
         * otherwise where the private state is written. */
        emit_pending_class_layout(model_header);
        emit_class_public_tail(model_header);
    }
    fputs(Lang->header_e, model_header);
    fprintf(model_header, "#endif /* %s */\n", defs_guard);
    CLOSE_FILE(model_header);
    model_header = NULL;
    efprintf_reset_state();
    if (announce && sdfast_opt.verbose)
        printf("Header File %s generated.\n", sdfast_opt.hdrname);
}

/* Header leaf for a source include. Set when the header is written, and
 * also for a source-only run that expects a header from another run. */
static void note_defs_leaf(void)
{
    char fallback[256];
    const char* hdr = sdfast_opt.hdrname;
    const char* base;
    const char* suf;

    if (defs_leaf[0])
        return;
    if (!hdr || !hdr[0]) {
        base = (sdfast_opt.basename && sdfast_opt.basename[0])
                   ? sdfast_opt.basename : "model";
        suf = Lang->header_suffix;
        snprintf(fallback, sizeof fallback, "%s_defs%s", base, suf);
        hdr = fallback;
    }
    strncpy(defs_leaf, path_leaf(hdr), sizeof defs_leaf - 1);
    defs_leaf[sizeof defs_leaf - 1] = '\0';
}

static void include_defs(FILE* F)
{
    if ((Lang->flags & LANG_CLASS) && !defs_leaf[0])
        note_defs_leaf();
    if (defs_leaf[0])
        fprintf(F, "#include \"%s\"\n", defs_leaf);
}

/* Declarations for sdlib.hpp when this run does not write sdlib.cpp.
 * The class header includes that file either way. */
static void emit_lib_prototypes(FILE* hdr)
{
    FILE* saved = model_header;
    int saved_proto = proto_only;

    model_header = NULL;
    proto_only = 1;
    efprintf_reset_state();
    PRINT_SDPRERRMSG(hdr);
    PRINT_ERRSTUFF(hdr);
    PRINT_SDLDUSLV(hdr);
    PRINT_SDQRSLV(hdr);
    PRINT_SDLSSLV(hdr);
    PRINT_SDROOT(hdr);
    PRINT_SDINTEG(hdr);
    PRINT_SDDC2ANG(hdr);
    PRINT_SDDC2QUAT(hdr);
    PRINT_SDANG2DC(hdr);
    PRINT_SDQUAT2DC(hdr);
    PRINT_VECSUBS(hdr);
    PRINT_SDSERIALNO(hdr);
    proto_only = saved_proto;
    model_header = saved;
    efprintf_reset_state();
}

/* Lang->diag_preamble is empty except for languages that suppress
 * unused-name warnings in generated sources. Not written to a header. */
static void emit_diag_preamble(FILE* F)
{
    efprintf(F, "%s", Lang->diag_preamble);
}

/* Location of opcount stats for each routine. */
#define SDSTATE      0
#define SDMOM        1
#define SDSYS        2
#define SDDERIV      3
#define SDRESID      4
#define SDREAC       5
#define SDMFRC       6
#define SDLHS        7
#define SDRHS        8
#define SDLDUDCOMP   9
#define SDLDUBSL    10
#define SDLDUBSD    11
#define SDQRDCOMP   12
#define SDQRBSLV    13
#define SDFS0       14
#define SDFSMULT    15        
#define SDFSFULL    16
#define SDDOWW      17
#define SDDOLTAU    18
#define SDDOINER    19
#define SDDOFS0     20
#define SDDOMM      21
#define SDDOMMLDU   22
#define SDDOVPK     23
#define SDFULLTRQ   24
#define SDUDOT0     25
#define SDUDOTM     26
#define NUM_OP_COUNTS 27

/*======*/
/* main */
/*======*/

int main(int argc, char *argv[])
{
    /* Numeric literals in generated files must use '.' even when the
     * process locale uses a comma. Only LC_NUMERIC is pinned; ctime
     * stamps are unchanged.
     */
    setlocale(LC_NUMERIC, "C");

    string32 DateTime;
    opstats_t opstats[NUM_OP_COUNTS];
    FILE *dynF, *infoF, *libF, *sarF, *F;
    extern char VersionNumber[];
    extern int gProgramSerialNo;
    struct language *Lang_save;
    int i,nonred,exitstat,nxtaux;
    expr lqx,lux,lqdotx,ludotx;
    void (*prfunc)(FILE *, char *, ...);

    nxtaux = 0;

    /* Initialize CPU timer. */
    gStartTime = CPU_SECONDS();

    /* Remember start time of day to use as a stamp in _sar and _dyn to
       verify that both were generated at the same time. */
    gGenerateTime = GETNUMTIME();

    /* Zero out all op counts, just to be sure. */
    for (i=0; i<NUM_OP_COUNTS; i++)
        ZERO_OPCNTS(&opstats[i]);

    parse_cmdline(argc, argv);

    TIME_STAMP(DateTime);

    if (sdfast_opt.verbose) {
        printf("SD/FAST (sdfast %s #%05d)\n", VersionNumber, gProgramSerialNo);
        printf("\nThis run: %s.\n\n", DateTime);
    }

    INIT_CALC(cMaxNumTerms, cMaxNumDOF);

    if (sdfast_opt.verbose) 
        printf("Using %s formulation.\n", 
           sdfast_opt.formulation == OPT_KANE 
           || sdfast_opt.formulation == OPT_DEFAULT
                                                ?         "Kane's" :
           sdfast_opt.formulation == OPT_ORDERN ?         "Order(N)" :
           sdfast_opt.formulation == OPT_EXP ?            "experimental" :
           sdfast_opt.formulation == OPT_EXP2 ?           "experimental2" :
                                                           "???");

    if (GET_INPUTS(&SysI)) {
        fprintf(stderr, "\nUnable to continue due to error during input.\n");
        exit(EXIT_INFILEERR);
    }

    /* At this point space has been allocated for tables in SysI.  Any
     * error returns must first free up the space in SysI.
     */
    if (Lang == &ADSIM_language) {
        fputs("\nADSIM language not supported.\n", stderr);
        exitstat = EXIT_BADCMDLINE;
        goto error_return;
    }

    /* 
     * Note: ordering matters here.  First, SDINIT must be computed
     * so that variables like mtot, iperp, etc. have valid values.
     *
     * Then, SDSTATE must be generated so that variables like rnk, cnk,
     * and com have valid values.
     *
     * Then, the auxiliary routines SDPOS, SDVEL, SDMOM, SDSYS, etc. can
     * be generated.
     *
     * Then, SDLHS and RHS must be generated so that accelerations are 
     * valid.
     *
     * Then, auxiliary routines SDACC, SDANGACC, SDREAC, etc. can be 
     * generated.
     *
     * Want a simple rule?  Generate the routines in the same order that
     * users are supposed to call them.
     */

    if (sdfast_opt.verbose && sdfast_opt.infile) {
        Lang_save = Lang;
        Text_language.subs_offset = Lang->subs_offset;
        Lang = &Text_language;
        eprintf("%{\n");
        PRINT_ROADMAP(stdout);
        eprintf("%}\n");
        Lang = Lang_save;
    }

    declare_sys_types((FILE *)0, DECL_NOPRINT, &SysI);

    /* The Information File */
    if (sdfast_opt.geninfo) {
        if (openw(&infoF, sdfast_opt.infoname)) {
            exitstat = EXIT_FILEERR;
            goto error_return;
        }
        Lang_save = Lang;
        Text_language.subs_offset = Lang->subs_offset;
        Lang = &Text_language;
        efprintf(infoF, "SD/FAST Information File: %s\n", sdfast_opt.infile);
        efprintf(infoF, "Generated %s by SD/FAST, %s formulation\n", DateTime,
           sdfast_opt.formulation == OPT_KANE 
           || sdfast_opt.formulation == OPT_DEFAULT 
                                                ? "Kane's" :
           sdfast_opt.formulation == OPT_ORDERN ? "Order(N)" :
           sdfast_opt.formulation == OPT_EXP ?    "experimental" :
           sdfast_opt.formulation == OPT_EXP2 ?   "experimental2" :
                                                  "???");
        efprintf(infoF, "(sdfast %s #%05d)\n", VersionNumber, gProgramSerialNo);

        PRINT_ROADMAP(infoF);
        PRINT_JTAXIS_DOC(infoF);
        PRINT_SYSTEM_DOC(infoF);

        Lang = Lang_save;
        CLOSE_FILE(infoF);

        if (sdfast_opt.verbose) 
            printf("Information File %s generated.\n", sdfast_opt.infoname);
    }

    /* Qualify model methods. Cleared again before the library file. */
    if (Lang->flags & LANG_CLASS)
        set_class_from_basename();

    /* {basename}_defs.h for languages that have one. Open it before
     * dyn/sar so their definitions are mirrored into it. */
    if ((Lang->flags & LANG_MODEL_HEADER) && sdfast_opt.genhdr) {
        if (open_defs_header()) {
            exitstat = EXIT_FILEERR;
            goto error_return;
        }
    }

    /* The Dynamics File (SDINIT, SDSTATE, SDLHS, SDRHS, SDDERIV, ...) */

    if (!sdfast_opt.gendyn)
        goto dynDone;

    if (openw(&dynF, sdfast_opt.dynname)) {
        exitstat = EXIT_FILEERR;
        goto error_return;
    }
    F = dynF;

    efprintf(dynF, "%{\n");
    PRINT_SUBR_STAMP(dynF);
    efprintf(dynF, "\n");
    PRINT_ROADMAP(dynF);
    efprintf(dynF, "%}");

    declare_sys_types(dynF, 0, &SysI);

    if (Lang->flags & LANG_C_FAMILY) {
        efprintf(dynF,"#include <math.h>\n");
        efprintf(dynF,"#include <stdio.h>\n");
    }
    include_defs(dynF);
    emit_diag_preamble(dynF);

    DECLARE_GLOBALS(dynF, 1/*generate initializations*/);

    if (PRINT_SDINIT(dynF)) {
        fprintf(stderr, "\nUnable to continue due to input model error.\n");
        exitstat = EXIT_INFILEERR;
        goto error_return;
    }
    PRINT_SDST2ANG(F);

    if (SysI.sl > 0) {
        lqx = INUSE(NEW_1dARRAY(cScalarVal, SysI.nlq));
        lux = INUSE(NEW_1dARRAY(cScalarVal, SysI.sl));
        lqdotx = INUSE(NEW_1dARRAY(cScalarVal, SysI.nlq));
        ludotx = INUSE(NEW_1dARRAY(cScalarVal, SysI.sl));
    }
    else {
        lqx = lux = lqdotx = ludotx = NULLEXPR;
    }

    PRINT_SDSTATE(dynF, lqx, lux, lqdotx, &opstats[SDSTATE]);
    PRINT_SDQDOT(dynF);
    PRINT_SDU2QDOT(dynF);
    PRINT_SDPSSTATE(dynF);

    if (sdfast_opt.breakup && openaux(&F, sdfast_opt.dynname, nxtaux++)) {
        exitstat = EXIT_FILEERR;
        goto error_return;
    }

    /* these three routines call no subroutines */
    PRINT_SDDOVPK(F,&opstats[SDDOVPK]); /* sddovpk() or sddoping() */
    PRINT_SDDOLTAU(F,&opstats[SDDOLTAU]);
    PRINT_SDDOINER(F,&opstats[SDDOINER]);

    /* this calls several of the above routines */
    PRINT_SDDOFS0(F,&opstats[SDDOFS0]);
    adj_stats(opstats, SDDOFS0);

    if (sdfast_opt.breakup)
        CLOSE_FILE(F);

    if (sdfast_opt.breakup && openaux(&F, sdfast_opt.dynname, nxtaux++)) {
        exitstat = EXIT_FILEERR;
        goto error_return;
    }

    /* Failure here means mass matrix is singular.  This routine may
     * call sddovpk(), but we won't count it here because we'll assume
     * sddovpk() was called and counted in sddofs0() above.
     *
     * If we're breaking up the Dyn file, we'll tell PRINT_SDDOMM how
     * many aux files it can use, what to use for a base name, and
     * what aux number to start with.  On return nxtaux will contain
     * the number of the next unused aux file.
     */
    if (PRINT_SDDOMM(F, sdfast_opt.breakup ? 40 : 0, sdfast_opt.dynname,
                     &nxtaux, &opstats[SDDOMM])) 
    {
        fprintf(stderr, "\nUnable to continue due to input model error.\n");
        exitstat = EXIT_SINGMASSMAT;
        goto error_return;
    }

    if (sdfast_opt.breakup)
        CLOSE_FILE(F);

    /* Compute the number of ops which will be consumed by the various
     * LDU routines.
     */
    COMPUTE_LDUCOST(SysI.s,
        &opstats[SDLDUDCOMP], &opstats[SDLDUBSL], &opstats[SDLDUBSD]);

    if (sdfast_opt.breakup && openaux(&F, sdfast_opt.dynname, nxtaux++)) {
        exitstat = EXIT_FILEERR;
        goto error_return;
    }

    /* This calls sddomm() and sdldudcomp() */
    PRINT_SDDOMMLDU(F,&opstats[SDDOMMLDU]);
    adj_stats(opstats, SDDOMMLDU);

    /* This calls sddomm() or sddommldu() and calls sddofs0(). */
    PRINT_SDLHS(F, &opstats[SDLHS]);
    adj_stats(opstats, SDLHS);

    PRINT_SDMFRC(F,&opstats[SDMFRC]);

    PRINT_SDEQUIVHT(F);

    PRINT_SDFS0(F,&opstats[SDFS0]);
    PRINT_SDFSMULT(F,&opstats[SDFSMULT]);
    PRINT_SDFSFULL(F,&opstats[SDFSFULL]);
    /* sdfsfull() calls sdfsmult() */
    opstats[SDFSFULL].nadd += opstats[SDFSMULT].nadd;
    opstats[SDFSFULL].nmul += opstats[SDFSMULT].nmul;
    opstats[SDFSFULL].ndiv += opstats[SDFSMULT].ndiv;
    opstats[SDFSFULL].nassign += opstats[SDFSMULT].nassign;
    PRINT_SDFSGENMULT(F);
    PRINT_SDFSGENFULL(F);

    /* Calls sddoltau(), sdmfrc(), sddovpk() */
    PRINT_SDFULLTRQ(F,&opstats[SDFULLTRQ]);
    adj_stats(opstats, SDFULLTRQ);

    PRINT_SDRHS(F, ludotx, &opstats[SDRHS]);

    PRINT_MAT(F);

    PRINT_SDPSEUDO(F,lqx,lux);
    PRINT_SDPSDERIV(F,lqdotx,ludotx);
    PRINT_SDPERR(F);
    PRINT_SDVERR(F,lux);
    PRINT_SDAERR(F,ludotx);
    if (SysI.sl > 0) {
        DISPOSE_EXPR(UNUSE(lqx));
        DISPOSE_EXPR(UNUSE(lux));
        DISPOSE_EXPR(UNUSE(lqdotx));
        DISPOSE_EXPR(UNUSE(ludotx));
    }

    PRINT_CHECKSTUFF(F);
    PRINT_SDINDX(F);
    PRINT_FORCE_MOTION(F);

    if (sdfast_opt.breakup)
        CLOSE_FILE(F);

    if (sdfast_opt.breakup && openaux(&F, sdfast_opt.dynname, nxtaux++)) {
        exitstat = EXIT_FILEERR;
        goto error_return;
    }

    /* This computes the number of symbolically nonredundant constraints
     * as a side effect.  This is the info we need to compute the number
     * of ops (roughly) which will be used by the QR routines.
     *
     * If we're breaking up the Dyn file, we'll tell PRINT_SDDOWW how
     * many aux files it can use, what to use for a base name, and
     * what aux number to start with.  On return nxtaux will contain
     * the number of the next unused aux file.
     */
    PRINT_SDDOWW(F, sdfast_opt.breakup ? 40 : 0, sdfast_opt.dynname,
                &nxtaux, &opstats[SDDOWW],&nonred);
    COMPUTE_QRCOST(nonred, nonred, nonred,
        &opstats[SDQRDCOMP], &opstats[SDQRBSLV]);
    adj_stats(opstats, SDDOWW);

    PRINT_SDUDOT0(F, &opstats[SDUDOT0]);
    adj_stats(opstats, SDUDOT0);

    PRINT_SDUDOTM(F, &opstats[SDUDOTM]);
    adj_stats(opstats, SDUDOTM);

    PRINT_SDDERIV(F,&opstats[SDDERIV],nonred);
    adj_stats(opstats, SDDERIV);

    PRINT_SDRESID(F,&opstats[SDRESID]);
    adj_stats(opstats, SDRESID);

    if (sdfast_opt.breakup)
        CLOSE_FILE(F);

    if (sdfast_opt.breakup && openaux(&F, sdfast_opt.dynname, nxtaux++)) {
        exitstat = EXIT_FILEERR;
        goto error_return;
    }

    PRINT_SDMULT(F);
    PRINT_SDREAC(F,&opstats[SDREAC]);

    PRINT_SDMOM(F,&opstats[SDMOM]);
    PRINT_SDSYS(F,&opstats[SDSYS]);

    PRINT_SDPOS(F);
    PRINT_SDVEL(F);
    PRINT_SDORIENT(F);
    PRINT_SDANGVEL(F);
    PRINT_SDTRANS(F);
    PRINT_SDREL2CART(F);
    PRINT_SDACC(F);
    PRINT_SDANGACC(F);
    PRINT_SET_ROUTINES(F);
    PRINT_GET_ROUTINES(F,nonred);

    if (sdfast_opt.breakup)
        CLOSE_FILE(F);

    PRINT_SDGENTIME(dynF);

    F = dynF;
    prfunc = efprintf;
    (*prfunc)(F, "%{\n");
    for (i=0; i<2; i++) {
        (*prfunc)(F, "Done. CPU seconds used: %.2f  Memory used: %ld bytes.\n",
               CPU_SECONDS() - gStartTime, BYTES_USED());
        (*prfunc)(F, "\
Equation complexity:\n\
  sdstate: %5ld adds %5ld multiplies %5ld divides %5ld assignments\n\
  sdderiv: %5ld adds %5ld multiplies %5ld divides %5ld assignments\n\
  sdresid: %5ld adds %5ld multiplies %5ld divides %5ld assignments\n\
  sdreac:  %5ld adds %5ld multiplies %5ld divides %5ld assignments\n\
  sdmom:   %5ld adds %5ld multiplies %5ld divides %5ld assignments\n\
  sdsys:   %5ld adds %5ld multiplies %5ld divides %5ld assignments\n",
        opstats[SDSTATE].nadd,opstats[SDSTATE].nmul,opstats[SDSTATE].ndiv,
          opstats[SDSTATE].nassign,
        opstats[SDDERIV].nadd,opstats[SDDERIV].nmul,opstats[SDDERIV].ndiv,
          opstats[SDDERIV].nassign,
        opstats[SDRESID].nadd,opstats[SDRESID].nmul,opstats[SDRESID].ndiv,
          opstats[SDRESID].nassign,
        opstats[SDREAC].nadd,opstats[SDREAC].nmul,opstats[SDREAC].ndiv,
          opstats[SDREAC].nassign,
        opstats[SDMOM].nadd,opstats[SDMOM].nmul,opstats[SDMOM].ndiv,
          opstats[SDMOM].nassign,
        opstats[SDSYS].nadd,opstats[SDSYS].nmul,opstats[SDSYS].ndiv,
          opstats[SDSYS].nassign
        );
        if (i==0)
            (*prfunc)(F, "%}");
        if (!sdfast_opt.verbose)
            break;
        F = stdout;
        prfunc = forward_fprintf;
    }

    CLOSE_FILE(dynF);
    if (sdfast_opt.verbose) 
        printf("Dynamics File %s generated.\n", sdfast_opt.dynname);

 dynDone:

    /* The Simplified Analysis File (sdassemble, sdinitvel, sdmotion, ...) */
    if (sdfast_opt.gensar) {
        if (openw(&sarF, sdfast_opt.sarname)) {
            exitstat = EXIT_FILEERR;
            goto error_return;
        }
        efprintf(sarF, "%{\n");
        PRINT_SUBR_STAMP(sarF);
        efprintf(sarF, "%}");
        if (Lang->flags & LANG_C_FAMILY)
            efprintf(sarF,"#include <math.h>\n");
        include_defs(sarF);
        emit_diag_preamble(sarF);
        if (Lang->flags & LANG_CLASS) {
            emit_class_file_preamble(sarF);
            emit_state_aliases(sarF);
            /* sdmotion's step is the member step_. The name in the
             * generated statements stays `step`. */
            efprintf(sarF, "#define step step_\n");
        }

        PRINT_SDPOSFUNC(sarF);
        PRINT_SDANAL(sarF);

        if (sdfast_opt.verbose) 
            printf("Simplified Analysis File %s generated.\n", 
                   sdfast_opt.sarname);
    }

    /* Finish the model header before the library file. lib.c includes
     * nothing: its prototypes already live in the model header.
     * Library routines are namespace functions, not class methods. */
    close_defs_header(1);
    if (Lang->flags & LANG_CLASS)
        SET_CLASS_NAME(NULL);

    /* The class header includes the library header even when the library
     * source is left for another run (-gl), matching C's prototypes. */
    if ((Lang->flags & LANG_CLASS) && !sdfast_opt.genlib &&
        (sdfast_opt.genhdr || sdfast_opt.gendyn || sdfast_opt.gensar)) {
        if (open_lib_header()) {
            exitstat = EXIT_FILEERR;
            goto error_return;
        }
        emit_lib_prototypes(lib_header);
        close_lib_header();
    }

    /* The Library File (sdlduslv, sdroot, ...) */
    if (sdfast_opt.genlib) {
        if (openw(&libF, sdfast_opt.libname)) {
            exitstat = EXIT_FILEERR;
            goto error_return;
        }

        efprintf(libF, "%{\n");
        PRINT_SUBR_STAMP(libF);
        efprintf(libF, "%}");
        if (Lang->flags & LANG_C_FAMILY) {
            efprintf(libF,"#include <math.h>\n");
            efprintf(libF,"#include <stdio.h>\n");
        }
        if (Lang->flags & LANG_CLASS) {
            efprintf(libF, "#include <span>\n");
            efprintf(libF, "#include <functional>\n");
            if (lib_hdr_leaf[0] == '\0')
                derive_lib_header();
            efprintf(libF, "#include \"%s\"\n", lib_hdr_leaf);
            if (open_lib_header()) {
                exitstat = EXIT_FILEERR;
                goto error_return;
            }
        }
        emit_diag_preamble(libF);
        /* Empty for C, so this does not change the C library file.
         * Kept after the includes so they stay at file scope. */
        fputs(Lang->lib_b, libF);

        if (Lang->flags & LANG_CLASS)
            emit_err_forward_macros(libF);
        else
            DECLARE_LIB_GLOBALS(libF);

        PRINT_SDPRERRMSG(libF);
        PRINT_ERRSTUFF(libF);

        PRINT_SDLDUSLV(libF);
        PRINT_SDQRSLV(libF);
        PRINT_SDLSSLV(libF);
        PRINT_SDROOT(libF);
        PRINT_SDINTEG(libF);

        PRINT_SDDC2ANG(libF);
        PRINT_SDDC2QUAT(libF);
        PRINT_SDANG2DC(libF);
        PRINT_SDQUAT2DC(libF);
        PRINT_VECSUBS(libF);

        PRINT_SDSERIALNO(libF);
        fputs(Lang->lib_e, libF);
        CLOSE_FILE(libF);
        close_lib_header();

        if (sdfast_opt.verbose) 
            printf("Library File %s generated.\n", sdfast_opt.libname);
    }

    FREE_SYSTEM(&SysI);
    exit(EXIT_SUCCESS);

    /* If we branch to here, we have an exit or return status in
     * exitstat, and we have space allocated in SysI that must be
     * freed.
     */
  error_return:
    close_lib_header();
    close_defs_header(0);
    FREE_SYSTEM(&SysI);
    exit(exitstat);
}

/* fprintf returns int; the stats printer is void. */
static void forward_fprintf(FILE* fp, char* fmt, ...)
{
    va_list ap;

    va_start(ap, fmt);
    vfprintf(fp, fmt, ap);
    va_end(ap);
}

/* auxnoname
 *
 * Take a name like                  blahblah.x
 * and make it                       blahblah03.x
 * or in general                     blahblahnn.x
 * where nn is the passed-in auxno.
 * If there is no suffix, the digits are just stuck on the end.
 *
 * The size of the output array is passed in to prevent against overflows.
 *
 * auxno must be in the range 0 <= auxno <= 99.
 */
void auxnoname(int auxno, 
          char *origname,
          int sz,
          char  *auxname)
{
    char num[10], *dotloc, *p;
    int  oldlen;

    ASSERT(auxno >= 0 && auxno <= 99, 1, "auxfilename");

    strncpy(auxname, origname, sz-3);
    auxname[sz-3] = '\0';

    oldlen = (int)strlen(auxname);
    dotloc = strrchr(auxname, '.');
    if (dotloc) {
        for (p = &auxname[oldlen-1]; p >= dotloc; p--)
            *(p+2) = *p;
        p = dotloc;
    } else
        p = &auxname[oldlen];
    sprintf(num, "%02d", auxno);
    memcpy(p, num, 2);
    auxname[oldlen+2] = '\0';
}

/* openaux
 *
 * Open an auxiliary Dynamics file and start it off with appropriate
 * header material, such as #define's, #include's, typedefs, and extern's
 * in C.   Returns non-zero in case of a file error.  The file name is
 * generated by taking the passed-in dynname and adding a two-digit number
 * before the last suffix.  E.g., myfile_dyn.c becomes myfile_dyn04.c.
 * The number to add is passed in auxno; don't let it be > 99.
 */
int
openaux(FILE **dynbF,
        char *dynname,
        int auxno)
{
    char numnm[200];
    int  st;

    auxnoname(auxno, dynname, 200, numnm);

    if ((st = openw(dynbF, numnm)))
        return st;

    if (Lang->flags & LANG_C_FAMILY) {
        efprintf(*dynbF,"#include <math.h>\n");
        efprintf(*dynbF,"#include <stdio.h>\n");
    }
    include_defs(*dynbF);
    emit_diag_preamble(*dynbF);

    DECLARE_GLOBALS(*dynbF, 0/*no initializations*/);

    return 0;
}

/* 
 * For routines which completely fill in the opstats struct, this
 * routine will adjust their opcounts to reflect all the calls they
 * make.
 */
static void
adj_stats(opstats_t opstats[],
          int which)
{
    opstats[which].nadd += 
       opstats[which].nldudcomp * opstats[SDLDUDCOMP].nadd +
       opstats[which].nldubsl   * opstats[SDLDUBSL].nadd +
       opstats[which].nldubsd   * opstats[SDLDUBSD].nadd +
       opstats[which].nmfrc     * opstats[SDMFRC].nadd +
       opstats[which].nlhs      * opstats[SDLHS].nadd +
       opstats[which].nrhs      * opstats[SDRHS].nadd +
       opstats[which].nfs0      * opstats[SDFS0].nadd +
       opstats[which].nfsmult   * opstats[SDFSMULT].nadd +
       opstats[which].nfsfull   * opstats[SDFSFULL].nadd +
       opstats[which].nqrdcomp  * opstats[SDQRDCOMP].nadd +
       opstats[which].nqrbslv   * opstats[SDQRBSLV].nadd +
       opstats[which].ndoww     * opstats[SDDOWW].nadd +
       opstats[which].nudot0    * opstats[SDUDOT0].nadd +
       opstats[which].nudotm    * opstats[SDUDOTM].nadd +
       opstats[which].ndoltau   * opstats[SDDOLTAU].nadd +
       opstats[which].ndoiner   * opstats[SDDOINER].nadd +
       opstats[which].ndofs0    * opstats[SDDOFS0].nadd +
       opstats[which].ndomm     * opstats[SDDOMM].nadd +
       opstats[which].ndommldu  * opstats[SDDOMMLDU].nadd +
       opstats[which].ndovpk    * opstats[SDDOVPK].nadd +
       opstats[which].nfulltrq  * opstats[SDFULLTRQ].nadd;
    opstats[which].nmul += 
       opstats[which].nldudcomp * opstats[SDLDUDCOMP].nmul +
       opstats[which].nldubsl   * opstats[SDLDUBSL].nmul +
       opstats[which].nldubsd   * opstats[SDLDUBSD].nmul +
       opstats[which].nmfrc     * opstats[SDMFRC].nmul +
       opstats[which].nlhs      * opstats[SDLHS].nmul +
       opstats[which].nrhs      * opstats[SDRHS].nmul +
       opstats[which].nfs0      * opstats[SDFS0].nmul +
       opstats[which].nfsmult   * opstats[SDFSMULT].nmul +
       opstats[which].nfsfull   * opstats[SDFSFULL].nmul +
       opstats[which].nqrdcomp  * opstats[SDQRDCOMP].nmul +
       opstats[which].nqrbslv   * opstats[SDQRBSLV].nmul +
       opstats[which].ndoww     * opstats[SDDOWW].nmul +
       opstats[which].nudot0    * opstats[SDUDOT0].nmul +
       opstats[which].nudotm    * opstats[SDUDOTM].nmul +
       opstats[which].ndoltau   * opstats[SDDOLTAU].nmul +
       opstats[which].ndoiner   * opstats[SDDOINER].nmul +
       opstats[which].ndofs0    * opstats[SDDOFS0].nmul +
       opstats[which].ndomm     * opstats[SDDOMM].nmul +
       opstats[which].ndommldu  * opstats[SDDOMMLDU].nmul +
       opstats[which].ndovpk    * opstats[SDDOVPK].nmul +
       opstats[which].nfulltrq  * opstats[SDFULLTRQ].nmul;
    opstats[which].ndiv += 
       opstats[which].nldudcomp * opstats[SDLDUDCOMP].ndiv +
       opstats[which].nldubsl   * opstats[SDLDUBSL].ndiv +
       opstats[which].nldubsd   * opstats[SDLDUBSD].ndiv +
       opstats[which].nmfrc     * opstats[SDMFRC].ndiv +
       opstats[which].nlhs      * opstats[SDLHS].ndiv +
       opstats[which].nrhs      * opstats[SDRHS].ndiv +
       opstats[which].nfs0      * opstats[SDFS0].ndiv +
       opstats[which].nfsmult   * opstats[SDFSMULT].ndiv +
       opstats[which].nfsfull   * opstats[SDFSFULL].ndiv +
       opstats[which].nqrdcomp  * opstats[SDQRDCOMP].ndiv +
       opstats[which].nqrbslv   * opstats[SDQRBSLV].ndiv +
       opstats[which].ndoww     * opstats[SDDOWW].ndiv +
       opstats[which].nudot0    * opstats[SDUDOT0].ndiv +
       opstats[which].nudotm    * opstats[SDUDOTM].ndiv +
       opstats[which].ndoltau   * opstats[SDDOLTAU].ndiv +
       opstats[which].ndoiner   * opstats[SDDOINER].ndiv +
       opstats[which].ndofs0    * opstats[SDDOFS0].ndiv +
       opstats[which].ndomm     * opstats[SDDOMM].ndiv +
       opstats[which].ndommldu  * opstats[SDDOMMLDU].ndiv +
       opstats[which].ndovpk    * opstats[SDDOVPK].ndiv +
       opstats[which].nfulltrq  * opstats[SDFULLTRQ].ndiv;
    opstats[which].nassign += 
       opstats[which].nldudcomp * opstats[SDLDUDCOMP].nassign +
       opstats[which].nldubsl   * opstats[SDLDUBSL].nassign +
       opstats[which].nldubsd   * opstats[SDLDUBSD].nassign +
       opstats[which].nmfrc     * opstats[SDMFRC].nassign +
       opstats[which].nlhs      * opstats[SDLHS].nassign +
       opstats[which].nrhs      * opstats[SDRHS].nassign +
       opstats[which].nfs0      * opstats[SDFS0].nassign +
       opstats[which].nfsmult   * opstats[SDFSMULT].nassign +
       opstats[which].nfsfull   * opstats[SDFSFULL].nassign +
       opstats[which].nqrdcomp  * opstats[SDQRDCOMP].nassign +
       opstats[which].nqrbslv   * opstats[SDQRBSLV].nassign +
       opstats[which].ndoww     * opstats[SDDOWW].nassign +
       opstats[which].nudot0    * opstats[SDUDOT0].nassign +
       opstats[which].nudotm    * opstats[SDUDOTM].nassign +
       opstats[which].ndoltau   * opstats[SDDOLTAU].nassign +
       opstats[which].ndoiner   * opstats[SDDOINER].nassign +
       opstats[which].ndofs0    * opstats[SDDOFS0].nassign +
       opstats[which].ndomm     * opstats[SDDOMM].nassign +
       opstats[which].ndommldu  * opstats[SDDOMMLDU].nassign +
       opstats[which].ndovpk    * opstats[SDDOVPK].nassign +
       opstats[which].nfulltrq  * opstats[SDFULLTRQ].nassign;
}
