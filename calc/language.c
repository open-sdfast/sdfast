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

#include "language.h"

/* Shared by ANSI C and C++. Written into .c/.cpp sources, never headers. */
static char c_family_diag_preamble[] =
    "/* The generator emits one set of parameters and temporaries for every\n"
    " * model, so some are unused here. These warnings are suppressed in\n"
    " * this generated file only.\n"
    " */\n"
    "#if defined(__GNUC__)\n"
    "#pragma GCC diagnostic ignored \"-Wunused-parameter\"\n"
    "#pragma GCC diagnostic ignored \"-Wunused-variable\"\n"
    "#pragma GCC diagnostic ignored \"-Wunused-but-set-variable\"\n"
    "#elif defined(_MSC_VER)\n"
    "#pragma warning(disable: 4100 4101 4189)\n"
    "#endif\n";

static char c_const_int_decl[] = "#define %s_%s %d\n";
static char c_header_b[] =
    "#ifdef __cplusplus\nextern \"C\" {\n#endif\n";
static char c_header_e[] =
    "#ifdef __cplusplus\n}\n#endif\n";
static char c_field_define_fmt[] = "#define %s (%@A%s.%s_)\n";
static char c_integ_func_type[] = "%t, %t[], %t[], %t[], int*";
static char c_root_func_type[] = "%t[], %t[], %t[]";

static char cpp_const_int_decl[] =
    "    static constexpr int k%s = %d;\n";
static char cpp_header_b[] = "class %s {\npublic:\n";
static char cpp_header_e[] = "};\n";
static char cpp_lib_b[] = "namespace sdfast {\n";
static char cpp_lib_e[] = "}  // namespace sdfast\n";
static char cpp_field_define_fmt[] = "#define %s (%@A%s_.%s_)\n";
static char cpp_integ_func_type[] =
    "const std::function<void(%t, %t[], %t[], %t[], int*)>&";
static char cpp_root_func_type[] =
    "const std::function<void(%t[], %t[], %t[])>&";

struct language FORTRAN_language = {
        0,
        "FORTRAN",
        ".f",
        1, 72, 2, -1,
        "(", ",", ")", "*", "      ", "", "     & ", "",
        "C ", 2, "\n", "C", "= ",
        " .lt. "," .le. "," .eq. "," .ne. "," .ge. "," .gt. ",
            " .and. "," .or. ",".not. ",
        "d", "integer ", "real ", "double precision ", "external ", "", "",
        "\nsubroutine ", "\nfunction ", "\n", "", "", "\n", "%>", 
        "%<\nreturn\nend\n", "%<\nend\n", "call ", "", "",
        "if (%Dabs(%s) .gt. %s) %s\n",
        "if (", ") then\n%>", " %s %s) then\n%>", "%<else\n%>", "%<endif\n",
        "do %s %s=%s,%s\n%>", "do %s %s=1,%s\n%>", "%<%Bcontinue\n", "%<%Bcontinue\n%Bcontinue\n",
        "%Bcontinue\n%>", "%<if (%s .ge. 1) goto %s\n",
        "%Bif (", " %s %s) then\n%>", "goto %s\n%<endif\n",
        "%Bcontinue\n%>", "%<goto %s\n", "%<goto %s\n%Bcontinue\n",
        "goto %s\n", "%{%s%}%Bcontinue\n", "%{goto %s%}goto %s\n", "return\n", 
          "return\n",
        "","","%.0s%s",
        "","","data ","/","/\n",
        "sin","cos","abs","asin","acos","sqrt","atan2",
        "", "", "", "", "",
        "", "", "", "", "", "", "", "", "", "",
        LANG_STMT_UPPER|LANG_COMMON_DECL
        |LANG_LINE_COMMENTS|LANG_SEPARATE_INIT|LANG_VARDIM|LANG_COLMAJOR
        |LANG_FUNCVAL_IN_NAME },
    ADSIM_language = {
        &FORTRAN_language,
        "ADSIM", ".ads", 1, 80, 2, -1,
        "_", "_", "", "*", "    ", "", "      ", "",
        "! ", 0, "\n", "", " = ",
        " .lt. "," .le. "," .eq. "," .ne. "," .ge. "," .gt. ",
            " .and. "," .or. ",".not. ",
        "", "%{%>integer ", "real ", "double precision ", "external ", "", "",
        "\nsubroutine ", "\nfunction ", "\n", "", "", "\n", "%>", 
        "%<", "%<", "", "", "",
        "",
        "if ", " then\n%>", " %s %s then\n%>", "%<else\n%>", "%<endif\n",
        "", "", "", "",
        "", "",
        "", "", "",
        "", "", "",
        "", "", "", "return\n", "return\n",
        "","","%.0s%s",
        "","","data ","/","/\n",
        "sin","cos","abs","asin","acos","sqrt","atan2",
        "", "", "", "", "",
        "", "", "", "", "", "", "", "", "", "",
        LANG_COMMON_DECL|LANG_LINE_COMMENTS|LANG_SEPARATE_INIT
        |LANG_FUNCVAL_IN_NAME },
    ADSIM_language_decl = {
        0,
        "ADSIMd", ".ads", 1, 80, 2, -1,
        "(", ",", ")", "*", "!   ", "", "!     ", "",
        "! ", 0, "\n", "", " = ",
        " .lt. "," .le. "," .eq. "," .ne. "," .ge. "," .gt. ",
            " .and. "," .or. ",".not. ",
        "", "%{%>integer ", "real ", "double precision ", "external ", "", "",
        "\nsubroutine ", "\nfunction ", "\n", "", "", "\n", "%>", 
        "%<", "%<", "", "", "",
        "",
        "if ", " then\n%>", " %s %s then\n%>", "%<else\n%>", "%<endif\n",
        "", "", "", "",
        "", "",
        "", "", "",
        "", "", "",
        "", "", "", "return\n", "return\n",
        "","","%.0s%s",
        "","","data ","/","/\n",
        "sin","cos","abs","asin","acos","sqrt","atan2",
        "", "", "", "", "",
        "", "", "", "", "", "", "", "", "", "",
        LANG_COMMON_DECL|LANG_LINE_COMMENTS|LANG_SEPARATE_INIT
        |LANG_FUNCVAL_IN_NAME },
    ANSIC_language = {
        &ADSIM_language,
        "ANSI C", ".c", 0, 80, 4, 0,
        "[", "][", "]", "", "", "", "  ", ";",
        "/* ", -3, " */\n",
        "", " = ",
        " < "," <= "," == "," != "," >= "," > "," && "," || ","!",
        "", "int ", "float ", "double ", "void ", "&", "*",
        "\nvoid ", "\n", "{\n", ";\n", "%>", "%<\n", "%>", 
        "%<}\n", "%<}\n", "", "(void)", "()",
        "if (fabs(%s) > %s)\n%>%s\n%<",
        "if (", ") {\n%>", " %s %s) {\n%>", "%<} else {%>\n", "%<}\n",
        "%:Ls%:Vsfor (%V = %s; %V <= %s; %V++) {\n%>", 
            "%:Ls%:Vsfor (%V = 0; %V < %s; %V++) {\n%>", "%<}\n", "%<}\n",
        "do {\n%>", "%<} while (%s >= 0);\n",
        "while (", " %s %s) {\n%>", "%<}\n",
        "for (;;) {\n%>", "%<}\n", "%<}\n",
        "break;\n", "%s: ;\n", "goto %s;\n", "return %s;\n", "return;\n", 
        "\ntypedef struct {\n%>", "%<} %@A%s;\n", "%@A%s.%s_",
        " = {\n%>","%<};\n","/* "," */ ",",\n",
        "sin","cos","fabs","asin","acos","sqrt","atan2",
        "(float*)", "(double*)",
        c_family_diag_preamble,
        "{\n", "},\n",
        ".h",
        c_const_int_decl,
        c_header_b,
        c_header_e,
        "",
        "",
        c_field_define_fmt,
        "",
        c_integ_func_type,
        c_root_func_type,
        LANG_C_FAMILY|LANG_DECL_IN_ARGLIST|LANG_MODEL_HEADER|
        LANG_TRIM_FUNC_TYPE|LANG_ZERO_UNINIT|LANG_EMPTY_RANGE },
    Cpp_language = {
        &ANSIC_language,
        "C++", ".cpp", 0, 80, 4, 0,
        "[", "][", "]", "", "", "", "  ", ";",
        "// ", -3, "\n",
        "", " = ",
        " < "," <= "," == "," != "," >= "," > "," && "," || ","!",
        "", "int ", "float ", "double ", "int ", "&", "*",
        "\nvoid ", "\n", "{\n", ";\n", "%>", "%<\n", "%>", 
        "%<}\n", "%<}\n", "", "()", "()",
        "if (fabs(%s) > %s)\n%>%s\n%<",
        "if (", ") {\n%>", " %s %s) {\n%>", "%<} else {%>\n", "%<}\n",
        "%:Ls%:Vsfor (%V = %s; %V <= %s; %V++) {\n%>", 
            "%:Ls%:Vsfor (%V = 0; %V < %s; %V++) {\n%>", "%<}\n", "%<}\n",
        "do {\n%>", "%<} while (%s >= 0);\n",
        "while (", " %s %s) {\n%>", "%<}\n",
        "for (;;) {\n%>", "%<}\n", "%<}\n",
        "break;\n", "%s: ;\n", "goto %s;\n", "return %s;\n", "return;\n", 
        "\ntypedef struct {\n%>", "%<} %@A%s;\n", "%@A%s.%s_",
        " = {\n%>","%<};\n","/* "," */ ",",\n",
        "sin","cos","fabs","asin","acos","sqrt","atan2",
        "(float*)", "(double*)",
        c_family_diag_preamble,
        "{\n", "},\n",
        ".hpp",
        cpp_const_int_decl,
        cpp_header_b,
        cpp_header_e,
        cpp_lib_b,
        cpp_lib_e,
        cpp_field_define_fmt,
        "_",
        cpp_integ_func_type,
        cpp_root_func_type,
        LANG_C_FAMILY|LANG_DECL_IN_ARGLIST|LANG_LINE_COMMENTS|LANG_MODEL_HEADER|
        LANG_TRIM_FUNC_TYPE|LANG_ZERO_UNINIT|LANG_EMPTY_RANGE|LANG_CLASS },
    Pascal_language = {
        &Cpp_language,
        "Pascal",
        ".p",
        1, 80, 4, 0,
        "[", ",", "]", "", "", "", "  ", ";",
        "{ ", -2, " }\n", "", " := ",
        " < "," <= "," = "," <> "," >= "," > "," and "," or ","not ",
        "", "integer", "shortreal", "real", "procedure", "", "",
        "\nprocedure ", "\nfunction ", ";\n", "; forward;\n", "var\n%>", "%<", "begin\n%>",
        "%<end;\n", "%<end;\n", "", "", "",
        "if abs(%s) > %s then\n%>%s\n%<",
        "if ", " then begin\n%>", " %s %s then begin\n%>", "%<end else begin\n%>", "%<end;\n",
        "%:Lsfor %s := %s to %s do begin\n%>", 
            "%:Lsfor %s := 1 to %s do begin\n%>", "%<end;\n", "%<end;\n%s:\n",
        "repeat\n%>", "%<until %s < 1;\n",
        "while ", " %s %s do begin\n%>", "%<end;\n",
        "while true do begin\n%>", "%<end;\n", "%<end;\n%s:\n",
        "goto %s;\n", "%{%s%}%s:\n", "%{goto %s%}goto %s;\n", "return;\n",
          "return;\n",
        "\ntype %@A%s = record\n%>", "end;\n%<", "%@A%s.%s",
        " := \n%>",";%<\n","{ "," } ",",\n",
        "sin","cos","abs","asin","acos","sqrt","atan2",
        "", "", "", "", "",
        "", "", "", "", "", "", "", "", "", "",
        LANG_DECL2|LANG_DECL_IN_ARGLIST|LANG_FUNCVAL_IN_NAME },
    Ada_language = {
        &Pascal_language,
        "Ada", ".ada", 1, 80, 4, 0,
        "(", ",", ")", "<>", "", "", "  ", ";",
        "-- ", -3, "\n", "", " := ",
        " < "," <= "," = "," /= "," >= "," > "," and then "," or else ","not ",
        "", "integer", "short_float", "long_float", "procedure", "", "",
        "\nprocedure ", "\nfunction ", " is\n\n", ";\n", "%>", "%<", "begin\n%>", 
        "%<end;\n", "%<end;\n", "", "", "",
        "if abs %s > %s then\n%>%s\n%<end if;\n",
        "if ", " then\n%>", " %s %s then\n%>", "%<else\n%>", "%<end if;\n",
        "%:Lsfor %s in %s..%s loop\n%>", 
            "%:Lsfor %s in 1..%s loop\n%>", "%<end loop;\n", "%<end loop;\n",
        "loop\n%>", "exit when %s < 1;\n%<end loop;\n",
        "loop exit when ", "%s %s;\n%>", "%<end loop;\n",
        "loop\n%>", "%<end loop;\n", "%<end loop;\n",
        "exit;\n", "<<%s>>\n", "goto %s;\n", "return %s;\n", "return;\n", 
        "\ntype %@A%s = record\n%>", "end;\n%<", "%@A%s.%s",
        " := \n%>",";%<\n","{ "," } ",",\n",
        "sin","cos","abs","asin","acos","sqrt","atan2",
        "", "", "", "", "",
        "", "", "", "", "", "", "", "", "", "",
        LANG_DECL2|LANG_DECL_IN_ARGLIST|LANG_LINE_COMMENTS|LANG_VARDIM },
    Text_language = {        /* used for output to user */
        0,
        "Text", "", 0, 0, 4, 0,
        "", "", "", "", "", "", "", "",
        "", 0, "\n", "", "",
        "","","","","","","","","",
        "", "", "", "", "", "", "",
        "", "", "", "", "", "", "", 
        "", "", "", "", "",
        "", 
        "", "", "", "", "",
        "", "", "", "",
        "", "", 
        "", "", "", 
        "", "", "", 
        "", "", "", "", "",
        "", "", "",
        "", "", "", "", "",
        "", "", "", "", "", "", "",
        "", "", "", "", "",
        "", "", "", "", "", "", "", "", "", "",
        0 },
    *Lang;
