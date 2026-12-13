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

/*
 * This file contains code associated with the generation of the problem-
 * specific analysis routines sdassemble(), sdinitvel(), sdstatic(), and
 * sdmotion().  Because the sdroot() routine has trouble working with four
 * Euler parameters (used to represent ball joint orientations), we also 
 * generate routines sdst2ang() and sdang2st() to convert the system state 
 * to/from a form using three Euler angles instead.  Sdnormst() is present
 * to normalize a state vector containing possible unnormalized Euler
 * parameters.
 */

#include "sdfast.h"
#include "sdfaprot.h"
#include "sderror.h"
#include "../calc/gencode.h"

/* C++ call helpers. The C path keeps the original CALL text. A span view
 * is one expression so the golden normalizer can turn it back into the
 * C argument (the name, or &name[offset]). */

static const char* cxx_const_float(void)
{
    return gSinglePrecision ? "const float" : "const double";
}

static void emit_user_call(FILE* F, const char* stem, const char* args)
{
    char buf[1600];

    snprintf(buf, sizeof buf, "if (%s%s)\n    %s%s(*this, %s)",
             gPrefix, stem, gPrefix, stem, args);
    cxx_emit_stmt(F, buf);
}

/* Zero counts are stored as 1-element arrays. The span extent is the
 * constexpr token only when that token equals the stored size. */
static void stored_extent(char* dst, size_t n, int count, const char* token)
{
    if (count >= 1)
        snprintf(dst, n, "%s", token);
    else
        snprintf(dst, n, "1");
}

/* q is always the whole object in the C text. u_address means C
 * prints &uname[uoff] (%R); otherwise C prints the bare name.
 * qext/uext are kNq/kNu for callbacks. sdstate uses the stored size
 * so a zero count still matches the 1-element parameter. */
static void fill_qu(char* qspan, size_t nq, char* uspan, size_t nu,
                    const char* qtype, const char* utype,
                    const char* qname, int qoff, const char* qext,
                    const char* uname, int uoff, int u_address,
                    const char* uext)
{
    if (qoff)
        cxx_span_view(qspan, nq, qtype, qname, qoff, qext);
    else
        cxx_span_rebind(qspan, nq, qtype, qname, qext);
    if (u_address)
        cxx_span_view(uspan, nu, utype, uname, uoff, uext);
    else
        cxx_span_rebind(uspan, nu, utype, uname, uext);
}

static void emit_state_call(FILE* F, const char* time_expr,
                            const char* qname, int qoff,
                            const char* uname, int uoff, int u_address)
{
    char qspan[220], uspan[220], buf[700], qext[16], uext[16];
    const char* t = lang_float_name();

    stored_extent(qext, sizeof qext, SysI.nq, "kNq");
    stored_extent(uext, sizeof uext, SysI.s, "kNu");
    fill_qu(qspan, sizeof qspan, uspan, sizeof uspan, t, t,
            qname, qoff, qext, uname, uoff, u_address, uext);
    snprintf(buf, sizeof buf, "%sstate(%s, %s, %s)",
             gPrefix, time_expr, qspan, uspan);
    cxx_emit_stmt(F, buf);
}

static void emit_motion_call(FILE* F, const char* time_expr,
                             const char* qname, int qoff,
                             const char* uname, int uoff, int u_address)
{
    char qspan[220], uspan[220], args[520];

    fill_qu(qspan, sizeof qspan, uspan, sizeof uspan,
            cxx_const_float(), lang_float_name(),
            qname, qoff, "kNq", uname, uoff, u_address, "kNu");
    snprintf(args, sizeof args, "%s, %s, %s", time_expr, qspan, uspan);
    emit_user_call(F, "umotion", args);
}

static void emit_force_call(FILE* F, const char* time_expr,
                            const char* qname, int qoff,
                            const char* uname, int uoff, int u_address)
{
    char qspan[220], uspan[220], args[520];

    fill_qu(qspan, sizeof qspan, uspan, sizeof uspan,
            cxx_const_float(), cxx_const_float(),
            qname, qoff, "kNq", uname, uoff, u_address, "kNu");
    snprintf(args, sizeof args, "%s, %s, %s", time_expr, qspan, uspan);
    emit_user_call(F, "uforce", args);
}

static void emit_deriv_call(FILE* F, const char* qname, int qoff,
                            const char* uname, int uoff)
{
    char qspan[220], uspan[220], buf[700], qext[16], uext[16];
    const char* t = lang_float_name();

    /* qdot is the whole object. The u argument is always &name[off].
     * Extents follow the stored parameter size, not a zero constexpr. */
    stored_extent(qext, sizeof qext, SysI.nq, "kNq");
    stored_extent(uext, sizeof uext, SysI.s, "kNu");
    if (qoff)
        cxx_span_view(qspan, sizeof qspan, t, qname, qoff, qext);
    else
        cxx_span_rebind(qspan, sizeof qspan, t, qname, qext);
    cxx_span_view(uspan, sizeof uspan, t, uname, uoff, uext);
    snprintf(buf, sizeof buf, "%sderiv(%s, %s)", gPrefix, qspan, uspan);
    cxx_emit_stmt(F, buf);
}

static void emit_cons_call(FILE* F, const char* fn, const char* name,
                           int off, int address)
{
    char e[220], buf[400], ext[32];

    stored_extent(ext, sizeof ext, SysI.nc, "kNc");
    if (address)
        cxx_span_view(e, sizeof e, lang_float_name(), name, off, ext);
    else
        cxx_span_rebind(e, sizeof e, lang_float_name(), name, ext);
    snprintf(buf, sizeof buf, "%s%s(%s)", gPrefix, fn, e);
    cxx_emit_stmt(F, buf);
}

/* st2ang(st, stang) / ang2st(stang, st). Extents are the numeric sizes
 * of those parameters (nq1 and s1), which are 1 when the real count is 0. */
static void emit_st_convert(FILE* F, const char* fn,
                            const char* aname, int aoff, int aext,
                            const char* bname, int boff, int bext)
{
    char a[220], b[220], ae[16], be[16], buf[520];
    const char* t = lang_float_name();

    snprintf(ae, sizeof ae, "%d", aext);
    snprintf(be, sizeof be, "%d", bext);
    /* C passes both names whole (no %R), even when the span is larger. */
    if (aoff)
        cxx_span_view(a, sizeof a, t, aname, aoff, ae);
    else
        cxx_span_rebind(a, sizeof a, t, aname, ae);
    if (boff)
        cxx_span_view(b, sizeof b, t, bname, boff, be);
    else
        cxx_span_rebind(b, sizeof b, t, bname, be);
    snprintf(buf, sizeof buf, "%s%s(%s, %s)", gPrefix, fn, a, b);
    cxx_emit_stmt(F, buf);
}

static void emit_root_call(FILE* F, const char* func,
                           const char* vars_ext, const char* param_ext,
                           const char* resid_ext, const char* vars_ptr,
                           const char* resid_ptr, int nfunc, int nvar,
                           int ndes, const char* rtol)
{
    char lam[900], buf[1500];
    const char* t = lang_float_name();

    snprintf(lam, sizeof lam,
             "[this](%s* vars, %s* param, %s* resid) {\n"
             "        %s%s(std::span<%s, %s>(vars, %s),"
             " std::span<%s, %s>(param, %s),"
             " std::span<%s, %s>(resid, %s)); }",
             t, t, t,
             gPrefix, func, t, vars_ext, vars_ext,
             t, param_ext, param_ext,
             t, resid_ext, resid_ext);
    snprintf(buf, sizeof buf,
             "%sroot(%s, %s, param, %d, %d, %d, lock.data(), %s, tol,"
             " maxevals, jw, dw, rw, iw, %s, fcnt, &rooterr)",
             gPrefix, lam, vars_ptr, nfunc, nvar, ndes, rtol, resid_ptr);
    cxx_emit_stmt(F, buf);
}

static void emit_integ_call(FILE* F, int nstate, int fixed)
{
    char lam[800], buf[1400], ns[16];
    const char* t = lang_float_name();

    snprintf(ns, sizeof ns, "%d", nstate);
    snprintf(lam, sizeof lam,
             "[this](%s time, %s* state, %s* dstate, %s* param, int* status) {\n"
             "        %smotfunc(time, std::span<%s, %s>(state, %s),"
             " std::span<%s, %s>(dstate, %s),"
             " std::span<%s, 1>(param, 1), status); }",
             t, t, t, t,
             gPrefix, t, ns, ns, t, ns, ns, t);
    if (fixed)
        snprintf(buf, sizeof buf,
                 "%sfinteg(%s, &ttime, state.data(), dstate.data(), param,"
                 " dt, %d, work, errest, &ferr)",
                 gPrefix, lam, nstate);
    else
        snprintf(buf, sizeof buf,
                 "%svinteg(%s, &ttime, state.data(), dstate.data(), param,"
                 " dt, &step, %d, tol, work, &vintgerr, &which)",
                 gPrefix, lam, nstate);
    cxx_emit_stmt(F, buf);
}

/* This routine generates code to file F which raises an error if
 * the time returned by sdgentime() is different from the gGenerateTime
 * at which the current routine was built.
 *
 * Assumes that an integer variable i is available.
 */
static void 
chkgentime(FILE *F,
           int routine)
{
    CALL("%Agentime(%Ri)");
    IFCOND efprintf(F, "i%s%d", NE, gGenerateTime);
    THEN
      SETERR(F, routine, ERR_DynamicsAnalysisMismatch);
    ENDIF;
}

/* PRINT_SDST2ANG
 *
 * Generate sdst2ang(), sdang2st(), and sdnormst();
 *
 *    sdst2ang(st, stang)
 *    sdang2st(stang, st)
 *    sdnormst(st, normst)
 *      real st[nq], stang[nu], normst[nq]
 *
 * The following routine is generated, but only for sdfast internal use:
 *    sdnrmsterr(st, normst, routine)
 *      real st[nq], stang[nu], normst[nq]
 *      int routine;
 *    
 * These routines help to handle the always-annoying Euler parameters 
 * present in the state vector if there are any tree ball joints.
 *
 * Sdst2ang() and sdang2st() convert a hinge position state array to/from 
 * a form which substitutes three Euler angles for four Euler parameters for 
 * ball joints.  This can be done in place since the 4th Euler parameters 
 * are always at the end of the q portion of the state array.  (That is, it 
 * is OK for st and stang to be the same variable.)
 *
 * Sdnrmsterr() normalizes all the Euler parameters in the passed-in state,
 * leaving the result in the output normst.  It is OK if st and normst are
 * the same array.  If `routine' is non-zero, and any of the Euler parameters 
 * are found to have norms < .9 or > 1.1, an error is noted for sderror() as
 * though it had come from the passed-in routine, and the normalization
 * is done anyway.  The special case of (0,0,0,0) produces the error and
 * is normalized to (0,0,0,1).  Sdnormst() is simply a call to sdnrmsterr()
 * with routine=0 so that no error is posted in the case of badly non-
 * normalized Euler parameters.
 */
void
PRINT_SDST2ANG(FILE *F)
{
    char ndof[10], numq[10], str_flt0[10], callstr[200];
    int frst,fourth,i,s1,nq1;
    JointDesc_t *jntp;

    s1 = SysI.s ? SysI.s : 1;
    nq1 = SysI.nq ? SysI.nq : 1;

    esprintf(ndof, "%d", SysI.s);
    esprintf(numq, "%d", SysI.nq);
    esprintf(str_flt0, "%r", 0.);

    efprintf(F, "\n\
%{Convert state to form using 1-2-3 Euler angles for ball joints.%}");

    declare_proc(F, 0, "st2ang",
      VT_ARRAY,        "st",    nq1, 0,
      VT_ARRAY,               "stang", s1,  0,
      0);
    efprintf(F, Lang->proc_dbegin);

    declare_vars(F, 0, 
      VT_INTEGER, "i", 
      VT_MATRIX|VT_COND, SysI.nb, "dc",
      0);

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    FORCNT("100", "i", ndof);
      SET("stang%(i%)", "st%(i%)");
    ENDFOR("100");

    if (SysI.nb) {
        for (i=0; i < SysI.n; i++) {
            jntp = &SysI.Bodies[i].jnt;
            if (JointInfo[(int)jntp->JointKind].hasball) {
                if (jntp->JointKind==cBallJoint || jntp->JointKind==cRev6dJoint)
                    frst = SysI.FirstDOF[i];
                else if (jntp->JointKind == c6dJoint)
                    frst = SysI.FirstDOF[i]+3;
                else fatal("expected ball or 6dof");
                fourth = SysI.BallQ[i];
                esprintf(callstr, 
                  "%Aquat2dc(st%(%@d%),st%(%@d%),st%(%@d%),st%(%@d%),dc)",
                  frst,frst+1,frst+2,fourth);
                CALL(callstr);
                esprintf(callstr, 
                 "%Adc2ang(dc,%%Rstang%(%@d%),%%Rstang%(%@d%),%%Rstang%(%@d%))",
                  frst,frst+1,frst+2);
                CALL(callstr);
            }
        }
    }

    efprintf(F, Lang->proc_end);

    efprintf(F, "\n\
%{Convert 1-2-3 form of state back to Euler parameters for ball joints.%}");

    declare_proc(F, 0, "ang2st",
      VT_ARRAY,               "stang", s1,  0,
      VT_ARRAY,        "st",    nq1, 0,
      0);
    efprintf(F, Lang->proc_dbegin);

    declare_vars(F, 0, 
      VT_INTEGER, "i", 
      VT_MATRIX|VT_COND, SysI.nb, "dc",
      0);

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    FORCNT("100", "i", ndof);
      SET("st%(i%)", "stang%(i%)");
    ENDFOR("100");

    if (SysI.nb) {
        for (i=0; i < SysI.n; i++) {
            jntp = &SysI.Bodies[i].jnt;
            if (JointInfo[(int)jntp->JointKind].hasball) {
                if (jntp->JointKind==cBallJoint || jntp->JointKind==cRev6dJoint)
                    frst = SysI.FirstDOF[i];
                else if (jntp->JointKind == c6dJoint)
                    frst = SysI.FirstDOF[i]+3;
                else fatal("expected ball or 6dof");
                fourth = SysI.BallQ[i];
                esprintf(callstr, 
                  "%Aang2dc(stang%(%@d%),stang%(%@d%),stang%(%@d%),dc)",
                  frst,frst+1,frst+2);
                CALL(callstr);
                esprintf(callstr, 
      "%Adc2quat(dc,%%Rst%(%@d%),%%Rst%(%@d%),%%Rst%(%@d%),%%Rst%(%@d%))",
                  frst,frst+1,frst+2,fourth);
                CALL(callstr);
            }
        }
    }

    efprintf(F, Lang->proc_end);

    efprintf(F, "\n\
%{Normalize Euler parameters in state.%}");

    declare_proc(F, 0, "nrmsterr",
      VT_ARRAY,        "st",     nq1, 0,
      VT_ARRAY,               "normst", nq1, 0,
      VT_INTEGER,      "routine", 
      0);
    efprintf(F, Lang->proc_dbegin);

    declare_sdginput_vars(F, DECL_NODSYM); /* lasterr */
    declare_vars(F, 0, 
      VT_INTEGER, "i", 
      VT_REAL|VT_COND, SysI.nb, "norm",
      0);

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);
    
    FORCNT("100", "i", numq);
      SET("normst%(i%)", "st%(i%)");
    ENDFOR("100");

    if (SysI.nb) {
        for (i=0; i < SysI.n; i++) {
            jntp = &SysI.Bodies[i].jnt;
            if (JointInfo[(int)jntp->JointKind].hasball) {
                if (jntp->JointKind==cBallJoint || jntp->JointKind==cRev6dJoint)
                    frst = SysI.FirstDOF[i];
                else if (jntp->JointKind == c6dJoint)
                    frst = SysI.FirstDOF[i]+3;
                else fatal("expected ball or 6dof");
                fourth = SysI.BallQ[i];
                efprintf(F, "norm%=%@D%s(st%(%@d%)*st%(%@d%)+\
st%(%@d%)*st%(%@d%)+st%(%@d%)*st%(%@d%)+st%(%@d%)*st%(%@d%))%;\n",
                         Lang->func_sqrt,
                         frst,frst,frst+1,frst+1,frst+2,frst+2,fourth,fourth);
                IF("routine", NE, "0");
                THEN
                  IFCOND efprintf(F, "(norm%s%r)%s(norm%s%r)",
                                  LT, .9, OR_OP, GT, 1.1);
                  THEN 
                    esprintf(callstr, "%Aseterr(routine,%d)", 
                             ERR_BadlyUnnormEulerParms);
                    CALL(callstr);
                  ENDIF;
                ENDIF;

                IF("norm", EQ, str_flt0);
                THEN
                  efprintf(F, "normst%(%@d%)%=%r%;\n", fourth, 1.);
                  RSET("norm", 1.);
                ENDIF;
                efprintf(F, "norm%=%r/norm%;\n", 1.);
                efprintf(F, "normst%(%@d%)%=normst%(%@d%)*norm%;\n",
                         frst,frst);
                efprintf(F, "normst%(%@d%)%=normst%(%@d%)*norm%;\n",
                         frst+1,frst+1);
                efprintf(F, "normst%(%@d%)%=normst%(%@d%)*norm%;\n",
                         frst+2,frst+2);
                efprintf(F, "normst%(%@d%)%=normst%(%@d%)*norm%;\n",
                         fourth,fourth);
            }
        }
    }

    efprintf(F, Lang->proc_end);

    /* sdnormst */

    declare_proc(F, 0, "normst",
      VT_ARRAY,        "st",     nq1, 0,
      VT_ARRAY,               "normst", nq1, 0,
      0);
    efprintf(F, Lang->proc_dbegin);
    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);
    CALL("%Anrmsterr(st,normst,0)");
    efprintf(F, Lang->proc_end);
}

/* PRINT_SDPOSFUNC
 *
 * Generate sdposfunc(), sdvelfunc(), sdstatfunc(), sdstdyfunc(), sdmotfunc().
 * These are small routines which are in the format required by the
 * root finder or the integrators.  Sdmotfunc() is used by sdmotion()
 * to pass to the sdvinteg() integrator.  The other routines are used
 * by sdassemble(), sdinitvel() and sdstatic() as fodder for sdroot().
 *
 *    sdposfunc(vars,param,resid)             -- param[0] is the current time
 *      real vars[nu], param[1], resid[nc]    
 *
 *    sdvelfunc(vars,param,resid)             -- param[0..nq-1] are the current
 *      real vars[nu], param[nq+1], resid[nc]    q's, param[nq] is the time
 *
 *    sdstatfunc(vars,param,resid)            -- param[0..nu-1] are the current
 *      real vars[nu],param[nu+1],resid[nc+nu]   u's, param[nu] is the time
 *
 *    sdstdyfunc(vars,param,resid)            -- param[0] is the current time
 *      real vars[2*nu], param[1], resid[2*nc+nu]
 *
 *    sdmotfunc(t,state,dstate,param,status)  -- param[0] is required ctol
 *      real t,state[nq+nu],dstate[nq+nu],param[1]
 *      int *status;
 *    
 */
void
PRINT_SDPOSFUNC(FILE *F)
{
    char ndof[10], ncons[10], callstr[200];
    int s1, nq1;

    s1 = SysI.s ? SysI.s : 1;
    nq1 = SysI.nq ? SysI.nq : 1;

    esprintf(ndof, "%d", SysI.s);
    esprintf(ncons, "%d", SysI.nc);

    efprintf(F, "\n\
%{These routines are passed to %Aroot.%}");

/* sdposfunc
 *
 * Returns current perrs as a function of time and hinge positions.
 * Time is hidden in the first element of param[].  Hinge positions
 * are passed in using Euler angles for ball joints, so they must be
 * converted to Euler parameters before we can calculate the perrs.
 */
    declare_proc(F, 0, "posfunc",
      VT_ARRAY,               "vars",  s1, 0,
      VT_ARRAY,               "param", 1, 0,
      VT_USER, &SysI.type_Arr_nc, "resid", 
      0);
    efprintf(F, Lang->proc_dbegin);

    declare_vars(F, 0, 
      VT_INTEGER, "i", 
      VT_ARRAY,   "pos", nq1, 0,
      VT_ARRAY,   "vel", s1, 0,
      0);

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    FORCNT("100", "i", ndof);
      RSET("vel%(i%)", 0.);
    ENDFOR("100");

    CALL("%Aang2st(vars,pos)");
    if (lang_is_class()) {
        emit_state_call(F, "param[0]", "pos", 0, "vel", 0, 0);
        if (SysI.np)
            emit_motion_call(F, "param[0]", "pos", 0, "vel", 0, 0);
    } else {
        esprintf(callstr, "%Astate(param%(%@d%),pos,vel)", 0);
        CALL(callstr);
        if (SysI.np) {
            esprintf(callstr, "%Aumotion(param%(%@d%),pos,vel)", 0);
            CALL(callstr);
        }
    }
    CALL("%Aperr(resid)");

    efprintf(F, Lang->proc_end);

/* sdvelfunc
 *
 * Returns current verrs as a function of time, hinge positions, and 
 * hinge velocities.  The vars are the hinge velocities.  The hinge
 * positions are in the first nq elements of param, with time following
 * in the nq+1st position.  The hinge positions are already in Euler
 * parameter form so no conversion is necessary.
 */
    declare_proc(F, 0, "velfunc",
      VT_ARRAY,               "vars",  s1, 0,
      VT_ARRAY,               "param", SysI.nq+1, 0,
      VT_USER, &SysI.type_Arr_nc, "resid", 
      0);
    efprintf(F, Lang->proc_dbegin);

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    if (lang_is_class()) {
        char when[32];
        snprintf(when, sizeof when, "param[%d]", SysI.nq);
        emit_state_call(F, when, "param", 0, "vars", 0, 0);
        if (SysI.np)
            emit_motion_call(F, when, "param", 0, "vars", 0, 0);
    } else {
        esprintf(callstr, "%Astate(param%(%@d%),param,vars)", SysI.nq);
        CALL(callstr);
        if (SysI.np) {
            esprintf(callstr, "%Aumotion(param%(%@d%),param,vars)", SysI.nq);
            CALL(callstr);
        }
    }
    CALL("%Averr(resid)");

    efprintf(F, Lang->proc_end);

/* sdstatfunc
 *
 * Returns as a function of time and hinge positions, the current perrs
 * followed by the current hinge accelerations.  Hinge velocities are 
 * passed in param[0..nu-1].  Time is passed in param[nu].
 * Hinge positions
 * are passed in using Euler angles for ball joints, so they must be
 * converted to Euler parameters before we can calculate the perrs.
 */
    declare_proc(F, 0, "statfunc",
      VT_ARRAY,               "vars",  s1, 0,
      VT_ARRAY,               "param", SysI.s+1, 0,
      VT_ARRAY,        "resid", SysI.nc+s1, 0,
      0);
    efprintf(F, Lang->proc_dbegin);

    declare_vars(F, 0, 
      VT_ARRAY,   "pos",     nq1, 0,
      VT_ARRAY,   "qdotdum", nq1, 0, 
      0);

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    CALL("%Aang2st(vars,pos)");
    if (lang_is_class()) {
        char when[32];
        snprintf(when, sizeof when, "param[%d]", SysI.s);
        emit_state_call(F, when, "pos", 0, "param", 0, 0);
        if (SysI.np)
            emit_motion_call(F, when, "pos", 0, "param", 0, 0);
        emit_force_call(F, when, "pos", 0, "param", 0, 0);
        emit_cons_call(F, "perr", "resid", 0, 0);
        emit_deriv_call(F, "qdotdum", 0, "resid", SysI.nc);
    } else {
        esprintf(callstr, "%Astate(param%(%@d%),pos,param)", SysI.s);
        CALL(callstr);
        if (SysI.np) {
            esprintf(callstr, "%Aumotion(param%(%@d%),pos,param)", SysI.s);
            CALL(callstr);
        }
        esprintf(callstr, "%Auforce(param%(%@d%),pos,param)", SysI.s);
        CALL(callstr);
        CALL("%Aperr(resid)");
        esprintf(callstr, "%Aderiv(qdotdum,%%Rresid%(%@d%))", SysI.nc);
        CALL(callstr);
    }

    efprintf(F, Lang->proc_end);

/* sdstdyfunc
 *
 * Returns as a function of time, hinge positions, and hinge velocities,
 * the current perrs and verrs followed by the current hinge accelerations.  
 * Time is passed in param[0].  Hinge positions
 * are passed in using Euler angles for ball joints, so they must be
 * converted to Euler parameters before we can calculate the perrs.
 */
    declare_proc(F, 0, "stdyfunc",
      VT_ARRAY,               "vars",  2*s1, 0,
      VT_ARRAY,               "param", 1, 0,
      VT_ARRAY,        "resid", 2*SysI.nc+s1, 0,
      0);
    efprintf(F, Lang->proc_dbegin);

    declare_vars(F, 0, 
      VT_ARRAY,   "pos",     nq1, 0,
      VT_ARRAY,   "qdotdum", nq1, 0, 
      0);

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    if (lang_is_class())
        emit_st_convert(F, "ang2st", "vars", 0, s1, "pos", 0,
                        SysI.nq ? SysI.nq : 1);
    else
        CALL("%Aang2st(vars,pos)");
    if (lang_is_class()) {
        emit_state_call(F, "param[0]", "pos", 0, "vars", SysI.s, 1);
        if (SysI.np)
            emit_motion_call(F, "param[0]", "pos", 0, "vars", SysI.s, 1);
        emit_force_call(F, "param[0]", "pos", 0, "vars", SysI.s, 1);
        emit_cons_call(F, "perr", "resid", 0, 0);
        emit_cons_call(F, "verr", "resid", SysI.nc, 1);
        emit_deriv_call(F, "qdotdum", 0, "resid", 2*SysI.nc);
    } else {
        esprintf(callstr, "%Astate(param%(%@d%),pos,%%Rvars%(%@d%))", 0, SysI.s);
        CALL(callstr);
        if (SysI.np) {
            esprintf(callstr,
                     "%Aumotion(param%(%@d%),pos,%%Rvars%(%@d%))", 0,SysI.s);
            CALL(callstr);
        }
        esprintf(callstr, "%Auforce(param%(%@d%),pos,%%Rvars%(%@d%))", 0, SysI.s);
        CALL(callstr);
        CALL("%Aperr(resid)");
        esprintf(callstr, "%Averr(%%Rresid%(%@d%))", SysI.nc);
        CALL(callstr);
        esprintf(callstr, "%Aderiv(qdotdum,%%Rresid%(%@d%))", 2*SysI.nc);
        CALL(callstr);
    }

    efprintf(F, Lang->proc_end);

/* sdmotfunc
 *
 * Returns as a function of time, hinge positions and hinge velocities,
 * the derivatives of the hinge positions and velocities.
 */

    efprintf(F, "\n\
%{This routine is passed to the integrator.%}");

    declare_proc(F, 0, "motfunc",
      VT_REAL,               "time",  
      VT_ARRAY,               "state",  SysI.nq+s1, 0,
      VT_ARRAY,        "dstate", SysI.nq+s1, 0,
      VT_ARRAY,               "param", 1, 0,
      VT_INTEGER|VT_BYREF, "status", 
      0);

    efprintf(F, Lang->proc_dbegin);
    if (SysI.nc) {
        declare_vars(F, 0, 
          VT_USER, &SysI.type_Arr_nc, "err",
          VT_INTEGER,                      "i",
          0);
    }
    efprintf(F, Lang->proc_dend);

    efprintf(F, Lang->proc_sbegin);

    if (lang_is_class()) {
        emit_state_call(F, "time", "state", 0, "state", SysI.nq, 1);
        if (SysI.np)
            emit_motion_call(F, "time", "state", 0, "state", SysI.nq, 1);
        emit_force_call(F, "time", "state", 0, "state", SysI.nq, 1);
        emit_deriv_call(F, "dstate", 0, "dstate", SysI.nq);
    } else {
        esprintf(callstr, "%Astate(time,state,%%Rstate%(%@d%))", SysI.nq);
        CALL(callstr);
        if (SysI.np) {
            esprintf(callstr, "%Aumotion(time,state,%%Rstate%(%@d%))", SysI.nq);
            CALL(callstr);
        }
        esprintf(callstr, "%Auforce(time,state,%%Rstate%(%@d%))", SysI.nq);
        CALL(callstr);
        esprintf(callstr, "%Aderiv(dstate,%%Rdstate%(%@d%))", SysI.nq);
        CALL(callstr);
    }

    if (SysI.nc) {
        SETREF("status", "1"); /* assume constraints violated */
        CALL("%Averr(err)");
        FORCNT("100", "i", ncons);
          IFCOND efprintf(F, "%@D%s(err%(i%))%sparam%(%@d%)",
                   Lang->func_abs,GT,0);
            THEN RETURN;
          ENDIF;
        ENDFOR("100");
        CALL("%Aperr(err)");
        FORCNT("200", "i", ncons);
          IFCOND efprintf(F, "%@D%s(err%(i%))%sparam%(%@d%)",
                   Lang->func_abs,GT,0);
            THEN RETURN;
          ENDIF;
        ENDFOR("200");
    }

    SETREF("status", "0");
    efprintf(F, Lang->proc_end);
}

/* PRINT_SDANAL
 *
 * Generate the analysis routines sdassemble(), sdinitvel(), sdstatic(),
 * sdsteady(), and sdmotion().
 *
 *    sdassemble(time,state,lock,tol,maxevals,fcnt,err)
 *      real time,state[nq+nu],tol
 *      int  lock[nu], maxevals, *fcnt, *err
 *
 * This routine performs an assembly analysis, attempting to meet all
 * position constraints to within tol.  err=0, success; 1, failed; 2,
 * exceeded maxevals calls to sdstate().  If there is any prescribed
 * motion, this routine expects to be able to call a user written
 * sdumotion() routine.
 *
 *    sdinitvel(time,state,lock,tol,maxevals,fcnt,err)
 *      real time,state[nq+nu],tol
 *      int  lock[nu], maxevals, *fcnt, *err, 
 *
 * This routine performs an initial velocity analysis, attempting to meet 
 * all velocity constraints to within tol.  err=0, success; 1, failed; 2,
 * exceeded maxevals calls to sdstate().  If there is any prescribed motion, 
 * this routine expects to be able to call a user written sdumotion() 
 * routine.  A successful sdassemble() should have been done first.  
 * Sdinitvel() does not alter the q's at all; it just fiddles with the u's.
 *
 *    sdstatic(time,state,lock,ctol,tol,maxevals,fcnt,err)
 *      real ctol
 *
 * Performs a static analysis of the system starting with the passed-in
 * q's in state, using the u's as they are supplied in state.  Tries to find 
 * a set of q's which yield all-zero udot's with the given u's.  Maintains 
 * position constraints to ctol, IGNORES velocity constraints, attempts
 * to get all the udot's below tol.  err=0, success; 1, failed; 2,
 * exceeded maxevals calls to sdstate().  The user-written sduforce()
 * routine will be called.  If there is any prescribed motion, sdumotion()
 * will be called as well.
 *
 *    sdsteady(time,state,lock,ctol,tol,maxevals,fcnt,err)
 *      real ctol
 *
 * Performs a steady motion analysis of the system starting with the passed-in
 * q's and u's in state.  Tries to find a set of q's and u's which yield 
 * all-zero udot's.  Maintains position constraints and velocity constraints
 * to ctol, attempts to get all the udot's below tol.  err=0, success; 
 * 1, failed; 2, exceeded maxevals calls to sdstate().  The user-written 
 * sduforce() routine will be called.  If there is any prescribed motion, 
 * sdumotion() will be called as well.
 *
 *    sdmotion(time,state,dstate,dt,ctol,tol,err)
 *      real dt
 *
 * Integrates the equations of motion from time to time+dt, updating
 * time, state, and dstate and achieving a local integration error below tol.  
 * This routine should be called once with dt=0
 * to initialize dstate and internal data structures (the step size).  After 
 * that, pass dstate in unchanged from one call to the next.  err=0, 
 * success; err=1, warning: possible discontinuity; err=2, a position or
 * velocity constraint error exceeded ctol.
 *    
 */

#define ERR_OK "0"
#define ERR_FAILED "1"
#define ERR_RANOUTOFTIME "2"

void
PRINT_SDANAL(FILE *F)
{
    int nfunc = SysI.nc,    /* problem size for assemble and initvel */
        nvar  = SysI.s?SysI.s : 1,
        nfnv  = nfunc+nvar,
        ndes;

    int s1;

    char numq[10],numu[10],numc[10],callstr[200],str_flt0[10];

    s1 = SysI.s ? SysI.s : 1;

    esprintf(numq, "%d", SysI.nq);
    esprintf(numu, "%d", SysI.s);
    esprintf(numc, "%d", SysI.nc);
    esprintf(str_flt0, "%r", 0.);

/* sdassemble
 *
 * This routine performs assembly analysis using sdroot().
 */
    efprintf(F, "\n%{This routine performs assembly analysis.%}");

    declare_proc(F, 0,                 "assemble",
      VT_REAL,                               "time",  
      VT_ARRAY,                               "state", SysI.nq+s1, 0,
      VT_ARRAY|VT_INTEGER,         "lock", s1, 0,
      VT_REAL,                               "tol", 
      VT_INTEGER,                      "maxevals",
      VT_DUP|VT_BYREF,                 "fcnt",
      VT_DUP|VT_BYREF,                 "err",
      0);
    efprintf(F, Lang->proc_dbegin);
 
    declare_vars(F, 0, 
      VT_USER, &SysI.type_Arr_nc,         "perrs", /* nfunc long */
      VT_ARRAY,                         "param", 1, 0,
      VT_INTEGER,                        "i", 
      0);
    if (Lang==&FORTRAN_language) /* sorry */
        efprintf(F,"external %Aposfunc%;\n");

    if (SysI.nc > 0) {
        declare_vars(F, 0, 
          VT_ARRAY,                        "jw", nfunc*nvar, 0,
          VT_ARRAY,                         "dw", 2*nfnv*nfnv, 0,
          VT_ARRAY,                        "rw", 7*nfunc + 9*nvar, 0,
          VT_ARRAY|VT_INTEGER,                 "iw", 4*nfnv, 0,
          VT_INTEGER,                        "rooterr",
          0);
    }

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    chkgentime(F, ROU_sdassemble);

    efprintf(F, "param%(%@d%)%=time%;\n", 0);
    if (SysI.nb) {
        if (lang_is_class())
            emit_st_convert(F, "st2ang", "state", 0, SysI.nq ? SysI.nq : 1,
                            "state", 0, s1);
        else
            CALL("%Ast2ang(state,state)");
    }
    if (SysI.nc) {
        if (lang_is_class()) {
            char vext[16], rext[32];
            snprintf(vext, sizeof vext, "%d", s1);
            stored_extent(rext, sizeof rext, SysI.nc, "kNc");
            emit_root_call(F, "posfunc", vext, "1", rext,
                           "state.data()", "perrs",
                           nfunc, nvar, 0, "tol");
        } else {
            esprintf(callstr,
            "%Aroot(%Aposfunc,state,param,%d,%d,0,lock,tol,tol,maxevals,%%&\
jw,dw,rw,iw,perrs,fcnt,%%Rrooterr)",nfunc,nvar);
            CALL(callstr);
        }
    } else {
        SETREF("err", ERR_OK);
        SETREF("fcnt", "0");
    }

    /* make sure the last call to sdstate() was made with the correct
       state */
    if (lang_is_class()) {
        char v[240], buf[400], vext[16];
        snprintf(vext, sizeof vext, "%d", s1);
        cxx_span_rebind(v, sizeof v, lang_float_name(), "state", vext);
        snprintf(buf, sizeof buf, "%sposfunc(%s, param, perrs)", gPrefix, v);
        cxx_emit_stmt(F, buf);
    } else
        CALL("%Aposfunc(state,param,perrs)");
    INCREF("fcnt", "1");
    if (SysI.nb) {
        if (lang_is_class())
            emit_st_convert(F, "ang2st", "state", 0, s1,
                            "state", 0, SysI.nq ? SysI.nq : 1);
        else
            CALL("%Aang2st(state,state)");
    }
        
    if (SysI.nc) {
        IF ("rooterr", EQ, ERR_OK)
        THEN SETREF("err", ERR_OK);
        ELSE 
          IFCOND REF("fcnt"); efprintf(F, "%smaxevals", GE);
            THEN SETREF("err", ERR_RANOUTOFTIME);
            ELSE SETREF("err", ERR_FAILED);
          ENDIF;
        ENDIF;
    }

    efprintf(F, Lang->proc_end);

/* sdinitvel
 *
 * This routine performs initial velocity analysis using sdroot().
 */
    efprintf(F, "\n%{This routine performs initial velocity analysis.%}");

    declare_proc(F, 0,                 "initvel",
      VT_REAL,                               "time",  
      VT_ARRAY,                               "state", SysI.nq+s1, 0,
      VT_ARRAY|VT_INTEGER,         "lock", s1, 0,
      VT_REAL,                               "tol", 
      VT_INTEGER,                      "maxevals",
      VT_DUP|VT_BYREF,                 "fcnt",
      VT_INTEGER|VT_BYREF,         "err",
      0);
    efprintf(F, Lang->proc_dbegin);
 
    declare_vars(F, 0, 
      VT_USER, &SysI.type_Arr_nc,         "verrs", /* nfunc long */
      VT_ARRAY,                         "param", SysI.nq+1, 0,
      VT_INTEGER,                        "i",
      0);
    if (Lang==&FORTRAN_language) /* sorry */
        efprintf(F,"external %Avelfunc%;\n");

    if (SysI.nc > 0) {
        declare_vars(F, 0, 
          VT_ARRAY,                        "jw", nfunc*nvar, 0,
          VT_ARRAY,                         "dw", 2*nfnv*nfnv, 0,
          VT_ARRAY,                        "rw", 7*nfunc + 9*nvar, 0,
          VT_ARRAY|VT_INTEGER,                 "iw", 4*nfnv, 0,
          VT_INTEGER,                        "rooterr",
          0);
    }

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    chkgentime(F, ROU_sdinitvel);

    FORCNT("100", "i", numq);
      SET("param%(i%)", "state%(i%)");
    ENDFOR("100");
    efprintf(F, "param%(%@d%)%=time%;\n",SysI.nq);
                                   
    if (SysI.nc) {
        if (lang_is_class()) {
            char vext[16], pext[16], rext[32], vptr[32];
            snprintf(vext, sizeof vext, "%d", s1);
            snprintf(pext, sizeof pext, "%d", SysI.nq + 1);
            stored_extent(rext, sizeof rext, SysI.nc, "kNc");
            snprintf(vptr, sizeof vptr, "&state[%d]", SysI.nq);
            emit_root_call(F, "velfunc", vext, pext, rext,
                           vptr, "verrs", nfunc, nvar, 0, "tol");
        } else {
            esprintf(callstr,
"%Aroot(%Avelfunc,%%Rstate%(%@d%),param,%d,%d,0,lock,tol,tol,maxevals,%%&\
jw,dw,rw,iw,verrs,fcnt,%%Rrooterr)",SysI.nq,nfunc,nvar);
            CALL(callstr);
        }
    } else {
        SETREF("err", ERR_OK);
        SETREF("fcnt", "0");
    }

    /* make sure the last call to sdstate() was made with the correct
       state */
    if (lang_is_class()) {
        char v[240], buf[400], vext[16];
        snprintf(vext, sizeof vext, "%d", s1);
        cxx_span_view(v, sizeof v, lang_float_name(), "state", SysI.nq, vext);
        snprintf(buf, sizeof buf, "%svelfunc(%s, param, verrs)", gPrefix, v);
        cxx_emit_stmt(F, buf);
    } else {
        esprintf(callstr,"%Avelfunc(%%Rstate%(%@d%),param,verrs)", SysI.nq);
        CALL(callstr);
    }
    INCREF("fcnt", "1");
        
    if (SysI.nc) {
        IF ("rooterr", EQ, ERR_OK)
        THEN SETREF("err", ERR_OK);
        ELSE 
          IFCOND REF("fcnt"); efprintf(F, "%smaxevals", GE);
            THEN SETREF("err", ERR_RANOUTOFTIME);
            ELSE SETREF("err", ERR_FAILED);
          ENDIF;
        ENDIF;
    }

    efprintf(F, Lang->proc_end);

/* sdstatic
 *
 * This routine performs static analysis using sdroot().
 */
    nfunc = SysI.nc+s1;        /* problem size for static analysis */
    nvar  = s1;
    nfnv  = nfunc+nvar;
    ndes  = s1;

    efprintf(F, "\n%{This routine performs static analysis.%}");

    declare_proc(F, 0, "static",
      VT_REAL,               "time",  
      VT_ARRAY,               "state", SysI.nq+s1, 0,
      VT_ARRAY|VT_INTEGER, "lock", nvar, 0,
      VT_REAL,               "ctol", 
      VT_DUP,               "tol", 
      VT_INTEGER,      "maxevals",
      VT_DUP|VT_BYREF, "fcnt",
      VT_DUP|VT_BYREF, "err",
      0);
    efprintf(F, Lang->proc_dbegin);
 
    declare_vars(F, 0, 
      VT_ARRAY,     "resid", nfunc, 0,
      VT_ARRAY,     "param", SysI.s+1, 0,
      VT_ARRAY,            "jw", nfunc*nvar, 0,
      VT_ARRAY,     "dw", 2*nfnv*nfnv, 0,
      VT_ARRAY,            "rw", 7*nfunc + 9*nvar, 0,
      VT_ARRAY|VT_INTEGER, "iw", 4*nfnv, 0,
      VT_INTEGER,   "rooterr",
      VT_DUP,       "i",
      0);
    if (Lang==&FORTRAN_language) /* sorry */
        efprintf(F,"external %Astatfunc%;\n");

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    chkgentime(F, ROU_sdstatic);

    FORCNT("100", "i", numu);
      efprintf(F, "param%(i%)%=state%(%d+i%)%;\n", SysI.nq);
    ENDFOR("100");
    efprintf(F, "param%(%@d%)%=time%;\n", SysI.s);
    if (SysI.nb) {
        if (lang_is_class())
            emit_st_convert(F, "st2ang", "state", 0, SysI.nq ? SysI.nq : 1,
                            "state", 0, s1);
        else
            CALL("%Ast2ang(state,state)");
    }
    if (lang_is_class()) {
        char vext[16], pext[16], rext[16];
        snprintf(vext, sizeof vext, "%d", s1);
        snprintf(pext, sizeof pext, "%d", SysI.s + 1);
        snprintf(rext, sizeof rext, "%d", SysI.nc + s1);
        emit_root_call(F, "statfunc", vext, pext, rext,
                       "state.data()", "resid", nfunc, nvar, ndes, "ctol");
    } else {
        esprintf(callstr,
        "%Aroot(%Astatfunc,state,param,%d,%d,%d,lock,%%&ctol,tol,maxevals,\
jw,dw,rw,iw,resid,fcnt,%%Rrooterr)",nfunc,nvar,ndes);
        CALL(callstr);
    }
    /* make sure last calls to sdstate() and sdderiv() were done on the
       correct state */
    if (lang_is_class()) {
        char v[240], buf[400], vext[16];
        snprintf(vext, sizeof vext, "%d", s1);
        cxx_span_rebind(v, sizeof v, lang_float_name(), "state", vext);
        snprintf(buf, sizeof buf, "%sstatfunc(%s, param, resid)", gPrefix, v);
        cxx_emit_stmt(F, buf);
    } else
        CALL("%Astatfunc(state,param,resid)");
    INCREF("fcnt","1");
    if (SysI.nb) {
        if (lang_is_class())
            emit_st_convert(F, "ang2st", "state", 0, s1,
                            "state", 0, SysI.nq ? SysI.nq : 1);
        else
            CALL("%Aang2st(state,state)");
    }
    
    IF ("rooterr", EQ, ERR_OK)
    THEN SETREF("err", ERR_OK);
    ELSE 
      IFCOND REF("fcnt"); efprintf(F, "%smaxevals", GE);
        THEN SETREF("err", ERR_RANOUTOFTIME);
        ELSE SETREF("err", ERR_FAILED);
      ENDIF;
    ENDIF;

    efprintf(F, Lang->proc_end);

/* sdsteady
 *
 * This routine performs `steady motion' analysis using sdroot().
 */
    nfunc = 2*SysI.nc+s1;        /* problem size for steady analysis */
    nvar  = 2*s1;
    nfnv  = nfunc+nvar;
    ndes  = s1;

    efprintf(F, "\n%{This routine performs steady motion analysis.%}");

    declare_proc(F, 0, "steady",
      VT_REAL,               "time",  
      VT_ARRAY,               "state", SysI.nq+s1, 0,
      VT_ARRAY|VT_INTEGER, "lock", nvar, 0,
      VT_REAL,               "ctol", 
      VT_DUP,               "tol", 
      VT_INTEGER,      "maxevals",
      VT_DUP|VT_BYREF, "fcnt",
      VT_DUP|VT_BYREF, "err",
      0);
    efprintf(F, Lang->proc_dbegin);
 
    declare_vars(F, 0, 
      VT_ARRAY,     "resid", nfunc, 0,
      VT_ARRAY,     "param", 1, 0,
      VT_ARRAY|VT_COND, SysI.nb, "vars", nvar, 0,
      0);
    declare_vars(F, 0, 
      VT_ARRAY,            "jw", nfunc*nvar, 0,
      VT_ARRAY,     "dw", 2*nfnv*nfnv, 0,        /* that's a lot! */
      VT_ARRAY,            "rw", 7*nfunc + 9*nvar, 0,
      VT_ARRAY|VT_INTEGER, "iw", 4*nfnv, 0,
      VT_INTEGER,   "rooterr",
      VT_DUP,       "i",
      0);
    if (Lang==&FORTRAN_language) /* sorry */
        efprintf(F,"external %Astdyfunc%;\n");

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    chkgentime(F, ROU_sdsteady);

    efprintf(F, "param%(%@d%)%=time%;\n", 0);

    /* If there are balls, we'll have to use our own array for the variables.
     * Just converting the state using sdst2ang() won't work because there
     * would be a gap of `nb' elements between the q's and the u's.
     */
    if (SysI.nb) {
        if (lang_is_class())
            emit_st_convert(F, "st2ang", "state", 0, SysI.nq ? SysI.nq : 1,
                            "vars", 0, s1);
        else
            CALL("%Ast2ang(state,vars)");
        FORCNT("100", "i", numu);
          efprintf(F, "vars%(%d+i%)%=state%(%d+i%)%;\n", SysI.s,SysI.nq);
        ENDFOR("100");
    }
    if (lang_is_class()) {
        char vext[16], rext[16], vptr[32];
        snprintf(vext, sizeof vext, "%d", 2 * s1);
        snprintf(rext, sizeof rext, "%d", 2 * SysI.nc + s1);
        /* vars is a local array and decays; state is a span. */
        if (!SysI.nb)
            snprintf(vptr, sizeof vptr, "state.data()");
        else
            snprintf(vptr, sizeof vptr, "vars");
        emit_root_call(F, "stdyfunc", vext, "1", rext,
                       vptr, "resid", nfunc, nvar, ndes, "ctol");
    } else {
        esprintf(callstr,
        "%Aroot(%Astdyfunc,%s,param,%d,%d,%d,lock,%%&ctol,tol,maxevals,\
jw,dw,rw,iw,resid,fcnt,%%Rrooterr)",SysI.nb ? "vars":"state", nfunc,nvar,ndes);
        CALL(callstr);
    }
    /* make sure last calls to sdstate() and sdderiv() were done on the
       correct state */
    if (lang_is_class()) {
        char v[240], buf[400], vext[16];
        const char* src = SysI.nb ? "vars" : "state";
        snprintf(vext, sizeof vext, "%d", 2 * s1);
        cxx_span_rebind(v, sizeof v, lang_float_name(), src, vext);
        snprintf(buf, sizeof buf, "%sstdyfunc(%s, param, resid)", gPrefix, v);
        cxx_emit_stmt(F, buf);
    } else {
        esprintf(callstr,"%Astdyfunc(%s,param,resid)",SysI.nb?"vars":"state");
        CALL(callstr);
    }
    INCREF("fcnt","1");
    if (SysI.nb) {
        if (lang_is_class())
            emit_st_convert(F, "ang2st", "vars", 0, s1,
                            "state", 0, SysI.nq ? SysI.nq : 1);
        else
            CALL("%Aang2st(vars,state)");
        FORCNT("200", "i", numu);
          efprintf(F, "state%(%d+i%)%=vars%(%d+i%)%;\n", SysI.nq,SysI.s);
        ENDFOR("200");
    }
    
    IF ("rooterr", EQ, ERR_OK)
    THEN SETREF("err", ERR_OK);
    ELSE 
      IFCOND REF("fcnt"); efprintf(F, "%smaxevals", GE);
        THEN SETREF("err", ERR_RANOUTOFTIME);
        ELSE SETREF("err", ERR_FAILED);
      ENDIF;
    ENDIF;

    efprintf(F, Lang->proc_end);

/* sdmotion
 *
 * This routine performs system integration using sdvinteg().
 */

    nfunc = SysI.nq+s1;  /* length of state array */

    efprintf(F, "\n%{This routine performs state integration.%}");

    declare_proc(F, 0, "motion",
      VT_REAL|VT_BYREF, "time",  
      VT_ARRAY,                "state", nfunc, 0,
      VT_DUP,                 "dstate",
      VT_REAL,                "dt", 
      VT_DUP,                "ctol", 
      VT_DUP,                "tol", 
      VT_INTEGER|VT_BYREF, "flag",
      VT_INTEGER|VT_BYREF, "err",
      0);
    efprintf(F, Lang->proc_dbegin);
 
    if (!(Lang->flags & LANG_CLASS))
        declare_vars(F, DECL_STATIC,
          VT_REAL, "step", /* also see below for Fortran hack */
          0);
    declare_vars(F, 0, 
      VT_ARRAY,                 "work", 6*nfunc, 0,
      VT_REAL,                 "ttime",
      VT_ARRAY,                 "param", 1, 0,
      VT_INTEGER,         "vintgerr",
      VT_DUP,                 "which",
      VT_DUP,                 "ferr",
      VT_DUP,                 "i",
      0);
    if (Lang==&FORTRAN_language) { /* sorry for the hack */
        efprintf(F,"external %Amotfunc%;\n");
        /* this forces the Fortran compiler to make "step" static */
        efprintf(F,"data step/%r/%;\n", 0.);
    }

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    chkgentime(F, ROU_sdmotion);

    efprintf(F, "param%(%@d%)%=ctol%;\n", 0);
    efprintf(F, "ttime%="); REF("time"); efprintf(F, "%;\n");

    IFCOND REF("flag"); efprintf(F, "%s0", NE);
    THEN
      CALL("%Amotfunc(ttime,state,dstate,param,%Rferr)");
      SET("step", "dt");
      SETREF("flag", "0");
    ENDIF;

    IF("step", LE, str_flt0);
    THEN
      SET("step", "dt");
    ENDIF;

    if (lang_is_class())
        emit_integ_call(F, nfunc, 0);
    else {
        esprintf(callstr,
           "%Avinteg(%Amotfunc,%%Rttime,state,dstate,param,dt,%%Rstep,%d,tol,%%&\
work,%%Rvintgerr,%%Rwhich)",nfunc);
        CALL(callstr);
    }
    SETREF("time", "ttime");

    /* This works because there is only one thing which causes sdmotfunc()
     * to return bad status -- constraint violation.  That makes all the
     * error numbers the same between sdvinteg and sdmotion. 
     */
    SETREF("err", "vintgerr");

    efprintf(F, Lang->proc_end);

/* sdfmotion
 *
 * This routine performs system integration using sdfinteg().
 */

#define ERR_FMOTION_VIOLCONST         "1"

    nfunc = SysI.nq+s1;  /* length of state array */

    efprintf(F, "\n\
%{This routine performs state integration with a fixed-step integrator.%}");

    declare_proc(F, 0, "fmotion",
      VT_REAL|VT_BYREF, "time",  
      VT_ARRAY,                "state", nfunc, 0,
      VT_DUP,                 "dstate",
      VT_REAL,                "dt", 
      VT_DUP,                "ctol", 
      VT_INTEGER|VT_BYREF, "flag",
      VT_REAL|VT_BYREF,           "errest", 
      VT_INTEGER|VT_BYREF, "err",
      0);
    efprintf(F, Lang->proc_dbegin);
 
    declare_vars(F, 0, 
      VT_ARRAY,                 "work", 4*nfunc, 0,
      VT_REAL,                 "ttime",
      VT_ARRAY,          "param", 1, 0,
      VT_INTEGER,         "ferr",
      VT_DUP,                 "i",
      0);
    if (Lang==&FORTRAN_language) /* sorry */
        efprintf(F,"external %Amotfunc%;\n");

    efprintf(F, Lang->proc_dend);
    efprintf(F, Lang->proc_sbegin);

    chkgentime(F, ROU_sdfmotion);

    efprintf(F, "param%(%@d%)%=ctol%;\n", 0);
    SETREF("err", ERR_OK);
    efprintf(F, "ttime%="); REF("time"); efprintf(F, "%;\n");

    IFCOND REF("flag"); efprintf(F, "%s0", NE);
    THEN 
      CALL("%Amotfunc(ttime,state,dstate,param,%Rferr)");
      SETREF("flag", "0");
    ENDIF;

    if (lang_is_class())
        emit_integ_call(F, nfunc, 1);
    else {
        esprintf(callstr,
            "%Afinteg(%Amotfunc,%%Rttime,state,dstate,param,dt,%d,%%&\
work,errest,%%Rferr)", nfunc);
        CALL(callstr);
    }
    IF("ferr", NE, ERR_OK);
      THEN SETREF("err", ERR_FMOTION_VIOLCONST);
    ENDIF;
    SETREF("time", "ttime");
    
    efprintf(F, Lang->proc_end);
}
