/* ACLE support for AArch64 SVE (__ARM_FEATURE_SVE intrinsics)
   Copyright (C) 2020-2026 Free Software Foundation, Inc.

   This file is part of GCC.

   GCC is free software; you can redistribute it and/or modify it
   under the terms of the GNU General Public License as published by
   the Free Software Foundation; either version 3, or (at your option)
   any later version.

   GCC is distributed in the hope that it will be useful, but
   WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
   General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with GCC; see the file COPYING3.  If not see
   <http://www.gnu.org/licenses/>.  */

#ifndef GCC_AARCH64_SVE_BUILTINS_SVE2_H
#define GCC_AARCH64_SVE_BUILTINS_SVE2_H

namespace aarch64_acle
{
  namespace functions
  {
    extern const function_base *const svaba;
    extern const function_base *const svabal;
    extern const function_base *const svabalb;
    extern const function_base *const svabalt;
    extern const function_base *const svabdlb;
    extern const function_base *const svabdlt;
    extern const function_base *const svadalp;
    extern const function_base *const svadclb;
    extern const function_base *const svadclt;
    extern const function_base *const svaddhnb;
    extern const function_base *const svaddhnt;
    extern const function_base *const svaddlb;
    extern const function_base *const svaddlbt;
    extern const function_base *const svaddlt;
    extern const function_base *const svaddp;
    extern const function_base *const svaddqp;
    extern const function_base *const svaddqv;
    extern const function_base *const svaddsubp;
    extern const function_base *const svaddwb;
    extern const function_base *const svaddwt;
    extern const function_base *const svaesd;
    extern const function_base *const svaesd_lane;
    extern const function_base *const svaesdimc_lane;
    extern const function_base *const svaese;
    extern const function_base *const svaese_lane;
    extern const function_base *const svaesemc_lane;
    extern const function_base *const svaesimc;
    extern const function_base *const svaesmc;
    extern const function_base *const svandqv;
    extern const function_base *const svbcax;
    extern const function_base *const svbdep;
    extern const function_base *const svbext;
    extern const function_base *const svbfmlslb;
    extern const function_base *const svbfmlslb_lane;
    extern const function_base *const svbfmlslt;
    extern const function_base *const svbfmlslt_lane;
    extern const function_base *const svbgrp;
    extern const function_base *const svbsl;
    extern const function_base *const svbsl1n;
    extern const function_base *const svbsl2n;
    extern const function_base *const svcdot;
    extern const function_base *const svcdot_lane;
    extern const function_base *const svclamp;
    extern const function_base *const svcntp;
    extern const function_base *const svcvt1;
    extern const function_base *const svcvt2;
    extern const function_base *const svcvtl;
    extern const function_base *const svcvtl1;
    extern const function_base *const svcvtl2;
    extern const function_base *const svcvtlt;
    extern const function_base *const svcvtlt1;
    extern const function_base *const svcvtlt2;
    extern const function_base *const svcvtn;
    extern const function_base *const svcvtt;
    extern const function_base *const svcvtb;
    extern const function_base *const svcvtnb;
    extern const function_base *const svcvtnt;
    extern const function_base *const svcvtx;
    extern const function_base *const svcvtxnt;
    extern const function_base *const svdup_laneq;
    extern const function_base *const sveor3;
    extern const function_base *const sveorbt;
    extern const function_base *const sveorqv;
    extern const function_base *const sveortb;
    extern const function_base *const svextq;
    extern const function_base *const svfirstp;
    extern const function_base *const svhadd;
    extern const function_base *const svhistcnt;
    extern const function_base *const svhistseg;
    extern const function_base *const svhsub;
    extern const function_base *const svhsubr;
    extern const function_base *const svlastp;
    extern const function_base *const svld1q_gather;
    extern const function_base *const svld1udq;
    extern const function_base *const svld1uwq;
    extern const function_base *const svld2q;
    extern const function_base *const svld3q;
    extern const function_base *const svld4q;
    extern const function_base *const svldnt1_gather;
    extern const function_base *const svldnt1sb_gather;
    extern const function_base *const svldnt1sh_gather;
    extern const function_base *const svldnt1sw_gather;
    extern const function_base *const svldnt1ub_gather;
    extern const function_base *const svldnt1uh_gather;
    extern const function_base *const svldnt1uw_gather;
    extern const function_base *const svlogb;
    extern const function_base *const svmatch;
    extern const function_base *const svmaxnmp;
    extern const function_base *const svmaxnmqv;
    extern const function_base *const svmaxp;
    extern const function_base *const svmaxqv;
    extern const function_base *const svminnmp;
    extern const function_base *const svminnmqv;
    extern const function_base *const svminp;
    extern const function_base *const svminqv;
    extern const function_base *const svmlalb;
    extern const function_base *const svmlalb_lane;
    extern const function_base *const svmlallbb_lane;
    extern const function_base *const svmlallbb;
    extern const function_base *const svmlallbt_lane;
    extern const function_base *const svmlallbt;
    extern const function_base *const svmlalltb_lane;
    extern const function_base *const svmlalltb;
    extern const function_base *const svmlalltt_lane;
    extern const function_base *const svmlalltt;
    extern const function_base *const svmlalt;
    extern const function_base *const svmlalt_lane;
    extern const function_base *const svmlslb;
    extern const function_base *const svmlslb_lane;
    extern const function_base *const svmlslt;
    extern const function_base *const svmlslt_lane;
    extern const function_base *const svmovlb;
    extern const function_base *const svmovlt;
    extern const function_base *const svmullb;
    extern const function_base *const svmullb_lane;
    extern const function_base *const svmullt;
    extern const function_base *const svmullt_lane;
    extern const function_base *const svnbsl;
    extern const function_base *const svnmatch;
    extern const function_base *const svorqv;
    extern const function_base *const svpext_lane;
    extern const function_base *const svpmlal_pair;
    extern const function_base *const svpmov;
    extern const function_base *const svpmov_lane;
    extern const function_base *const svpmul;
    extern const function_base *const svpmull_pair;
    extern const function_base *const svpmullb;
    extern const function_base *const svpmullb_pair;
    extern const function_base *const svpmullt;
    extern const function_base *const svpmullt_pair;
    extern const function_base *const svpmlal_pair;
    extern const function_base *const svpsel_lane;
    extern const function_base *const svqabs;
    extern const function_base *const svqcadd;
    extern const function_base *const svqcvt;
    extern const function_base *const svqcvtn;
    extern const function_base *const svqdmlalb;
    extern const function_base *const svqdmlalb_lane;
    extern const function_base *const svqdmlalbt;
    extern const function_base *const svqdmlalt;
    extern const function_base *const svqdmlalt_lane;
    extern const function_base *const svqdmlslb;
    extern const function_base *const svqdmlslb_lane;
    extern const function_base *const svqdmlslbt;
    extern const function_base *const svqdmlslt;
    extern const function_base *const svqdmlslt_lane;
    extern const function_base *const svqdmulh;
    extern const function_base *const svqdmulh_lane;
    extern const function_base *const svqdmullb;
    extern const function_base *const svqdmullb_lane;
    extern const function_base *const svqdmullt;
    extern const function_base *const svqdmullt_lane;
    extern const function_base *const svqneg;
    extern const function_base *const svqrdcmlah;
    extern const function_base *const svqrdcmlah_lane;
    extern const function_base *const svqrdmlah;
    extern const function_base *const svqrdmlah_lane;
    extern const function_base *const svqrdmlsh;
    extern const function_base *const svqrdmlsh_lane;
    extern const function_base *const svqrdmulh;
    extern const function_base *const svqrdmulh_lane;
    extern const function_base *const svqrshl;
    extern const function_base *const svqrshr;
    extern const function_base *const svqshrn;
    extern const function_base *const svqshrun;
    extern const function_base *const svqrshrn;
    extern const function_base *const svqrshrnb;
    extern const function_base *const svqrshrnt;
    extern const function_base *const svqrshru;
    extern const function_base *const svqrshrun;
    extern const function_base *const svqrshrunb;
    extern const function_base *const svqrshrunt;
    extern const function_base *const svqshl;
    extern const function_base *const svqshlu;
    extern const function_base *const svqshrnb;
    extern const function_base *const svqshrnt;
    extern const function_base *const svqshrunb;
    extern const function_base *const svqshrunt;
    extern const function_base *const svqsubr;
    extern const function_base *const svqxtnb;
    extern const function_base *const svqxtnt;
    extern const function_base *const svqxtunb;
    extern const function_base *const svqxtunt;
    extern const function_base *const svraddhnb;
    extern const function_base *const svraddhnt;
    extern const function_base *const svrax1;
    extern const function_base *const svrevd;
    extern const function_base *const svrhadd;
    extern const function_base *const svrint32x;
    extern const function_base *const svrint32z;
    extern const function_base *const svrint64x;
    extern const function_base *const svrint64z;
    extern const function_base *const svrshl;
    extern const function_base *const svrshr;
    extern const function_base *const svrshrnb;
    extern const function_base *const svrshrnt;
    extern const function_base *const svrsra;
    extern const function_base *const svrsubhnb;
    extern const function_base *const svrsubhnt;
    extern const function_base *const svsbclb;
    extern const function_base *const svsbclt;
    extern const function_base *const svshllb;
    extern const function_base *const svshllt;
    extern const function_base *const svshrnb;
    extern const function_base *const svshrnt;
    extern const function_base *const svsli;
    extern const function_base *const svsm4e;
    extern const function_base *const svsm4ekey;
    extern const function_base *const svsqadd;
    extern const function_base *const svsra;
    extern const function_base *const svsri;
    extern const function_base *const svst1dq;
    extern const function_base *const svst1q_scatter;
    extern const function_base *const svst1wq;
    extern const function_base *const svst2q;
    extern const function_base *const svst3q;
    extern const function_base *const svst4q;
    extern const function_base *const svstnt1_scatter;
    extern const function_base *const svstnt1b_scatter;
    extern const function_base *const svstnt1h_scatter;
    extern const function_base *const svstnt1w_scatter;
    extern const function_base *const svsubhnb;
    extern const function_base *const svsubhnt;
    extern const function_base *const svsublb;
    extern const function_base *const svsublbt;
    extern const function_base *const svsublt;
    extern const function_base *const svsubltb;
    extern const function_base *const svsubp;
    extern const function_base *const svsubwb;
    extern const function_base *const svsubwt;
    extern const function_base *const svtbl2;
    extern const function_base *const svtblq;
    extern const function_base *const svtbx;
    extern const function_base *const svtbxq;
    extern const function_base *const svunpk;
    extern const function_base *const svuqadd;
    extern const function_base *const svuzp;
    extern const function_base *const svuzpq;
    extern const function_base *const svuzpq1;
    extern const function_base *const svuzpq2;
    extern const function_base *const svwhilege;
    extern const function_base *const svwhilegt;
    extern const function_base *const svwhilerw;
    extern const function_base *const svwhilewr;
    extern const function_base *const svxar;
    extern const function_base *const svzip;
    extern const function_base *const svzipq;
    extern const function_base *const svzipq1;
    extern const function_base *const svzipq2;
    extern const function_base *const svluti2_lane;
    extern const function_base *const svluti4_lane;
    extern const function_base *const svluti6;
    extern const function_base *const svluti6_lane;
  }
}

#endif
