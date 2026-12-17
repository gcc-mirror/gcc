/* Get CPU type and Features for x86 processors.
   Copyright (C) 2012-2026 Free Software Foundation, Inc.
   Contributed by Sriraman Tallam (tmsriram@google.com)

This file is part of GCC.

GCC is free software; you can redistribute it and/or modify it under
the terms of the GNU General Public License as published by the Free
Software Foundation; either version 3, or (at your option) any later
version.

GCC is distributed in the hope that it will be useful, but WITHOUT ANY
WARRANTY; without even the implied warranty of MERCHANTABILITY or
FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
for more details.

Under Section 7 of GPL version 3, you are granted additional
permissions described in the GCC Runtime Library Exception, version
3.1, as published by the Free Software Foundation.

You should have received a copy of the GNU General Public License and
a copy of the GCC Runtime Library Exception along with this program;
see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see
<http://www.gnu.org/licenses/>.  */

/* Processor Vendor and Models. */

enum processor_vendor
{
  VENDOR_INTEL = 1,
  VENDOR_AMD,
  VENDOR_ZHAOXIN,
  VENDOR_HYGON,
  VENDOR_OTHER,
  VENDOR_CENTAUR,
  VENDOR_CYRIX,
  VENDOR_NSC,

  /* Maximum values must be at the end of this enum.  */
  VENDOR_MAX,
  BUILTIN_VENDOR_MAX = VENDOR_OTHER
};

/* Any new types or subtypes have to be inserted at the end. */

enum processor_types
{
  INTEL_BONNELL = 1,
  INTEL_CORE2,
  INTEL_COREI7,
  AMDFAM10H,
  AMDFAM15H,
  INTEL_SILVERMONT,
  AMD_BTVER1 = 8,
  AMD_BTVER2,
  AMDFAM17H,
  INTEL_GOLDMONT = 12,
  INTEL_GOLDMONT_PLUS,
  INTEL_TREMONT,
  AMDFAM19H,
  ZHAOXIN_FAM7H,
  INTEL_SIERRAFOREST,
  INTEL_GRANDRIDGE,
  INTEL_CLEARWATERFOREST,
  AMDFAM1AH,
  HYGONFAM18H,
  CPU_TYPE_MAX,
  BUILTIN_CPU_TYPE_MAX = CPU_TYPE_MAX
};

enum processor_subtypes
{
  INTEL_COREI7_NEHALEM = 1,
  INTEL_COREI7_WESTMERE,
  INTEL_COREI7_SANDYBRIDGE,
  AMDFAM10H_BARCELONA,
  AMDFAM10H_SHANGHAI,
  AMDFAM10H_ISTANBUL,
  AMDFAM15H_BDVER1,
  AMDFAM15H_BDVER2,
  AMDFAM15H_BDVER3,
  AMDFAM15H_BDVER4,
  AMDFAM17H_ZNVER1,
  INTEL_COREI7_IVYBRIDGE,
  INTEL_COREI7_HASWELL,
  INTEL_COREI7_BROADWELL,
  INTEL_COREI7_SKYLAKE,
  INTEL_COREI7_SKYLAKE_AVX512,
  INTEL_COREI7_CANNONLAKE,
  INTEL_COREI7_ICELAKE_CLIENT,
  INTEL_COREI7_ICELAKE_SERVER,
  AMDFAM17H_ZNVER2,
  INTEL_COREI7_CASCADELAKE,
  INTEL_COREI7_TIGERLAKE,
  INTEL_COREI7_COOPERLAKE,
  INTEL_COREI7_SAPPHIRERAPIDS,
  INTEL_COREI7_ALDERLAKE,
  AMDFAM19H_ZNVER3,
  INTEL_COREI7_ROCKETLAKE,
  ZHAOXIN_FAM7H_LUJIAZUI,
  AMDFAM19H_ZNVER4,
  INTEL_COREI7_GRANITERAPIDS,
  INTEL_COREI7_GRANITERAPIDS_D,
  INTEL_COREI7_ARROWLAKE,
  INTEL_COREI7_ARROWLAKE_S,
  INTEL_COREI7_PANTHERLAKE,
  ZHAOXIN_FAM7H_YONGFENG,
  AMDFAM1AH_ZNVER5,
  ZHAOXIN_FAM7H_SHIJIDADAO,
  INTEL_COREI7_DIAMONDRAPIDS,
  INTEL_COREI7_NOVALAKE,
  AMDFAM1AH_ZNVER6,
  HYGONFAM18H_C86_4G_M4,
  HYGONFAM18H_C86_4G_M6,
  HYGONFAM18H_C86_4G_M7,
  HYGONFAM18H_C86_4G_M8,
  INTEL_COREI7_CORALRAPIDS,
  CPU_SUBTYPE_MAX
};

/* Priority of i386 features, greater value is higher priority.   This is
   used to decide the order in which function dispatch must happen.  For
   instance, a version specialized for SSE4.2 should be checked for dispatch
   before a version for SSE3.  */
enum feature_priority
{
  P_NONE = 0,
  P_MMX,
  P_SSE,
  P_SSE2,
  P_X86_64_BASELINE,
  P_SSE3,
  P_SSSE3,
  P_PROC_SSSE3,
  P_SSE4_A,
  P_PROC_SSE4_A,
  P_SSE4_1,
  P_SSE4_2,
  P_PROC_SSE4_2,
  P_POPCNT,
  P_X86_64_V2,
  P_AES,
  P_PCLMUL,
  P_AVX,
  P_PROC_AVX,
  P_BMI,
  P_PROC_BMI,
  P_FMA4,
  P_XOP,
  P_PROC_XOP,
  P_FMA,
  P_PROC_FMA,
  P_BMI2,
  P_AVX2,
  P_PROC_AVX2,
  P_X86_64_V3,
  P_AVX512F,
  P_PROC_AVX512F,
  P_X86_64_V4,
  P_AVX10_1 = 34,
  P_PROC_AVX10_1,
  P_AVX10_2,
  P_APX_F,
  P_PROC_AVX10_2,
  P_AVX10_3,
  P_PROC_AVX10_3,
  P_PROC_DYNAMIC
};

/* ISA Features supported. New features have to be inserted at the end.  */

enum processor_features
{
  FEATURE_CMOV = 0,
  FEATURE_MMX,
  FEATURE_POPCNT,
  FEATURE_SSE,
  FEATURE_SSE2,
  FEATURE_SSE3,
  FEATURE_SSSE3,
  FEATURE_SSE4_1,
  FEATURE_SSE4_2,
  FEATURE_AVX,
  FEATURE_AVX2,
  FEATURE_SSE4_A,
  FEATURE_FMA4,
  FEATURE_XOP,
  FEATURE_FMA,
  FEATURE_AVX512F,
  FEATURE_BMI,
  FEATURE_BMI2,
  FEATURE_AES,
  FEATURE_PCLMUL,
  FEATURE_AVX512VL,
  FEATURE_AVX512BW,
  FEATURE_AVX512DQ,
  FEATURE_AVX512CD,
  FEATURE_AVX512VBMI = 26,
  FEATURE_AVX512IFMA,
  FEATURE_AVX512VPOPCNTDQ = 30,
  FEATURE_AVX512VBMI2,
  FEATURE_GFNI,
  FEATURE_VPCLMULQDQ,
  FEATURE_AVX512VNNI,
  FEATURE_AVX512BITALG,
  FEATURE_AVX512BF16,
  FEATURE_AVX512VP2INTERSECT,
  FEATURE_3DNOW,
  FEATURE_3DNOWP,
  FEATURE_ADX,
  FEATURE_ABM,
  FEATURE_CLDEMOTE,
  FEATURE_CLFLUSHOPT,
  FEATURE_CLWB,
  FEATURE_CLZERO,
  FEATURE_CMPXCHG16B,
  FEATURE_CMPXCHG8B,
  FEATURE_ENQCMD,
  FEATURE_F16C,
  FEATURE_FSGSBASE,
  FEATURE_FXSAVE,
  FEATURE_HLE,
  FEATURE_IBT,
  FEATURE_LAHF_LM,
  FEATURE_LM,
  FEATURE_LWP,
  FEATURE_LZCNT,
  FEATURE_MOVBE,
  FEATURE_MOVDIR64B,
  FEATURE_MOVDIRI,
  FEATURE_MWAITX,
  FEATURE_OSXSAVE,
  FEATURE_PCONFIG,
  FEATURE_PKU,
  FEATURE_PRFCHW = 66,
  FEATURE_PTWRITE,
  FEATURE_RDPID,
  FEATURE_RDRND,
  FEATURE_RDSEED,
  FEATURE_RTM,
  FEATURE_SERIALIZE,
  FEATURE_SGX,
  FEATURE_SHA,
  FEATURE_SHSTK,
  FEATURE_TBM,
  FEATURE_TSXLDTRK,
  FEATURE_VAES,
  FEATURE_WAITPKG,
  FEATURE_WBNOINVD,
  FEATURE_XSAVE,
  FEATURE_XSAVEC,
  FEATURE_XSAVEOPT,
  FEATURE_XSAVES,
  FEATURE_AMX_TILE,
  FEATURE_AMX_INT8,
  FEATURE_AMX_BF16,
  FEATURE_UINTR,
  FEATURE_HRESET,
  FEATURE_KL,
  FEATURE_AESKLE,
  FEATURE_WIDEKL,
  FEATURE_AVXVNNI,
  FEATURE_AVX512FP16,
  FEATURE_X86_64_BASELINE,
  FEATURE_X86_64_V2,
  FEATURE_X86_64_V3,
  FEATURE_X86_64_V4,
  FEATURE_AVXIFMA,
  FEATURE_AVXVNNIINT8,
  FEATURE_AVXNECONVERT,
  FEATURE_CMPCCXADD,
  FEATURE_AMX_FP16,
  FEATURE_PREFETCHI,
  FEATURE_RAOINT,
  FEATURE_AMX_COMPLEX,
  FEATURE_AVXVNNIINT16,
  FEATURE_SM3,
  FEATURE_SHA512,
  FEATURE_SM4,
  FEATURE_APX_F,
  FEATURE_USER_MSR,
  FEATURE_AVX10_1 = 114,
  FEATURE_AVX10_2 = 116,
  FEATURE_AMX_AVX512,
  FEATURE_AMX_FP8 = 120,
  FEATURE_MOVRS,
  FEATURE_AMX_MOVRS,
  FEATURE_AVX512BMM,
  FEATURE_AVX10V2AUX,
  FEATURE_ACEV1,
  FEATURE_AVX10V1AUX,
  FEATURE_AVX10_3,
  FEATURE_AVX10BMM,
  FEATURE_ACEV2,
  FEATURE_ACEOPFP16,
  FEATURE_ACEOPFP32,
  FEATURE_ACEOPFP64,
  FEATURE_AVX10VPMLDSABFLYDQ,
  FEATURE_USER_DOITM,
  CPU_FEATURE_MAX
};

/* Size of __cpu_features2 array in libgcc/config/i386/cpuinfo.c.  */
#define SIZE_OF_CPU_FEATURES ((CPU_FEATURE_MAX - 1) / 32)

/* These are the values for vendor types, cpu types and subtypes.  Cpu
   types and subtypes should be subtracted by the corresponding start
   value.  */

#define M_CPU_TYPE_START (BUILTIN_VENDOR_MAX)
#define M_CPU_SUBTYPE_START \
  (M_CPU_TYPE_START + int (BUILTIN_CPU_TYPE_MAX))
#define M_VENDOR(a) (a)
#define M_CPU_TYPE(a) (M_CPU_TYPE_START + int (a))
#define M_CPU_SUBTYPE(a) (M_CPU_SUBTYPE_START + a)

#ifdef __cplusplus
/* Extract processor VENDOR, TYPE and SUBTYPE from MODEL.  */

static inline void
ix86_decode_cpu_info (int model, processor_vendor &vendor,
		      processor_types &type,
		      processor_subtypes &subtype)
{
  if (model > M_CPU_SUBTYPE_START)
    {
      subtype = (processor_subtypes) (model - M_CPU_SUBTYPE_START);
      if (subtype <= INTEL_COREI7_SANDYBRIDGE
	  || (subtype >= INTEL_COREI7_IVYBRIDGE
	      && subtype <= INTEL_COREI7_ICELAKE_SERVER)
	  || (subtype >= INTEL_COREI7_CASCADELAKE
	      && subtype <= INTEL_COREI7_ALDERLAKE)
	  || subtype == INTEL_COREI7_ROCKETLAKE
	  || (subtype >= INTEL_COREI7_GRANITERAPIDS
	      && subtype <= INTEL_COREI7_PANTHERLAKE)
	  || subtype == INTEL_COREI7_DIAMONDRAPIDS
	  || subtype == INTEL_COREI7_NOVALAKE
	  || subtype == INTEL_COREI7_CORALRAPIDS)
	{
	  vendor = VENDOR_INTEL;
	  type = INTEL_COREI7;
	}
      else if (subtype >= AMDFAM10H_BARCELONA
	       && subtype <= AMDFAM10H_ISTANBUL)
	{
	  vendor = VENDOR_AMD;
	  type = AMDFAM10H;
	}
      else if (subtype >= AMDFAM15H_BDVER1
	       && subtype <= AMDFAM15H_BDVER4)
	{
	  vendor = VENDOR_AMD;
	  type = AMDFAM15H;
	}
      else if (subtype == AMDFAM17H_ZNVER1
	       || subtype == AMDFAM17H_ZNVER2)
	{
	  vendor = VENDOR_AMD;
	  type = AMDFAM17H;
	}
      else if (subtype == AMDFAM19H_ZNVER3
	       || subtype == AMDFAM19H_ZNVER4)
	{
	  vendor = VENDOR_AMD;
	  type = AMDFAM19H;
	}
      else if (subtype == AMDFAM1AH_ZNVER5
	       || subtype == AMDFAM1AH_ZNVER6)
	{
	  vendor = VENDOR_AMD;
	  type = AMDFAM1AH;
	}
      else if (subtype == ZHAOXIN_FAM7H_LUJIAZUI
	       || subtype == ZHAOXIN_FAM7H_YONGFENG
	       || subtype == ZHAOXIN_FAM7H_SHIJIDADAO)
	{
	  vendor = VENDOR_ZHAOXIN;
	  type = ZHAOXIN_FAM7H;
	}
      else if (subtype >= HYGONFAM18H_C86_4G_M4
	       && subtype <= HYGONFAM18H_C86_4G_M8)
	{
	  vendor = VENDOR_HYGON;
	  type = HYGONFAM18H;
	}
      else
	{
	  /* Set VENDOR to VENDOR_OTHER and TYPE to CPU_TYPE_MAX for
	     unsupported SUBTYPE.  */
	  vendor = VENDOR_OTHER;
	  type = CPU_TYPE_MAX;
	}
    }
  else if (model > M_CPU_TYPE_START)
    {
      type = (processor_types) (model - M_CPU_TYPE_START);
      if ((type >= INTEL_BONNELL && type <= INTEL_COREI7)
	  || type == INTEL_SILVERMONT
	  || (type >= INTEL_GOLDMONT && type <= INTEL_TREMONT)
	  || (type >= INTEL_SIERRAFOREST
	      && type <= INTEL_CLEARWATERFOREST))
	{
	  vendor = VENDOR_INTEL;
	  subtype = CPU_SUBTYPE_MAX;
	}
      else if (type == AMDFAM10H
	       || type == AMDFAM15H
	       || (type >= AMD_BTVER1 && type <= AMDFAM17H)
	       || type == AMDFAM19H
	       || type == AMDFAM1AH)
	{
	  vendor = VENDOR_AMD;
	  subtype = CPU_SUBTYPE_MAX;
	}
      else if (type == ZHAOXIN_FAM7H)
	{
	  vendor = VENDOR_ZHAOXIN;
	  subtype = CPU_SUBTYPE_MAX;
	}
      else if (type == HYGONFAM18H)
	{
	  vendor = VENDOR_HYGON;
	  subtype = CPU_SUBTYPE_MAX;
	}
      else
	{
	  /* Set VENDOR to VENDOR_OTHER and SUBTYPE to CPU_SUBTYPE_MAX
	     for unsupported TYPE.  */
	  vendor = VENDOR_OTHER;
	  subtype = CPU_SUBTYPE_MAX;
	}
    }
  else
    {
      vendor = (processor_vendor) model;
      /* Set TYPE to CPU_TYPE_MAX and SUBTYPE to CPU_SUBTYPE_MAX for
	 unknown TYPE and SUBTYPE.  */
      type = CPU_TYPE_MAX;
      subtype = CPU_SUBTYPE_MAX;
    }
}
#endif
