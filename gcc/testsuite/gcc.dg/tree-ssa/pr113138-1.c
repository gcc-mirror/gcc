/* Fold x CMP ~x into a sign-bit test:
    x <  ~x, x <= ~x  ->  x <  0     (unsigned: x <  2^(prec-1))
    x >  ~x, x >= ~x  ->  x >= 0     (unsigned: x >= 2^(prec-1))
    x == ~x is impossible, so le/ge give the same result as lt/gt.
    The swapped form ~x CMP x flips the direction.  For unsigned x, GCC
    canonicalizes the sign-bit compare to (signed) x >= 0 / < 0.
    Each function has its own parameter name so each check matches
    exactly one function.  */
/* { dg-do compile } */
/* { dg-options "-O1 -fdump-tree-optimized" } */

_Bool lt_si(int v_lt_si) { return v_lt_si < ~v_lt_si; }
_Bool lt_si_swap(int v_lt_si_swap) { return ~v_lt_si_swap < v_lt_si_swap; }
_Bool lt_si_sep(int v_lt_si_sep) {
  int y = ~v_lt_si_sep;
  return v_lt_si_sep < y;
}
_Bool le_si(int v_le_si) { return v_le_si <= ~v_le_si; }
_Bool le_si_swap(int v_le_si_swap) { return ~v_le_si_swap <= v_le_si_swap; }
_Bool le_si_sep(int v_le_si_sep) {
  int y = ~v_le_si_sep;
  return v_le_si_sep <= y;
}
_Bool gt_si(int v_gt_si) { return v_gt_si > ~v_gt_si; }
_Bool gt_si_swap(int v_gt_si_swap) { return ~v_gt_si_swap > v_gt_si_swap; }
_Bool gt_si_sep(int v_gt_si_sep) {
  int y = ~v_gt_si_sep;
  return v_gt_si_sep > y;
}
_Bool ge_si(int v_ge_si) { return v_ge_si >= ~v_ge_si; }
_Bool ge_si_swap(int v_ge_si_swap) { return ~v_ge_si_swap >= v_ge_si_swap; }
_Bool ge_si_sep(int v_ge_si_sep) {
  int y = ~v_ge_si_sep;
  return v_ge_si_sep >= y;
}
_Bool lt_ui(unsigned v_lt_ui) { return v_lt_ui < ~v_lt_ui; }
_Bool lt_ui_swap(unsigned v_lt_ui_swap) { return ~v_lt_ui_swap < v_lt_ui_swap; }
_Bool lt_ui_sep(unsigned v_lt_ui_sep) {
  unsigned y = ~v_lt_ui_sep;
  return v_lt_ui_sep < y;
}
_Bool le_ui(unsigned v_le_ui) { return v_le_ui <= ~v_le_ui; }
_Bool le_ui_swap(unsigned v_le_ui_swap) {
  return ~v_le_ui_swap <= v_le_ui_swap;
}
_Bool le_ui_sep(unsigned v_le_ui_sep) {
  unsigned y = ~v_le_ui_sep;
  return v_le_ui_sep <= y;
}
_Bool gt_ui(unsigned v_gt_ui) { return v_gt_ui > ~v_gt_ui; }
_Bool gt_ui_swap(unsigned v_gt_ui_swap) { return ~v_gt_ui_swap > v_gt_ui_swap; }
_Bool gt_ui_sep(unsigned v_gt_ui_sep) {
  unsigned y = ~v_gt_ui_sep;
  return v_gt_ui_sep > y;
}
_Bool ge_ui(unsigned v_ge_ui) { return v_ge_ui >= ~v_ge_ui; }
_Bool ge_ui_swap(unsigned v_ge_ui_swap) {
  return ~v_ge_ui_swap >= v_ge_ui_swap;
}
_Bool ge_ui_sep(unsigned v_ge_ui_sep) {
  unsigned y = ~v_ge_ui_sep;
  return v_ge_ui_sep >= y;
}
_Bool lt_sl(long long v_lt_sl) { return v_lt_sl < ~v_lt_sl; }
_Bool lt_sl_swap(long long v_lt_sl_swap) {
  return ~v_lt_sl_swap < v_lt_sl_swap;
}
_Bool lt_sl_sep(long long v_lt_sl_sep) {
  long long y = ~v_lt_sl_sep;
  return v_lt_sl_sep < y;
}
_Bool le_sl(long long v_le_sl) { return v_le_sl <= ~v_le_sl; }
_Bool le_sl_swap(long long v_le_sl_swap) {
  return ~v_le_sl_swap <= v_le_sl_swap;
}
_Bool le_sl_sep(long long v_le_sl_sep) {
  long long y = ~v_le_sl_sep;
  return v_le_sl_sep <= y;
}
_Bool gt_sl(long long v_gt_sl) { return v_gt_sl > ~v_gt_sl; }
_Bool gt_sl_swap(long long v_gt_sl_swap) {
  return ~v_gt_sl_swap > v_gt_sl_swap;
}
_Bool gt_sl_sep(long long v_gt_sl_sep) {
  long long y = ~v_gt_sl_sep;
  return v_gt_sl_sep > y;
}
_Bool ge_sl(long long v_ge_sl) { return v_ge_sl >= ~v_ge_sl; }
_Bool ge_sl_swap(long long v_ge_sl_swap) {
  return ~v_ge_sl_swap >= v_ge_sl_swap;
}
_Bool ge_sl_sep(long long v_ge_sl_sep) {
  long long y = ~v_ge_sl_sep;
  return v_ge_sl_sep >= y;
}
_Bool lt_ul(unsigned long long v_lt_ul) { return v_lt_ul < ~v_lt_ul; }
_Bool lt_ul_swap(unsigned long long v_lt_ul_swap) {
  return ~v_lt_ul_swap < v_lt_ul_swap;
}
_Bool lt_ul_sep(unsigned long long v_lt_ul_sep) {
  unsigned long long y = ~v_lt_ul_sep;
  return v_lt_ul_sep < y;
}
_Bool le_ul(unsigned long long v_le_ul) { return v_le_ul <= ~v_le_ul; }
_Bool le_ul_swap(unsigned long long v_le_ul_swap) {
  return ~v_le_ul_swap <= v_le_ul_swap;
}
_Bool le_ul_sep(unsigned long long v_le_ul_sep) {
  unsigned long long y = ~v_le_ul_sep;
  return v_le_ul_sep <= y;
}
_Bool gt_ul(unsigned long long v_gt_ul) { return v_gt_ul > ~v_gt_ul; }
_Bool gt_ul_swap(unsigned long long v_gt_ul_swap) {
  return ~v_gt_ul_swap > v_gt_ul_swap;
}
_Bool gt_ul_sep(unsigned long long v_gt_ul_sep) {
  unsigned long long y = ~v_gt_ul_sep;
  return v_gt_ul_sep > y;
}
_Bool ge_ul(unsigned long long v_ge_ul) { return v_ge_ul >= ~v_ge_ul; }
_Bool ge_ul_swap(unsigned long long v_ge_ul_swap) {
  return ~v_ge_ul_swap >= v_ge_ul_swap;
}
_Bool ge_ul_sep(unsigned long long v_ge_ul_sep) {
  unsigned long long y = ~v_ge_ul_sep;
  return v_ge_ul_sep >= y;
}

/* No complement may survive, and no comparison may be left between x and ~x. */
/* { dg-final { scan-tree-dump-not "~" "optimized" } } */

/* Each function reduces to exactly the expected sign test.  */
/* { dg-final { scan-tree-dump-times {v_lt_si_\d+\(D\) < 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {v_lt_si_swap_\d+\(D\) >= 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_lt_si_sep_\d+\(D\) < 0;} 1 "optimized" }
 * } */
/* { dg-final { scan-tree-dump-times {v_le_si_\d+\(D\) < 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {v_le_si_swap_\d+\(D\) >= 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_le_si_sep_\d+\(D\) < 0;} 1 "optimized" }
 * } */
/* { dg-final { scan-tree-dump-times {v_gt_si_\d+\(D\) >= 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {v_gt_si_swap_\d+\(D\) < 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_gt_si_sep_\d+\(D\) >= 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_ge_si_\d+\(D\) >= 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {v_ge_si_swap_\d+\(D\) < 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_ge_si_sep_\d+\(D\) >= 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\) v_lt_ui_\d+\(D\);\s+_\d+
 * = (?:v_lt_ui\.\d+_\d+|_\d+) >= 0;} 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\)
 * v_lt_ui_swap_\d+\(D\);\s+_\d+ = (?:v_lt_ui_swap\.\d+_\d+|_\d+) < 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\)
 * v_lt_ui_sep_\d+\(D\);\s+_\d+ = (?:v_lt_ui_sep\.\d+_\d+|_\d+) >= 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\) v_le_ui_\d+\(D\);\s+_\d+
 * = (?:v_le_ui\.\d+_\d+|_\d+) >= 0;} 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\)
 * v_le_ui_swap_\d+\(D\);\s+_\d+ = (?:v_le_ui_swap\.\d+_\d+|_\d+) < 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\)
 * v_le_ui_sep_\d+\(D\);\s+_\d+ = (?:v_le_ui_sep\.\d+_\d+|_\d+) >= 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\) v_gt_ui_\d+\(D\);\s+_\d+
 * = (?:v_gt_ui\.\d+_\d+|_\d+) < 0;} 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\)
 * v_gt_ui_swap_\d+\(D\);\s+_\d+ = (?:v_gt_ui_swap\.\d+_\d+|_\d+) >= 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\)
 * v_gt_ui_sep_\d+\(D\);\s+_\d+ = (?:v_gt_ui_sep\.\d+_\d+|_\d+) < 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\) v_ge_ui_\d+\(D\);\s+_\d+
 * = (?:v_ge_ui\.\d+_\d+|_\d+) < 0;} 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\)
 * v_ge_ui_swap_\d+\(D\);\s+_\d+ = (?:v_ge_ui_swap\.\d+_\d+|_\d+) >= 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed int\)
 * v_ge_ui_sep_\d+\(D\);\s+_\d+ = (?:v_ge_ui_sep\.\d+_\d+|_\d+) < 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {v_lt_sl_\d+\(D\) < 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {v_lt_sl_swap_\d+\(D\) >= 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_lt_sl_sep_\d+\(D\) < 0;} 1 "optimized" }
 * } */
/* { dg-final { scan-tree-dump-times {v_le_sl_\d+\(D\) < 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {v_le_sl_swap_\d+\(D\) >= 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_le_sl_sep_\d+\(D\) < 0;} 1 "optimized" }
 * } */
/* { dg-final { scan-tree-dump-times {v_gt_sl_\d+\(D\) >= 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {v_gt_sl_swap_\d+\(D\) < 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_gt_sl_sep_\d+\(D\) >= 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_ge_sl_\d+\(D\) >= 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {v_ge_sl_swap_\d+\(D\) < 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {v_ge_sl_sep_\d+\(D\) >= 0;} 1 "optimized"
 * } } */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_lt_ul_\d+\(D\);\s+_\d+ = (?:v_lt_ul\.\d+_\d+|_\d+) >= 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_lt_ul_swap_\d+\(D\);\s+_\d+ = (?:v_lt_ul_swap\.\d+_\d+|_\d+) < 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_lt_ul_sep_\d+\(D\);\s+_\d+ = (?:v_lt_ul_sep\.\d+_\d+|_\d+) >= 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_le_ul_\d+\(D\);\s+_\d+ = (?:v_le_ul\.\d+_\d+|_\d+) >= 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_le_ul_swap_\d+\(D\);\s+_\d+ = (?:v_le_ul_swap\.\d+_\d+|_\d+) < 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_le_ul_sep_\d+\(D\);\s+_\d+ = (?:v_le_ul_sep\.\d+_\d+|_\d+) >= 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_gt_ul_\d+\(D\);\s+_\d+ = (?:v_gt_ul\.\d+_\d+|_\d+) < 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_gt_ul_swap_\d+\(D\);\s+_\d+ = (?:v_gt_ul_swap\.\d+_\d+|_\d+) >= 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_gt_ul_sep_\d+\(D\);\s+_\d+ = (?:v_gt_ul_sep\.\d+_\d+|_\d+) < 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_ge_ul_\d+\(D\);\s+_\d+ = (?:v_ge_ul\.\d+_\d+|_\d+) < 0;} 1 "optimized" } }
 */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_ge_ul_swap_\d+\(D\);\s+_\d+ = (?:v_ge_ul_swap\.\d+_\d+|_\d+) >= 0;} 1
 * "optimized" } } */
/* { dg-final { scan-tree-dump-times {= \(signed long(?: long)?\)
 * v_ge_ul_sep_\d+\(D\);\s+_\d+ = (?:v_ge_ul_sep\.\d+_\d+|_\d+) < 0;} 1
 * "optimized" } } */
