/* { dg-do compile } */
/* { dg-options "-O2 -march=z10 -dp" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/* Test insn *r<noxa>sbg_<mode>_srl_bitmask.  */

/*
** xor_di:
**	rxsbg	%r3,%r2,51,55,56	.*\*rxsbg_di_srl_bitmask
**	lgr	%r2,%r3	.*
**	br	%r14	.*
*/

/*
** or_di:
**	rosbg	%r3,%r2,51,55,56	.*\*rosbg_di_srl_bitmask
**	lgr	%r2,%r3	.*
**	br	%r14	.*
*/

/*
** xor_si:
**	rxsbg	%r3,%r2,51,55,56	.*\*rxsbg_si_srl_bitmask
**	llgfr	%r2,%r3	.*
**	br	%r14	.*
*/

/*
** or_si:
**	rosbg	%r3,%r2,51,55,56	.*\*rosbg_si_srl_bitmask
**	llgfr	%r2,%r3	.*
**	br	%r14	.*
*/

#define SHIFT 8
#define MASK 0x1f00

#define TEST(NAME, TYPE, OP)			\
  TYPE						\
  NAME (TYPE a, TYPE b)				\
  {						\
    return b OP ((a >> SHIFT) & MASK);		\
  }

TEST (xor_di, unsigned long, ^)
TEST (or_di, unsigned long, |)
TEST (xor_si, unsigned int, ^)
TEST (or_si, unsigned int, |)
