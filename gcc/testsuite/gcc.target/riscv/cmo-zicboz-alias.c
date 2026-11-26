/* { dg-do compile } */
/* { dg-options "-O2 -ffat-lto-objects -march=rv32i_zic64b_zicboz -mabi=ilp32" { target rv32 } } */
/* { dg-options "-O2 -ffat-lto-objects -march=rv64i_zic64b_zicboz -mabi=lp64" { target rv64 } } */

/*
** clear_block:
**	...
**	lbu	[^\n]+
**	...
**	cbo\.zero	[^\n]+
**	...
**	lbu	[^\n]+
**	...
*/
__attribute__ ((noipa)) int
clear_block (unsigned char *p)
{
  int before = p[31];
  __builtin_riscv_zicboz_cbo_zero (p + 7);
  return before - p[31];
}

/* { dg-final { check-function-bodies "**" "" } } */
