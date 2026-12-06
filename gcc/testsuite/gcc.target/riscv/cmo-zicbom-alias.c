/* { dg-do compile } */
/* { dg-options "-O2 -ffat-lto-objects -march=rv32i_zicbom -mabi=ilp32" { target rv32 } } */
/* { dg-options "-O2 -ffat-lto-objects -march=rv64i_zicbom -mabi=lp64" { target rv64 } } */

/*
** clean_store:
**	...
**	sw	[^\n]+
**	...
**	cbo\.clean	[^\n]+
**	...
**	sw	[^\n]+
**	...
*/
__attribute__ ((noipa)) void
clean_store (int *p)
{
  *p = 1;
  __builtin_riscv_zicbom_cbo_clean (p);
  *p = 2;
}

/*
** flush_store:
**	...
**	sw	[^\n]+
**	...
**	cbo\.flush	[^\n]+
**	...
**	sw	[^\n]+
**	...
*/
__attribute__ ((noipa)) void
flush_store (int *p)
{
  *p = 1;
  __builtin_riscv_zicbom_cbo_flush (p);
  *p = 2;
}

/*
** flush_block:
**	...
**	lbu	[^\n]+
**	...
**	cbo\.flush	[^\n]+
**	...
**	lbu	[^\n]+
**	...
*/
__attribute__ ((noipa)) int
flush_block (unsigned char *p)
{
  int before = p[31];
  __builtin_riscv_zicbom_cbo_flush (p + 7);
  return before - p[31];
}

/*
** inval_block:
**	...
**	lbu	[^\n]+
**	...
**	cbo\.inval	[^\n]+
**	...
**	lbu	[^\n]+
**	...
*/
__attribute__ ((noipa)) int
inval_block (unsigned char *p)
{
  int before = p[31];
  __builtin_riscv_zicbom_cbo_inval (p + 7);
  return before - p[31];
}

/*
** inval_load:
**	...
**	sw	[^\n]+
**	...
**	cbo\.inval	[^\n]+
**	...
**	lw	[^\n]+
**	...
*/
__attribute__ ((noipa)) int
inval_load (int *p)
{
  *p = 1;
  __builtin_riscv_zicbom_cbo_inval (p);
  return *p;
}

/* { dg-final { check-function-bodies "**" "" } } */
