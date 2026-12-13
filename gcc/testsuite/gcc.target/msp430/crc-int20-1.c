/* PR tree-optimization/129388 */
/* { dg-do compile } */
/* { dg-skip-if "" { *-*-* } { "-mcpu=msp430" "-mcpu=430" "-msmall" } { "" } } */
/* { dg-options "-mlarge -O2 -fgimple -fdump-rtl-expand-details" } */

typedef unsigned __int20 u20;

u20 __GIMPLE (ssa)
fwd (u20 crc, unsigned char d)
{
  u20 _1;

 __BB(2):
  _1 = .CRC (crc_2(D), d_3(D), _Literal (u20) 0x8001B);
  return _1;
}

u20 __GIMPLE (ssa)
rev (u20 crc, unsigned char d)
{
  u20 _1;

 __BB(2):
  _1 = .CRC_REV (crc_2(D), d_3(D), _Literal (u20) 0xD8001);
  return _1;
}

/* { dg-final { scan-rtl-dump-times "crc_20_polynomial" 2 "expand" } } */
