/* { dg-do run { target { rv32 && riscv_zvbc_ok } } } */
/* { dg-options "-O2 -march=rv32gcv_zvbc -mabi=ilp32d -save-temps" } */

int
main (void)
{
  volatile unsigned char data = 1;

  if (__builtin_crc16_data8 (0, data, 0x1021) != 0x1021)
    __builtin_abort ();
  if (__builtin_rev_crc16_data8 (0, data << 7, 0x1021) != 0x8408)
    __builtin_abort ();
  return 0;
}

/* The forward CRC uses two low products and the reversed CRC uses one.  */
/* { dg-final { scan-assembler-times {vclmul\.vx} 3 } } */
