/* { dg-do run { target { rv64 && riscv_zvbc_ok } } } */
/* { dg-options "-O2 -march=rv64gcv_zvbc -mabi=lp64d" } */

int
main (void)
{
  volatile unsigned char data = 1;

  /* With zero initial CRC, the last input bit selects the polynomial.  */
  if (__builtin_crc8_data8 (0, data, 0x07) != 0x07)
    __builtin_abort ();
  if (__builtin_crc16_data8 (0, data, 0x1021) != 0x1021)
    __builtin_abort ();
  return 0;
}
