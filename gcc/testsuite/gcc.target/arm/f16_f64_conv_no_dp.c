/* { dg-do compile } */
/* { dg-require-effective-target arm_fp16_ok } */
/* { dg-options "-O1 -mfpu=fpv5-sp-d16 -mfloat-abi=hard -mfp16-format=ieee" } */

__fp16 foo (double a)
{
  return a;
}

double bar (__fp16 a)
{
  return a;
}
