// { dg-do compile }
// { dg-options "-O2 -march=z13" }

typedef unsigned char v16qi __attribute__ ((vector_size (16)));

void
unused (v16qi a, v16qi b, v16qi c)
{
  try
    {
      __builtin_s390_vperm (a, b, c);
    }
  catch (...)
    {
    }
}

v16qi
used (v16qi a, v16qi b, v16qi c)
{
  try
    {
      return __builtin_s390_vperm (a, b, c);
    }
  catch (...)
    {
      return a;
    }
}
