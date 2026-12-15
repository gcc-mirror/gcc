/* -mfixed-waves-per-cu and -mmin-waves-per-cu are mutually exclusive.  */

/* { dg-do compile } */
/* { dg-options "-mfixed-waves-per-cu=16 -mmin-waves-per-cu=16" } */
/* { dg-error "'-mmin-waves-per-cu=' and '-mfixed-waves-per-cu=' cannot be used together" "" { target *-*-* } 0 } */

int
main ()
{
  return 0;
}
