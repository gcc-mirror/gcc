// PR target/129052
// { dg-do compile { target { ! ia32 } } }
// { dg-require-effective-target fpic }
// { dg-require-effective-target tls_native }
// { dg-options "-O2 -fPIC -mtls-dialect=gnu -ffixed-rdx -fno-reorder-blocks-and-partition" }

__thread int t1 = 10;
__thread int t2 = 20;
void may_throw (int);
void add_one (int *, int);

// The landing pad reads the EH selector from %rdx even with -ffixed-rdx,
// and nothing else uses %rdx.  It must be read before the TLS call.

int
foo (int which)
{
  try
    {
      may_throw (which);
    }
  catch (int e)
    {
      add_one (&t1, e);
      add_one (&t2, e * 2);
      return t1 + t2;
    }
  catch (double)
    {
      t1 += 1;
      t2 += 2;
      return t1 + t2;
    }
  return -1;
}

// { dg-final { scan-assembler-not "call\[^\n\]*may_throw\[^\n\]*\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*%\[er\]dx" } }
// { dg-final { scan-assembler "call\[^\n\]*__tls_get_addr" } }
