/* { dg-do compile } */
/* { dg-options "-march=armv8.2-a+sve -msve-vector-bits=256" } */

/* The ABI of a function type can be queried while a class in its argument
   or return types is being defined.  The fields of such a class have no
   offsets yet and the class is not a Pure Scalable Type.  */

#include <arm_sve.h>

typedef svint32_t vec __attribute__((arm_sve_vector_bits (256)));
#define VPCS __attribute__((aarch64_vector_pcs))

struct arg
{
  vec a;
  VPCS void f1 (::arg);
  VPCS void f2 (const arg);
  VPCS void (*f3) (int, ::arg);
  int b;
};

struct ret
{
  vec a;
  VPCS ret f1 ();
  VPCS ret (*f2) ();
  int b;
};

template <typename T>
struct wrap
{
  VPCS static void f1 (T);
  VPCS static T f2 ();
};

struct tmpl
{
  vec a;
  wrap<tmpl> w;
  int b;
};

struct outer
{
  vec a;
  struct inner
  {
    vec c;
    VPCS void f1 (::outer);
    VPCS outer f2 ();
  } n;
  int b;
};
