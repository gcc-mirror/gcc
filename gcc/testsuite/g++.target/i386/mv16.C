// Test that dispatching can choose the right multiversion
// for Intel CPUs with the same internal GCC processor id
// but slighly different sets of x86 extensions.

// { dg-do run }
// { dg-require-ifunc "" }
// { dg-options "-O2" }

#include <assert.h>

int __attribute__ ((target("default")))
foo ()
{
  return 0;
}

int __attribute__ ((target("arch=nehalem")))
foo ()
{
  return 4;
}

int __attribute__ ((target("arch=westmere")))
foo ()
{
  return 5;
}

int __attribute__ ((target("arch=sandybridge")))
foo ()
{
  return 8;
}

int __attribute__ ((target("arch=ivybridge")))
foo ()
{
  return 9;
}

int __attribute__ ((target("arch=haswell")))
foo ()
{
  return 12;
}

int __attribute__ ((target("arch=broadwell"))) foo () {
  return 13;
}

int __attribute__ ((target("arch=skylake"))) foo () {
  return 14;
}

int __attribute__ ((target("arch=skylake-avx512"))) foo () {
  return 15;
}

int __attribute__ ((target("arch=cannonlake"))) foo () {
  return 16;
}

int __attribute__ ((target("arch=icelake-client"))) foo () {
  return 17;
}

int __attribute__ ((target("arch=icelake-server"))) foo () {
  return 18;
}

int __attribute__ ((target("arch=cascadelake"))) foo () {
  return 19;
}

int __attribute__ ((target("arch=tigerlake"))) foo () {
  return 20;
}

int __attribute__ ((target("arch=cooperlake"))) foo () {
  return 21;
}

int __attribute__ ((target("arch=sapphirerapids"))) foo () {
  return 22;
}

int __attribute__ ((target("arch=alderlake"))) foo () {
  return 23;
}

int __attribute__ ((target("arch=rocketlake"))) foo () {
  return 24;
}

int __attribute__ ((target("arch=sierraforest"))) foo () {
  return 25;
}

int __attribute__ ((target("arch=graniterapids"))) foo () {
  return 26;
}

int __attribute__ ((target("arch=grandridge"))) foo () {
  return 27;
}

int __attribute__ ((target("arch=graniterapids-d"))) foo () {
  return 28;
}

int __attribute__ ((target("arch=arrowlake"))) foo () {
  return 29;
}

int __attribute__ ((target("arch=arrowlake-s"))) foo () {
  return 30;
}

int __attribute__ ((target("arch=clearwaterforest"))) foo () {
  return 31;
}

int __attribute__ ((target("arch=pantherlake"))) foo () {
  return 32;
}

int __attribute__ ((target("arch=diamondrapids"))) foo () {
  return 33;
}

int __attribute__ ((target("arch=novalake"))) foo () {
  return 34;
}

int __attribute__ ((target("arch=coralrapids"))) foo () {
  return 35;
}

int main ()
{
  int val = foo ();

  if (__builtin_cpu_is ("nehalem"))
    assert (val == 4);
  else if (__builtin_cpu_is ("westmere"))
    assert (val == 5);
  else if (__builtin_cpu_is ("sandybridge"))
    assert (val == 8);
  else if (__builtin_cpu_is ("ivybridge"))
    assert (val == 9);
  else if (__builtin_cpu_is ("haswell"))
    assert (val == 12);
  else if (__builtin_cpu_is ("broadwell"))
    assert (val == 13);
  else if (__builtin_cpu_is ("skylake"))
    assert (val == 14);
  else if (__builtin_cpu_is ("skylake-avx512"))
    assert (val == 15);
  else if (__builtin_cpu_is ("cannonlake"))
    assert (val == 16);
  else if (__builtin_cpu_is ("icelake-client"))
    assert (val == 17);
  else if (__builtin_cpu_is ("icelake-server"))
    assert (val == 18);
  else if (__builtin_cpu_is ("cascadelake"))
    assert (val == 19);
  else if (__builtin_cpu_is ("tigerlake"))
    assert (val == 20);
  else if (__builtin_cpu_is ("cooperlake"))
    assert (val == 21);
  else if (__builtin_cpu_is ("sapphirerapids"))
    assert (val == 22);
  else if (__builtin_cpu_is ("alderlake"))
    assert (val == 23);
  else if (__builtin_cpu_is ("rocketlake"))
    assert (val == 24);
  else if (__builtin_cpu_is ("sierraforest"))
    assert (val == 25);
  else if (__builtin_cpu_is ("graniterapids"))
    assert (val == 26);
  else if (__builtin_cpu_is ("grandridge"))
    assert (val == 27);
  else if (__builtin_cpu_is ("graniterapids-d"))
    assert (val == 28);
  else if (__builtin_cpu_is ("arrowlake"))
    assert (val == 29);
  else if (__builtin_cpu_is ("arrowlake-s"))
    assert (val == 30);
  else if (__builtin_cpu_is ("clearwaterforest"))
    assert (val == 31);
  else if (__builtin_cpu_is ("pantherlake"))
    assert (val == 32);
  else if (__builtin_cpu_is ("diamondrapids"))
    assert (val == 33);
  else if (__builtin_cpu_is ("novalake"))
    assert (val == 34);
  else if (__builtin_cpu_is ("coralrapids"))
    assert (val == 35);
  else
    assert (val == 0);

  return 0;
}
