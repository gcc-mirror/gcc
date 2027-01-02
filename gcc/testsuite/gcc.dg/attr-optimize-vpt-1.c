/* { dg-do compile } */
/* { dg-options "-O2" } */

__attribute__((optimize("vpt")))
void
f (void)
{
}

#pragma GCC push_options
#pragma GCC optimize("vpt")
void
g (void)
{
}
#pragma GCC pop_options
