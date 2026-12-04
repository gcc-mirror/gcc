/* PR middle-end/129249 */

/* { dg-do run } */

#if __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
struct __attribute__((scalar_storage_order("big-endian"))) S
{
  unsigned a : 3;
  unsigned b : 3;
};
#else
struct __attribute__((scalar_storage_order("little-endian"))) S
{
  unsigned a : 3;
  unsigned b : 3;
};
#endif

int main(void)
{
  struct S s = { 7, 7 };
  __builtin_clear_padding (&s);
  if (s.a != 7 || s.b != 7)
    __builtin_abort ();
  return 0;
}
