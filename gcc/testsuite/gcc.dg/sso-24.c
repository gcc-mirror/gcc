/* PR middle-end/127925 */

/* { dg-do run } */

struct __attribute__((scalar_storage_order("big-endian"))) S
{
  unsigned int x;
};

static const struct S s = { 0x11223344u };

int main (void)
{
  if (__builtin_memcmp(&s, "\x11\x22\x33\x44", 4) != 0)
    __builtin_abort ();
  return 0;
}
