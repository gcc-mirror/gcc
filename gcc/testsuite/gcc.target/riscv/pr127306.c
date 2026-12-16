/* { dg-do run { target riscv_zbb_zbs_ok } } */

typedef unsigned short uint16_t;

__attribute__((noinline, target("arch=+zbb,+zbs"))) unsigned
scan(uint16_t mask)
{
    unsigned result = 0, dword = mask, bit = 0;

    while (dword) {
        result |= 1u << bit;
	dword &= dword - 1;
	bit = __builtin_ffs(dword) - 1;
    }

    return result;
}

int
main(void)
{
    const unsigned expected = 0xffff;
    const unsigned actual = scan(expected);

    if (actual != expected)
      __builtin_abort ();
    __builtin_exit (0);
}
