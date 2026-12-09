/* { dg-do compile { target arm_eabi_eh } } */
/* PR target/129436 */

struct guard
{
  ~guard();
};

extern void may_throw();

template<typename T>
void test()
{
  guard g;
  may_throw();
}

template void test<int>();
/* { dg-final { scan-assembler "\\.handlerdata" } } */
/* { dg-final { scan-assembler-not "\\.gcc_except_table" } } */
