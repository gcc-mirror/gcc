/* Verify that we detect an overflow of a VLA whose size is a signed int,
   where the capacity has type "sizetype" and the access size has type
   "size_t".  */

typedef __SIZE_TYPE__ size_t;
extern void *memset (void *, int, size_t);

void test_signed_size (int n)
{
  char buf[n];
  memset (buf, 0, n + 10); /* { dg-warning "stack-based buffer overflow" } */
}
