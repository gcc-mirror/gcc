void *
test_1 (void *p)
{
  __builtin_free (p); /* { dg-message "freed here" } */
  return p; /* { dg-warning "return of freed pointer 'p' \\\[CWE-416\\\] \\\[-Wanalyzer-use-after-free\\\]" } */
}

void *
test_2 (void)
{
  void *p = __builtin_malloc (1024); /* { dg-message "allocated here" } */
  __builtin_free (p); /* { dg-message "freed here" } */
  return p; /* { dg-warning "return of freed pointer" } */
}
