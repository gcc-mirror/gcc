
static void *__attribute__((noipa))
hide (void *p)
{
  return p;
}
  
void
test_free_of_string_literal (void)
{
  __builtin_free (hide ("foo")); /* { dg-warning "-Wanalyzer-free-of-non-heap" } */
}

void
test_free_of_alloca (void)
{
  void *p = __builtin_alloca (10); /* { dg-message "region created on stack here" } */
  __builtin_free (hide (p)); /* { dg-warning "-Wanalyzer-free-of-non-heap" } */
}

void
test_free_of_function (void)
{
  __builtin_free (hide (hide)); /* { dg-warning "-Wanalyzer-free-of-non-heap" } */
}

void
test_free_of_label (void)
{
 my_label:
  __builtin_free (hide (&&my_label)); /* { dg-warning "-Wanalyzer-free-of-non-heap" } */
}

char global_buffer[100]; /* { dg-message "region created here" } */

void
test_free_of_global (void)
{
  __builtin_free (hide (global_buffer)); /* { dg-warning "-Wanalyzer-free-of-non-heap" } */
}

void
test_free_of_local (void)
{
  int i;
  __builtin_free (hide (&i)); /* { dg-warning "-Wanalyzer-free-of-non-heap" } */
}
