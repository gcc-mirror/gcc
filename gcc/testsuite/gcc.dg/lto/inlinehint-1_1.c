__attribute__((noinline))
void
work (int x)
{
  asm volatile ("" : "+r"(x));
}

void
cond_niter_loop (int cond, int n)
{
  if (cond)
    {
      for (int i = 0; i < n; i++)
	work (i);
    }
}

void
cond_stride_loop (int cond, int s, void **p)
{
  if (cond)
    {
      for (int i = 0; i < 10000; i += s)
	p[i] = 0;
    }
}
