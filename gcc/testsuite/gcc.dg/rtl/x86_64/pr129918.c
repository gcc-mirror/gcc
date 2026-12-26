/* PR target/129918 */
/* { dg-do run { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2" } */

/* mov r2,r3; mov r0,r1; dec r0; cmov r0,r2, where r3 is r1 (f) or is loaded
   from an address that uses r1 (g).  The peephole2 that turns it into
   dec r1; mov r0,r3; cmov r0,r1 must not match.  */

unsigned long __RTL (startwith ("peephole2")) __attribute__ ((noipa, sysv_abi))
f (unsigned long i)
{
(function "f"
  (param "i"
    (DECL_RTL (reg/v:DI di [ i ]))
    (DECL_RTL_INCOMING (reg:DI di [ i ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 7 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (set (reg:DI dx) (reg:DI di)))
      (cinsn 11 (set (reg:DI ax) (reg:DI di)))
      (cinsn 12 (parallel [
	(set (reg:CC flags) (compare:CC (reg:DI ax) (const_int 1)))
	(set (reg:DI ax) (minus:DI (reg:DI ax) (const_int 1)))]))
      (cinsn 13 (set (reg:DI ax)
		     (if_then_else:DI (geu (reg:CCC flags) (const_int 0))
				      (reg:DI ax)
				      (reg:DI dx))))
      (cinsn 14 (use (reg/i:DI ax)))
      (cjump_insn 15 (simple_return))
      (edge-to exit)
    ) ;; block 2
    (cbarrier 16)
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:DI ax)))
) ;; function "f"
}

unsigned long __RTL (startwith ("peephole2")) __attribute__ ((noipa, sysv_abi))
g (unsigned long i, unsigned long *p)
{
(function "g"
  (param "i"
    (DECL_RTL (reg/v:DI di [ i ]))
    (DECL_RTL_INCOMING (reg:DI di [ i ])))
  (param "p"
    (DECL_RTL (reg/v:DI si [ p ]))
    (DECL_RTL_INCOMING (reg:DI si [ p ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 7 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (set (reg:DI dx)
		     (mem:DI (plus:DI (mult:DI (reg:DI di) (const_int 8))
				      (reg:DI si)) [0 S8 A64])))
      (cinsn 11 (set (reg:DI ax) (reg:DI di)))
      (cinsn 12 (parallel [
	(set (reg:CC flags) (compare:CC (reg:DI ax) (const_int 1)))
	(set (reg:DI ax) (minus:DI (reg:DI ax) (const_int 1)))]))
      (cinsn 13 (set (reg:DI ax)
		     (if_then_else:DI (geu (reg:CCC flags) (const_int 0))
				      (reg:DI ax)
				      (reg:DI dx))))
      (cinsn 14 (use (reg/i:DI ax)))
      (cjump_insn 15 (simple_return))
      (edge-to exit)
    ) ;; block 2
    (cbarrier 16)
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:DI ax)))
) ;; function "g"
}

int
main (void)
{
  unsigned long a[8] = { 10, 20 };
  if (f (0) != 0 || f (5) != 4)
    __builtin_abort ();
  if (g (0, a + 1) != 20 || g (5, a + 1) != 4)
    __builtin_abort ();
  return 0;
}
