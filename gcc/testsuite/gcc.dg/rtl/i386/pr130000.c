/* PR target/130000 */
/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && ia32 } } } */
/* { dg-options "-O2 -mno-sse -masm=att" } */

/* *p -= 9ULL << 32 for a volatile *p in %eax, without and with a signed
   overflow result.  From C, the subtraction becomes an addition.  */

void __RTL (startwith ("ira")) foo (void)
{
(function "foo"
  (insn-chain
    (cnote 1 NOTE_INSN_DELETED)
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 2 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 3 (set (reg:SI <0>) (reg:SI ax)))
      (cinsn 4 (parallel [
	   (set (mem/v:DI (reg:SI <0>) [1 S8 A64])
		(minus:DI (mem/v:DI (reg:SI <0>) [1 S8 A64])
			  (const_int 38654705664)))
	   (clobber (reg:CC flags))]))
      (cinsn 5 (parallel [
	   (set (reg:CCO flags)
		(eq:CCO
		  (minus:TI (sign_extend:TI (mem/v:DI (reg:SI <0>) [1 S8 A64]))
			    (const_int 38654705664))
		  (sign_extend:TI
		    (minus:DI (mem/v:DI (reg:SI <0>) [1 S8 A64])
			      (const_int 38654705664)))))
	   (set (mem/v:DI (reg:SI <0>) [1 S8 A64])
		(minus:DI (mem/v:DI (reg:SI <0>) [1 S8 A64])
			  (const_int 38654705664)))]))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
) ;; function
}

/* The low half is read and written, too.  */
/* { dg-final { scan-assembler-times {\tsubl\t\$0, \(%e[a-z]+\)} 2 } } */
/* { dg-final { scan-assembler-times {\tsbbl\t\$9, 4\(%e[a-z]+\)} 2 } } */
