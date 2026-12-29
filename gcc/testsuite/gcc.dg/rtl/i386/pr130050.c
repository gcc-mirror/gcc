/* PR target/130050 */
/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && ia32 } } } */
/* { dg-options "-O2 -fstrict-aliasing -mno-sse -masm=att" } */

/* p[0] and p[1] -= 9ULL << 32, p[2] and p[3] += 9ULL << 32, all but the first
   one with overflow result.  From C, the first one becomes an addition and the
   others do not use memory.  The RTL reader makes I an int, so the store
   changes the alias set.  */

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
	   (set (mem:DI (reg:SI <0>) [0  S8 A64])
		(minus:DI (mem:DI (reg:SI <0>) [0 i+0 S8 A64])
			  (const_int 38654705664)))
	   (clobber (reg:CC flags))]))
      (cinsn 5 (parallel [
	   (set (reg:CCO flags)
		(eq:CCO
		  (minus:TI (sign_extend:TI
			      (mem:DI (plus:SI (reg:SI <0>) (const_int 8))
			       [0 i+0 S8 A64]))
			    (const_int 38654705664))
		  (sign_extend:TI
		    (minus:DI (mem:DI (plus:SI (reg:SI <0>) (const_int 8))
			       [0 i+0 S8 A64])
			      (const_int 38654705664)))))
	   (set (mem:DI (plus:SI (reg:SI <0>) (const_int 8)) [0  S8 A64])
		(minus:DI (mem:DI (plus:SI (reg:SI <0>) (const_int 8))
			   [0 i+0 S8 A64])
			  (const_int 38654705664)))]))
      (cinsn 6 (parallel [
	   (set (reg:CCO flags)
		(eq:CCO
		  (plus:TI (sign_extend:TI
			     (mem:DI (plus:SI (reg:SI <0>) (const_int 16))
			      [0 i+0 S8 A64]))
			   (const_int 38654705664))
		  (sign_extend:TI
		    (plus:DI (mem:DI (plus:SI (reg:SI <0>) (const_int 16))
			      [0 i+0 S8 A64])
			     (const_int 38654705664)))))
	   (set (mem:DI (plus:SI (reg:SI <0>) (const_int 16)) [0  S8 A64])
		(plus:DI (mem:DI (plus:SI (reg:SI <0>) (const_int 16))
			  [0 i+0 S8 A64])
			 (const_int 38654705664)))]))
      (cinsn 7 (parallel [
	   (set (reg:CCC flags)
		(compare:CCC
		  (plus:DI (mem:DI (plus:SI (reg:SI <0>) (const_int 24))
			    [0 i+0 S8 A64])
			   (const_int 38654705664))
		  (mem:DI (plus:SI (reg:SI <0>) (const_int 24))
		   [0 i+0 S8 A64])))
	   (set (mem:DI (plus:SI (reg:SI <0>) (const_int 24)) [0  S8 A64])
		(plus:DI (mem:DI (plus:SI (reg:SI <0>) (const_int 24))
			  [0 i+0 S8 A64])
			 (const_int 38654705664)))]))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
) ;; function
}

/* The low half is stored, too.  */
/* { dg-final { scan-assembler-times {\tsubl\t\$0, 8?\(%e[a-z]+\)} 2 } } */
/* { dg-final { scan-assembler-times {\taddl\t\$0, (?:16|24)\(%e[a-z]+\)} 2 } } */
