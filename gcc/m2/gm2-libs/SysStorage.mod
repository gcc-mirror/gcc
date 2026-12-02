(* SysStorage.mod provides dynamic allocation for the system components.

Copyright (C) 2001-2026 Free Software Foundation, Inc.
Contributed by Gaius Mulley <gaius.mulley@southwales.ac.uk>.

This file is part of GNU Modula-2.

GNU Modula-2 is free software; you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation; either version 3, or (at your option)
any later version.

GNU Modula-2 is distributed in the hope that it will be useful, but
WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
General Public License for more details.

Under Section 7 of GPL version 3, you are granted additional
permissions described in the GCC Runtime Library Exception, version
3.1, as published by the Free Software Foundation.

You should have received a copy of the GNU General Public License and
a copy of the GCC Runtime Library Exception along with this program;
see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see
<http://www.gnu.org/licenses/>.  *)

IMPLEMENTATION MODULE SysStorage ;

FROM libc IMPORT malloc, free, realloc, memset, getenv, printf ;
FROM Debug IMPORT Halt ;
FROM SYSTEM IMPORT ADR ;

IMPORT M2Diagnostic ;


CONST
   enableDeallocation =  TRUE ;
   enableZero         =  TRUE ;
   enableTrace        =  FALSE ;

VAR
   callno: CARDINAL ;
   zero,
   trace : BOOLEAN ;


(*
   ALLOCATE - attempt to allocate memory from the heap.
              NIL is returned in addr if ALLOCATE fails.
*)

PROCEDURE ALLOCATE (VAR addr: ADDRESS; size: CARDINAL) ;
BEGIN
   addr := malloc (size) ;
   IF addr # NIL
   THEN
      IF enableTrace AND trace
      THEN
         printf ("<DEBUG-CALL> %d SysStorage.ALLOCATE (%p, %u bytes)\n",
                 callno, addr, size) ;
         printf ("<MEM-ALLOC> %p %u\n", addr, size);
         INC (callno)
      END ;
      M2Diagnostic.TotalHeapIncr (size)
   END
END ALLOCATE ;


(*
   DEALLOCATE - return size bytes to the heap.
                The variable addr is set to NIL.
*)

PROCEDURE DEALLOCATE (VAR addr: ADDRESS; size: CARDINAL);
BEGIN
   IF enableTrace AND trace
   THEN
      printf ("<DEBUG-CALL> %d SysStorage.DEALLOCATE (%p, %u bytes)\n",
              callno, addr, size) ;
      INC (callno)
   END ;
   IF enableZero AND zero
   THEN
      IF enableTrace AND trace
      THEN
         printf ("  memset (%p, 0, %u bytes)\n", addr, size)
      END ;
      IF memset (addr, 0, size) # addr
      THEN
      END
   END ;
   IF enableDeallocation
   THEN
      IF enableTrace AND trace
      THEN
         printf ("  free (%p)   %u bytes\n", addr, size) ;
         printf ("<MEM-FREE> %p %u\n", addr, size);
      END ;
      free (addr)
   END ;
   M2Diagnostic.TotalHeapDecr (size) ;
   addr := NIL
END DEALLOCATE ;


(*
   REALLOCATE - attempts to reallocate storage. The address
                addr should either be NIL in which case ALLOCATE
                is called, or alternatively it should have already
                been initialized by ALLOCATE. The allocated storage
                is resized accordingly.
                Note that this procedure does not adjust the
                M2Diagnostic.TotalHeap it is expected that the caller
                must track the reallocation differences and call
                M2Diagnostic.TotalHeapIncr or M2Diagnostic.TotalHeapDecr
                as appropriate.
                If reallocate fails then addr is set to NIL
                and the original data block is not deallocated.
                It is expected that the caller will keep a copy of addr
                and tidy up as appropriate.
*)

PROCEDURE REALLOCATE (VAR addr: ADDRESS; size: CARDINAL) ;
BEGIN
   IF enableTrace AND trace
   THEN
      printf ("<DEBUG-CALL> %d SysStorage.REALLOCATE (%p, %u bytes)\n",
              callno, addr, size) ;
      INC (callno)
   END ;
   IF addr = NIL
   THEN
      ALLOCATE (addr, size)
   ELSE
      IF enableTrace AND trace
      THEN
         printf ("  realloc (%p, %u bytes)  ->  ", addr, size) ;
         printf ("<MEM-FREE> %p %u\n", addr, size)
      END ;
      addr := realloc (addr, size) ;
      IF enableTrace AND trace
      THEN
         IF addr = NIL
         THEN
            printf ("<MEM-ALLOC> failed and returned NIL\n")
         ELSE
            printf ("<MEM-ALLOC> %p %u\n", addr, size) ;
            printf ("  %p  %u bytes\n", addr, size)
         END
      END
   END
END REALLOCATE ;


(*
   Available - returns TRUE if size bytes can be allocated.
*)

PROCEDURE Available (size: CARDINAL) : BOOLEAN;
VAR
   addr: ADDRESS ;
BEGIN
   IF enableTrace AND trace
   THEN
      printf ("<DEBUG-CALL> %d SysStorage.Available (%u bytes)\n",
              callno, size) ;
      INC (callno)
   END ;
   addr := malloc (size) ;
   IF addr = NIL
   THEN
      IF enableTrace AND trace
      THEN
         printf ("   no\n")
      END ;
      RETURN FALSE
   ELSE
      IF enableTrace AND trace
      THEN
         printf ("   yes\n")
      END ;
      free (addr) ;
      RETURN TRUE
   END
END Available ;


(*
   Init - initializes the heap.  This does nothing on a GNU/Linux system.
          But it remains here since it might be used in an embedded system.
*)

PROCEDURE Init ;
END Init ;


BEGIN
   callno := 0 ;
   IF enableTrace
   THEN
      trace := getenv (ADR ("M2DEBUG_SYSSTORAGE_trace")) # NIL
   ELSE
      trace := FALSE
   END ;
   IF enableZero
   THEN
      zero := getenv (ADR ("M2DEBUG_SYSSTORAGE_zero")) # NIL
   ELSE
      zero := FALSE
   END
END SysStorage.
