(* LongSysStorage.mod provides dynamic allocation for the system components.

Copyright (C) 2026-2027 Free Software Foundation, Inc.
Contributed by Gaius Mulley <gaiusmod2@gmail.com>.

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

IMPLEMENTATION MODULE LongSysStorage ;

FROM libc IMPORT malloc, free, realloc, memset, getenv, printf ;
FROM Debug IMPORT Halt ;
FROM SYSTEM IMPORT ADR, SIZE, CSIZE_T ;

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

PROCEDURE ALLOCATE (VAR addr: ADDRESS; size: LONGCARD) ;
VAR
   csize: CSIZE_T ;
BEGIN
   csize := VAL (CSIZE_T, size) ;
   IF VAL (LONGCARD, csize) = size
   THEN
      addr := malloc (csize) ;
      IF enableTrace AND trace
      THEN
         printf ("<DEBUG-CALL> %d LongSysStorage.ALLOCATE (%p, %llu bytes)\n", callno, addr, size)
      END ;
      IF addr # NIL
      THEN
         IF enableTrace AND trace
         THEN
            printf ("<MEM-ALLOC> %p %llu\n", addr, size);
            INC (callno)
         END ;
         M2Diagnostic.TotalHeapIncrLong (size)
      END
   ELSE
      IF enableTrace AND trace
      THEN
         printf ("<MEM-ALLOC> blocked as size exceeds CSIZE_T used in malloc\n");
      END ;
      (* Return NIL otherwise size will be truncated silently.  *)
      addr := NIL
   END
END ALLOCATE ;


(*
   DEALLOCATE - return size bytes to the heap.
                The variable addr is set to NIL.
*)

PROCEDURE DEALLOCATE (VAR addr: ADDRESS; size: LONGCARD) ;
VAR
   csize: CSIZE_T ;
BEGIN
   IF enableTrace AND trace
   THEN
      printf ("<DEBUG-CALL> %d LongSysStorage.DEALLOCATE (%p, %llu bytes)\n", callno, addr, size) ;
      INC (callno)
   END ;
   csize := VAL (CSIZE_T, size) ;
   IF VAL (LONGCARD, csize) = size
   THEN
      IF enableZero AND zero
      THEN
         IF enableTrace AND trace
         THEN
            printf ("  memset (%p, 0, %llu bytes)\n", addr, size)
         END ;
         IF memset (addr, 0, csize) # addr
         THEN
         END
      END ;
      IF enableDeallocation
      THEN
         IF enableTrace AND trace
         THEN
            printf ("  free (%p)   %llu bytes\n", addr, size) ;
            printf ("<MEM-FREE> %p %llu\n", addr, size);
         END ;
         free (addr)
      END ;
      M2Diagnostic.TotalHeapDecrLong (size)
   END ;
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

PROCEDURE REALLOCATE (VAR addr: ADDRESS; size: LONGCARD) ;
VAR
   csize: CSIZE_T ;
BEGIN
   IF enableTrace AND trace
   THEN
      printf ("<DEBUG-CALL> %d LongSysStorage.REALLOCATE (%p, %llu bytes)\n", callno, addr, size) ;
      INC (callno)
   END ;
   IF addr = NIL
   THEN
      ALLOCATE (addr, size)
   ELSE
      csize := VAL (CSIZE_T, size) ;
      IF VAL (LONGCARD, csize) = size
      THEN
         IF enableTrace AND trace
         THEN
            printf ("  realloc (%p, %llu bytes)  ->  ", addr, size) ;
            printf ("<MEM-FREE> %p %llu\n", addr, size)
         END ;
         addr := realloc (addr, csize) ;
         IF enableTrace AND trace
         THEN
            IF addr = NIL
            THEN
               printf ("<MEM-ALLOC> failed and returned NIL\n")
            ELSE
               printf ("<MEM-ALLOC> %p %llu\n", addr, size) ;
               printf ("  %p  %llu bytes\n", addr, size)
            END
         END
      ELSE
         addr := NIL ;
         IF enableTrace AND trace
         THEN
            printf ("<MEM-ALLOC> blocked as size exceeds CSIZE_T\n")
         END
      END
   END
END REALLOCATE ;


(*
   Available - returns TRUE if size bytes can be allocated.
*)

PROCEDURE Available (size: LONGCARD) : BOOLEAN;
VAR
   addr : ADDRESS ;
   csize: CSIZE_T ;
BEGIN
   IF enableTrace AND trace
   THEN
      printf ("<DEBUG-CALL> %d LongSysStorage.Available (%llu bytes)\n",
              callno, size) ;
      INC (callno)
   END ;
   csize := VAL (CSIZE_T, size) ;
   IF VAL (LONGCARD, csize) = size
   THEN
      addr := malloc (csize) ;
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
   ELSE
      IF enableTrace AND trace
      THEN
         printf ("   blocked as size exceeds CSIZE_T\n")
      END ;
      RETURN FALSE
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
END LongSysStorage.
