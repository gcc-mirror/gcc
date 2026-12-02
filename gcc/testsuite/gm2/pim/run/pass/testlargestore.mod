MODULE testlargestore ;

FROM SYSTEM IMPORT CSIZE_T, ADDRESS ;
FROM LongStorage IMPORT ALLOCATE, DEALLOCATE ;
FROM libc IMPORT memset, printf ;


(*
   test -
*)

PROCEDURE test ;
CONST
   GB        = 1024 * 1024 * 1024 ;
   MaxMemory = 5 * GB ;
VAR
   a: ADDRESS ;
BEGIN
   ALLOCATE (a, MaxMemory) ;
   IF a = NIL
   THEN
      printf ("unable to ALLOCATE 5GB ram\n")
   ELSE
      a := memset (a, 0, MaxMemory) ;
      DEALLOCATE (a, MaxMemory) ;
      printf ("ALLOCATE and DEALLOCATE of 5GB passed\n")
   END
END test ;


BEGIN
   test
END testlargestore.
