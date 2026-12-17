MODULE readeof ;

FROM InOut IMPORT ReadCard, ReadInt, ReadString, Done ;
IMPORT CardinalIO ;
FROM Termbase IMPORT AssignRead ;
FROM StrLib IMPORT StrCopy, StrEqual, StrLen ;
FROM FIO IMPORT FlushBuffer, StdOut ;
FROM ASCII IMPORT nul ;
FROM libc IMPORT exit, printf ;

CONST
   MaxReads = 1000 ;

VAR
   input    : ARRAY [0..79] OF CHAR ;
   pos,
   reads    : CARDINAL ;


PROCEDURE Assert (b: BOOLEAN; l: CARDINAL) ;
BEGIN
   IF NOT b
   THEN
      FlushBuffer (StdOut) ;
      printf ("%s:%d:regression test failed during execution\n",
              __FILE__, l) ;
      exit (1)
   END
END Assert ;


(*
   MyRead - return the next character from input, or nul
            at the end of input.
*)

PROCEDURE MyRead (VAR ch: CHAR) ;
BEGIN
   INC (reads) ;
   IF reads > MaxReads
   THEN
      FlushBuffer (StdOut) ;
      printf ("%s:%d:InOut read past the end of input in a loop\n",
              __FILE__, __LINE__) ;
      exit (1)
   END ;
   IF pos < StrLen (input)
   THEN
      ch := input[pos] ;
      INC (pos)
   ELSE
      ch := nul
   END
END MyRead ;


PROCEDURE Status () : BOOLEAN ;
BEGIN
   RETURN TRUE
END Status ;


PROCEDURE SetInput (s: ARRAY OF CHAR) ;
BEGIN
   StrCopy (s, input) ;
   pos := 0 ;
   reads := 0
END SetInput ;


PROCEDURE TestCard ;
VAR
   c: CARDINAL ;
BEGIN
   SetInput ("10 20 30") ;
   ReadCard (c) ; Assert (Done AND (c = 10), __LINE__) ;
   ReadCard (c) ; Assert (Done AND (c = 20), __LINE__) ;
   ReadCard (c) ; Assert (Done AND (c = 30), __LINE__) ;
   ReadCard (c) ; Assert (NOT Done, __LINE__) ;
   SetInput ("") ;
   ReadCard (c) ; Assert (NOT Done, __LINE__)
END TestCard ;


PROCEDURE TestInt ;
VAR
   i: INTEGER ;
BEGIN
   SetInput ("-5 7  ") ;
   ReadInt (i) ; Assert (Done AND (i = -5), __LINE__) ;
   ReadInt (i) ; Assert (Done AND (i = 7), __LINE__) ;
   ReadInt (i) ; Assert (NOT Done, __LINE__)
END TestInt ;


PROCEDURE TestString ;
VAR
   s: ARRAY [0..20] OF CHAR ;
BEGIN
   SetInput ("ab cd") ;
   ReadString (s) ; Assert (Done AND StrEqual (s, "ab"), __LINE__) ;
   ReadString (s) ; Assert (Done AND StrEqual (s, "cd"), __LINE__) ;
   ReadString (s) ; Assert ((NOT Done) AND (s[0] = nul), __LINE__)
END TestString ;


PROCEDURE TestCardinalIO ;
VAR
   c: CARDINAL ;
BEGIN
   SetInput ("1 2") ;
   CardinalIO.ReadCardinal (c) ; Assert (CardinalIO.Done AND (c = 1), __LINE__) ;
   CardinalIO.ReadCardinal (c) ; Assert (CardinalIO.Done AND (c = 2), __LINE__) ;
   CardinalIO.ReadCardinal (c) ; Assert (NOT CardinalIO.Done, __LINE__)
END TestCardinalIO ;


VAR
   ok: BOOLEAN ;
BEGIN
   AssignRead (MyRead, Status, ok) ;
   Assert (ok, __LINE__) ;
   TestCard ;
   TestInt ;
   TestString ;
   TestCardinalIO ;
   printf ("readeof passed\n")
END readeof.
