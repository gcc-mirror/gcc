      *> Do not edit this generated file.  See README.txt
      *> { dg-do run }
       *> { dg-set-target-env-var LC_ALL "C" }
       *> { dg-output-file "group2/FUNCTION_LOCALE-TIME-FROM-SECONDS.out" }

       IDENTIFICATION   DIVISION.
       PROGRAM-ID.      prog.
       DATA             DIVISION.
       WORKING-STORAGE  SECTION.
       01  X   PIC   X(32)   VALUE SPACES.
       PROCEDURE        DIVISION.
           MOVE FUNCTION LOCALE-TIME-FROM-SECONDS ( 47262 ) TO X.
           IF X = "13:07:42"
              DISPLAY "OK"
              END-DISPLAY
           END-IF.
           STOP RUN.

