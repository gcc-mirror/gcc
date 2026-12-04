      *> Do not edit this generated file.  See README.txt
      *> { dg-do run }
       *> { dg-output-file "group2/fast-form_ADD_SUBTRACT_CORRESPONDING.out" }
       identification division.
       program-id. prog.

       data division.
       working-storage section.
       01 source-group.
          05 field-a binary-long signed value 1.
          05 field-b binary-long signed value 5.
       01 target-group.
          05 field-a binary-long signed value 2.
          05 field-b binary-long signed value 10.

       procedure division.
           add corresponding source-group to target-group
           display "ADD A: " field-a of target-group
           display "ADD B: " field-b of target-group

           move 2 to field-a of target-group
           move 10 to field-b of target-group

           subtract corresponding source-group from target-group
           display "SUB A: " field-a of target-group
           display "SUB B: " field-b of target-group

           goback.

