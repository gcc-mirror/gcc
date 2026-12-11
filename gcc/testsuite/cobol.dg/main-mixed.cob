*> { dg-do run }
*> { dg-additional-sources "main-mixed-helper.c" }
*> { dg-output {mixed main OK(\n|\r\n|\r)} }
IDENTIFICATION DIVISION.
PROGRAM-ID. mixed-main.
PROCEDURE DIVISION.
    CALL "mixed_main_helper"
    GOBACK.
END PROGRAM mixed-main.
