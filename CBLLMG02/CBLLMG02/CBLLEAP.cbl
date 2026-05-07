       IDENTIFICATION DIVISION.
       PROGRAM-ID. CBLLEAP.
       AUTHOR. LINCOLN GILBERT.
       DATE-WRITTEN. 03/30/2026.
      ******************************************************************
      * THIS IS THE LEAPYEAR CHECK SUBROUTINE
      ******************************************************************

       DATA DIVISION.

       WORKING-STORAGE SECTION.

       01  WS-WORK-AREA.
           05  WS-ANS          PIC 9(5)    VALUE 0.
           05  WS-REMAINDER    PIC 9       VALUE 0.

       LINKAGE SECTION.

       01  LS-YEAR             PIC 9(4).
       01  LS-LEAP-FLAG        PIC X.

       PROCEDURE DIVISION USING LS-YEAR
                                LS-LEAP-FLAG.

       0000-MAIN.
           PERFORM 1000-CHECK-LEAP.
           GOBACK.

       1000-CHECK-LEAP.
           DIVIDE LS-YEAR BY 4
               GIVING    WS-ANS
               REMAINDER WS-REMAINDER.
           IF WS-REMAINDER = 0
               MOVE 'Y' TO LS-LEAP-FLAG
           ELSE
               MOVE 'N' TO LS-LEAP-FLAG
           END-IF.