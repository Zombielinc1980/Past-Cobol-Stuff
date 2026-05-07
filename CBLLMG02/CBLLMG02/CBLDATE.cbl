       IDENTIFICATION DIVISION.
       PROGRAM-ID. CBLEDATE.
       AUTHOR. LINCOLN GILBERT.
       DATE-WRITTEN. 03/30/2026.
      ******************************************************************
      * THIS IS THE CBLDATE SUBROUTINE CHECK
      ****************************************************************** 



       DATA DIVISION.

       WORKING-STORAGE SECTION.

       01  WORK-AREA.
           05  C-YEARS      PIC 9(4)    VALUE 0.
           05  C-MONTHS     PIC 99      VALUE 0.
           05  ANS          PIC 9(5)    VALUE 0.
           05  LEAP-FLAG    PIC X       VALUE SPACES.

       01  DUE-DATE.
           05  DUE-YY       PIC 9(4).
           05  DUE-MM       PIC 99.
               88  DUE-MM30     VALUE 4 6 9 11.
               88  DUE-MM-FEB   VALUE 2.
           05  DUE-DD       PIC 99.

       LINKAGE SECTION.

       01  LS-LOAN-YY          PIC 9(4).
       01  LS-LOAN-MM          PIC 99.
       01  LS-LOAN-DD          PIC 99.
       01  LS-LOAN-LENGTH      PIC 9(3).
       01  LS-END-DATE         PIC 9(8).

       PROCEDURE DIVISION USING LS-LOAN-YY
                                LS-LOAN-MM
                                LS-LOAN-DD
                                LS-LOAN-LENGTH
                                LS-END-DATE.

       0000-MAIN.
           PERFORM 1000-CALC-END-DATE.
           MOVE DUE-DATE TO LS-END-DATE.
           GOBACK.

       1000-CALC-END-DATE.
           DIVIDE LS-LOAN-LENGTH BY 12
               GIVING    C-YEARS
               REMAINDER C-MONTHS.
           ADD LS-LOAN-YY  C-YEARS   GIVING DUE-YY.
           ADD LS-LOAN-MM  C-MONTHS  GIVING DUE-MM.
           IF DUE-MM > 12
               DIVIDE DUE-MM BY 12
                   GIVING    C-YEARS
                   REMAINDER C-MONTHS
               IF C-MONTHS = 0
                   MOVE 12 TO DUE-MM
                   SUBTRACT 1 FROM C-YEARS
               ELSE
                   MOVE C-MONTHS TO DUE-MM
               END-IF
               ADD C-YEARS TO DUE-YY
           END-IF.
           MOVE LS-LOAN-DD TO DUE-DD.
           IF DUE-MM30 AND DUE-DD > 30
               SUBTRACT 30 FROM DUE-DD
               ADD 1 TO DUE-MM
           END-IF.
           IF DUE-MM-FEB
               CALL 'CBLLEAP' USING DUE-YY
                                    LEAP-FLAG
               IF LEAP-FLAG = 'Y'
                   IF DUE-DD > 29
                       SUBTRACT 29 FROM DUE-DD
                       ADD 1 TO DUE-MM
                   END-IF
               ELSE
                   IF DUE-DD > 28
                       SUBTRACT 28 FROM DUE-DD
                       ADD 1 TO DUE-MM
                   END-IF
               END-IF
           END-IF.