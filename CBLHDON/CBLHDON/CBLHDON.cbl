       ID DIVISION.
      *
      *   THIS PROBLEM CREATES A SUBTOTAL REPORT THAT CALCULATES
      *   AIRCRAFT REPAIR COSTS BY PLANE TYPE AND DISPLAYS THE TYPE AT
      *   THE TOP WITH HEADINGS AND BREAKS AFTER EVERY TYPE CHANGE AND
      *   NOW HAS CHANGE OVERTIME CALCULATION AND WITH NEW SPACING. 
      * 
       PROGRAM-ID.         CBLHDS03.
       AUTHOR.             GILBERT.
       DATE-WRITTEN.       04-23-26.
       DATE-COMPILED.

       ENVIRONMENT DIVISION.

       INPUT-OUTPUT SECTION.

       FILE-CONTROL.
           SELECT IN-FILE
               ASSIGN TO 'C:/COBOL/COBCP2AC.DAT'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUT-FILE
               ASSIGN TO 'C:/COBOL/COBXXX2AIR.PRT'
               ORGANIZATION IS RECORD SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  IN-FILE
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 50 CHARACTERS
           DATA RECORD IS PLANES.
       01  PLANES.
           05  I-TYPE                          PIC X(5).
           05  I-CODE                          PIC X(5).
           05  FILLER                          PIC X(10).
           05  I-RATE                          PIC 999V99.
           05  I-HOURS                         PIC 999V99.
           05  I-OWNER                         PIC X(20).

       FD  OUT-FILE
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS P-LINE
           LINAGE IS 60 LINES WITH FOOTING AT 56.
       01  P-LINE                              PIC X(132).

       01 CURRENT-DATE.
           05    I-DATE.
               10 I-YEAR       PIC 9(4).
               10 I-MONTH      PIC 99.
               10 I-DAY        PIC 99.

       WORKING-STORAGE SECTION.

       01  GENERAL-WORK-AREAS.
           05  EOF                             PIC XXX
               VALUE 'NO'.
           05  PG-CTR                          PIC 999
               VALUE ZERO.
           05  NO-REC-ERROR                    PIC XXX
               VALUE 'NO'.
           05  CHARGES                         PIC 9(6)V99
               VALUE ZERO.
           05  SUB-CHARGES                     PIC 9(8)V99
               VALUE ZERO.
           05  TOT-CHARGES                     PIC 9(10)V99
               VALUE ZERO.
           05  SUB-HOURS                       PIC 9(5)V99
               VALUE ZERO.
           05  TOT-HOURS                       PIC 9(7)V99
               VALUE ZERO.
           05  TOT-RECORDS                     PIC 999
               VALUE ZERO.
           05  REC-CTR                         PIC 999
               VALUE ZERO.
           05  BREAK                           PIC X(5)
               VALUE SPACES.
           05  RPT-TITLE                       PIC X(34)
               VALUE 'AIRCRAFT SERVICE PRODUCTION REPORT'.
           05  OT                              PIC X(4)
               VALUE ' ***'.
           05  ERROR-MSG                       PIC X(33)
               VALUE '*** NO RECORDS IN INPUT FILE. ***'.
           05  CALC-RATE                       PIC 999V99
               VALUE ZERO.

       01  AIRCRAFT-RATES.
           05  FILLER.
               10  FILLER      PIC X(5)    VALUE 'B747'.
               10  FILLER      PIC 99V99   VALUE 15.00.
           05  FILLER.
               10  FILLER      PIC X(5)    VALUE 'B737'.
               10  FILLER      PIC 99V99   VALUE 20.00.
           05  FILLER.
               10  FILLER      PIC X(5)    VALUE 'PIPEC'.
               10  FILLER      PIC 99V99   VALUE 35.00.
           05  FILLER.
               10  FILLER      PIC X(5)    VALUE 'DC10'.
               10  FILLER      PIC 99V99   VALUE 45.00.
           05  FILLER.
               10  FILLER      PIC X(5)    VALUE 'V-JET'.
               10  FILLER      PIC 99V99   VALUE 40.00.
           05  FILLER.
               10  FILLER      PIC X(5)    VALUE 'PIPEA'.
               10  FILLER      PIC 99V99   VALUE 10.00.
           05  FILLER.
               10  FILLER      PIC X(5)    VALUE 'TWA'.
               10  FILLER      PIC 99V99   VALUE 30.00.

       01  CRAFT-RATES REDEFINES AIRCRAFT-RATES.
           05  CRAFTIER-RATES      OCCURS 7 TIMES  INDEXED BY PLANE-IDX.
               10  CRAFT-NAME      PIC X(5).
               10  PLANE-RATE      PIC 99V99.



       01  TITLE-LINE.
           05  FILLER          PIC X(5)    VALUE 'DATE:'.
           05  FILLER          PIC X       VALUE SPACES.
           05  O-MONTH         PIC 99.
           05  FILLER          PIC X       VALUE '/'.
           05  O-DAY           PIC 99.
           05  FILLER          PIC X       VALUE'/'.
           05  O-YEAR          PIC 9(4).
           05  FILLER          PIC X(38)   VALUE SPACES.
           05  FILLER                          PIC X(23)
               VALUE 'MC WILSON  & ASSOCIATES'.
           05  FILLER                          PIC X(47)
               VALUE SPACES.
           05  FILLER                          PIC X(5)
               VALUE 'PAGE'.
           05  P-PG-CTR                        PIC ZZ9.

       01  REPORT-LINE.
           05  FILLER                          PIC X(49)
               VALUE SPACES.
           05  FILLER                          PIC X(34)
               VALUE 'AIRCRAFT SERVICE PRODUCTION REPORT'.

       01  TYPE-SUBTITLE-LINE.
           05  FILLER                          PIC X(49)
               VALUE SPACES.
           05  FILLER                          PIC X(15)
               VALUE 'AIRCRAFT TYPE: '.
           05  P-SUBTITLE-TYPE                 PIC X(5).
           05  FILLER                          PIC X(63)
               VALUE SPACES.

       01  COLUMN-HEADING1.
           05  FILLER                          PIC X(20)
               VALUE 'AIRCRAFT'.
           05  FILLER                          PIC X(20)
               VALUE 'SERVICE'.
           05  FILLER                          PIC X(22)
               VALUE 'HOURLY'.
           05  FILLER                          PIC X(21)
               VALUE 'HOURS'.
           05  FILLER                          PIC X(38)
               VALUE 'AIRCRAFT'.
           05  FILLER                          PIC X(10)
               VALUE 'TOTAL'.

       01  COLUMN-HEADING2.
           05  FILLER                          PIC X(20)
               VALUE 'TYPE'.
           05  FILLER                          PIC X(20)
               VALUE 'CODE'.
           05  FILLER                          PIC X(22)
               VALUE 'RATE'.
           05  FILLER                          PIC X(21)
               VALUE 'WORKED'.
           05  FILLER                          PIC X(38)
               VALUE 'OWNER'.
           05  FILLER                          PIC X(10)
               VALUE 'CHARGES'.

       01  DETAIL-LINE.
           05  P-TYPE                          PIC X(5).
           05  FILLER                          PIC X(15)
               VALUE SPACES.
           05  P-CODE                          PIC X(5).
           05  FILLER                          PIC X(15)
               VALUE SPACES.
           05  P-RATE                          PIC ZZ9.99.
           05  FILLER                          PIC X(16)
               VALUE SPACES.
           05  P-HOURS                         PIC ZZ9.99.
           05  FILLER                          PIC X(15)
               VALUE SPACES.
           05  P-OWNER                         PIC X(20).
           05  FILLER                          PIC X(15)
               VALUE SPACES.
           05  P-CHARGES                       PIC ZZZ,ZZ9.99.
           05  P-OT                            PIC X(4)
               VALUE SPACES.

       01  SUB-LINE.
           05  FILLER                          PIC X(16)
               VALUE 'TOTALS FOR TYPE'.
           05  P-S-TYPE                        PIC X(6).
           05  FILLER                          PIC X(37)
               VALUE 'AIRCRAFT'.
           05  P-SUB-HOURS                     PIC ZZ,ZZ9.99.
           05  FILLER                          PIC X(47)
               VALUE SPACES.
           05  P-SUB-CHARGES                   PIC ZZ,ZZZ,ZZZ.99.

       01 TOTAL-LINE.
           05  FILLER                          PIC X(12)
               VALUE '  '.
           05  FILLER                          PIC X(35)
               VALUE 'AIRCRAFT SERVICE PRODUCTION REPORT'.
           05  FILLER                          PIC X(9)
               VALUE ' TOTALS'.
           05  P-TOT-HOURS                     PIC Z,ZZZ,ZZ9.99.
           05  FILLER                          PIC X(44)
               VALUE SPACES.
           05  P-TOT-CHARGES                   PIC Z,ZZZ,ZZZ,ZZ9.99.
           05  FILLER                          PIC X(4)
               VALUE SPACES.

       01  TOTAL-LINE2.
           05  FILLER                          PIC X(33)
               VALUE 'RECORDS INCLUDED IN THIS REPORT:'.
           05  P-REC-CTR                       PIC ZZ9.

       01  ERROR-LINE.
           05  FILLER                              PIC X(20)
               VALUE SPACES.
           05  P-E-MSG                             PIC X(33).

       PROCEDURE DIVISION.

       0000-MAINLINE.
           PERFORM 1000-INIT.
           PERFORM 2000-DETAIL-PROCESSING
               UNTIL EOF EQUALS 'YES'.
           IF NO-REC-ERROR EQUAL 'YES'
               MOVE ERROR-MSG TO P-E-MSG
               WRITE P-LINE FROM ERROR-LINE
                   AFTER ADVANCING 2 LINES
           ELSE
               PERFORM 2300-SUBTOTALS
               PERFORM 2400-TOTALS.
           PERFORM 3000-CLOSE.
           STOP RUN.

       1000-INIT.
           OPEN INPUT IN-FILE.
           OPEN OUTPUT OUT-FILE.
           MOVE FUNCTION CURRENT-DATE TO CURRENT-DATE.
           MOVE I-YEAR TO O-YEAR.
           MOVE I-MONTH TO O-MONTH.
           MOVE I-DAY TO O-DAY.
           READ IN-FILE
               AT END
                   MOVE 'YES' TO EOF.
           IF EOF EQUAL 'YES'
               MOVE 'YES' TO NO-REC-ERROR
           ELSE
               ADD 1 TO REC-CTR
               MOVE I-TYPE TO BREAK.
           PERFORM 4000-HEADING.

       2000-DETAIL-PROCESSING.
           IF BREAK NOT EQUAL I-TYPE
               PERFORM 2300-SUBTOTALS.

           PERFORM 2100-DET-CALC.
           PERFORM 2200-DETAIL-MOVE.
           READ IN-FILE
               AT END
                   MOVE 'YES' TO EOF.
           IF EOF EQUAL 'NO'
               ADD 1 TO REC-CTR.

       3000-CLOSE.
           CLOSE IN-FILE
                 OUT-FILE.

       2100-DET-CALC.
           SET PLANE-IDX TO 1.
           SEARCH CRAFTIER-RATES
               AT END
                   MOVE ZERO TO CALC-RATE
               WHEN CRAFT-NAME(PLANE-IDX) EQUAL I-TYPE
                   MOVE PLANE-RATE(PLANE-IDX) TO CALC-RATE.
           MOVE CALC-RATE TO P-RATE.
           IF I-HOURS GREATER 40
               COMPUTE CHARGES ROUNDED =
                   (40 * CALC-RATE) +
                   ((I-HOURS - 40) * CALC-RATE * 1.5)
               MOVE OT TO P-OT
           ELSE
               COMPUTE CHARGES ROUNDED = I-HOURS * CALC-RATE
               MOVE SPACES TO P-OT.
           ADD I-HOURS TO SUB-HOURS.
           ADD CHARGES TO SUB-CHARGES.

       2200-DETAIL-MOVE.
           MOVE BREAK TO P-TYPE.
           MOVE I-CODE TO P-CODE.
           MOVE I-HOURS TO P-HOURS.
           MOVE I-OWNER TO P-OWNER.
           MOVE CHARGES TO P-CHARGES.
           WRITE P-LINE FROM DETAIL-LINE
               AFTER ADVANCING 2 LINES
                   AT EOP
                       PERFORM 4000-HEADING.

       2300-SUBTOTALS.
           MOVE BREAK TO P-S-TYPE.
           MOVE SUB-HOURS TO P-SUB-HOURS.
           MOVE SUB-CHARGES TO P-SUB-CHARGES.
           IF P-LINE EQUAL SPACES
               WRITE P-LINE FROM SUB-LINE
                   AFTER ADVANCING 1 LINE
                   AT EOP
                       PERFORM 4000-HEADING
           ELSE
               WRITE P-LINE FROM SUB-LINE
                   AFTER ADVANCING 2 LINES
                   AT EOP
                       PERFORM 4000-HEADING.
           ADD SUB-HOURS TO TOT-HOURS.
           ADD SUB-CHARGES TO TOT-CHARGES.
           MOVE ZERO TO SUB-HOURS.
           MOVE ZERO TO SUB-CHARGES.
           MOVE I-TYPE TO BREAK.
           PERFORM 4000-HEADING.

       2400-TOTALS.
           MOVE TOT-HOURS TO P-TOT-HOURS.
           MOVE TOT-CHARGES TO P-TOT-CHARGES.
           MOVE REC-CTR TO P-REC-CTR.
           WRITE P-LINE FROM TOTAL-LINE
               AFTER ADVANCING 1 LINES.
           WRITE P-LINE FROM TOTAL-LINE2
               AFTER ADVANCING 1 LINE.

       4000-HEADING.
           ADD 1 TO PG-CTR.
           MOVE PG-CTR TO P-PG-CTR.
           WRITE P-LINE FROM TITLE-LINE
               AFTER ADVANCING PAGE.
           WRITE P-LINE FROM REPORT-LINE
               AFTER ADVANCING 1 LINE.
           MOVE BREAK TO P-SUBTITLE-TYPE.
           WRITE P-LINE FROM TYPE-SUBTITLE-LINE
               AFTER ADVANCING 1 LINE.
           WRITE P-LINE FROM COLUMN-HEADING1
               AFTER ADVANCING 3 LINES.
           WRITE P-LINE FROM COLUMN-HEADING2
               AFTER ADVANCING 1 LINE.
           MOVE SPACES TO P-LINE.
           WRITE P-LINE
               AFTER ADVANCING 1 LINE.