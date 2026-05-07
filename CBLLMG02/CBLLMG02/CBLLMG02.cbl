       IDENTIFICATION DIVISION.
       PROGRAM-ID. COBLMG02.
       AUTHOR. LINCOLN GILBERT.
       DATE-WRITTEN. 03/08/2026.
       DATE-COMPILED.



       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

           SELECT I-RECS
               ASSIGN TO "C:\COBOL\COBLOAN.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT O-RECS
               ASSIGN TO "C:\COBOL\COBXXXLN.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT ERR-REPORT
               ASSIGN TO "C:\COBOL\COBERR.PRT"
               ORGANIZATION IS RECORD SEQUENTIAL.


       FD  I-RECS
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 68 CHARACTERS
           DATA RECORD IS I-LOAN-RECS.

       COPY "TRANIN.CPY".

       FD  O-RECS
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 101 CHARACTERS
           DATA RECORD IS O-LOAN-RECS.

       COPY "VALOUT.CPY".

       FD  ERR-REPORT
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS ERRPRTLINE
           LINAGE IS 60 WITH FOOTING AT 55.

       01  ERRPRTLINE          PIC X(132).


       WORKING-STORAGE SECTION.

       01 WORK-AREA.
           05  MORE-RECS       PIC XXX.
           05  BASE-RATE       PIC V999           VALUE 0.
           05  TOTAL-RATE      PIC SV999          VALUE 0.
           05  INTEREST        PIC 9(12)V99       VALUE 0.
           05  TOTAL           PIC 9(12)V99       VALUE 0.
           05  PAYMENT         PIC 9(7)V99        VALUE 0.
           05  ANS             PIC 9(5)           VALUE 0.
           05  LEAP-YR         PIC 9              VALUE 0.
           05  DUE-LEAP        PIC 9              VALUE 0.
           05  C-YEARS         PIC 9(4)           VALUE 0.
           05  C-MONTHS        PIC 99             VALUE 0.
           05  CURR-YY         PIC 99             VALUE 0.
           05  CURR-DATE       PIC 9(8)           VALUE 0.
           05  INPUT-DATE      PIC 9(8)           VALUE 0.
           05  ERR-SW          PIC XXX            VALUE SPACES.
           05  STRING-PTR      PIC 99             VALUE 0.
           05  C-PCTR          PIC 99             VALUE 0.
           05  DATE-ERR        PIC X              VALUE 'N'.

       01  VALID-COUNTERS.
           05  CTR-CONSUMER    PIC 999         VALUE 0.
           05  CTR-FARM        PIC 999         VALUE 0.
           05  CTR-HOME        PIC 999         VALUE 0.
           05  CTR-RECREATION  PIC 999         VALUE 0.
           05  CTR-VEHICLE     PIC 999         VALUE 0.
           05  CTR-VALID-TOT   PIC 999         VALUE 0.
 
       01  ERR-COUNTERS.
           05  CTR-INVALID     PIC 999         VALUE 0.
           05  CTR-ERRORS      PIC 999         VALUE 0.

       COPY "ERROR.CPY".

       01  LOAN-RATE-VALUES.
           05  FILLER.
               10  FILLER      PIC X           VALUE 'C'.
               10  FILLER      PIC X(10)       VALUE 'CONSUMER  '.
               10  FILLER      PIC V999        VALUE .060.
           05  FILLER.
               10  FILLER      PIC X           VALUE 'F'.
               10  FILLER      PIC X(10)       VALUE 'FARM      '.
               10  FILLER      PIC V999        VALUE .045.
           05  FILLER.
               10  FILLER      PIC X           VALUE 'H'.
               10  FILLER      PIC X(10)       VALUE 'HOME      '.
               10  FILLER      PIC V999        VALUE .045.
           05  FILLER.
               10  FILLER      PIC X           VALUE 'R'.
               10  FILLER      PIC X(10)       VALUE 'RECREATION'.
               10  FILLER      PIC V999        VALUE .067.
           05  FILLER.
               10  FILLER      PIC X           VALUE 'V'.
               10  FILLER      PIC X(10)       VALUE 'VEHICLE   '.
               10  FILLER      PIC V999        VALUE .050.

       01  LOAN-RATE-TABLE REDEFINES LOAN-RATE-VALUES.
           05  LOAN-ENTRY      OCCURS 5 TIMES
                               INDEXED BY LOAN-IDX.
               10  LT-CODE     PIC X.
               10  LT-NAME     PIC X(10).
               10  LT-RATE     PIC V999.

       01 CURRENT-DATE-AND-TIME.
           05    I-CURRENT-DATE.
               10 I-YEAR       PIC 9(4).
               10 I-MONTH      PIC 99.
               10 I-DAY        PIC 99.
           05    I-TIME        PIC X(11).

       01  DUE-DATE.
           05  DUE-YY          PIC 9(4).
           05  DUE-MM          PIC 99.
               88  DUE-MM30        VALUE 4, 6, 9, 11.
               88  DUE-MM-FEB      VALUE 2.
           05  DUE-DD          PIC 99.


       01 COMPANY-TITLE-LINE.
           05  FILLER          PIC X(5)    VALUE 'DATE:'.
           05  FILLER          PIC X       VALUE SPACES.
           05  O-MONTH         PIC 99.
           05  FILLER          PIC X       VALUE '/'.
           05  O-DAY           PIC 99.
           05  FILLER          PIC X       VALUE'/'.
           05  O-YEAR          PIC 9(4).
           05  FILLER          PIC X(41)   VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "LINCOLN'S".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "STATE".
           05  FILLER          PIC X(52)   VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "PAGE:".
           05  FILLER          PIC X       VALUE SPACES.
           05  O-PCTR          PIC Z9.

       01  COMPANY-TITLE-LINE-2.
           05  FILLER          PIC X(59)   VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "BANK".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "ERRORS".
           05  FILLER          PIC X(62)   VALUE SPACES.

       01  COLUMN-HEADINGS.
           05  FILLER          PIC XX      VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "ERROR".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "RECORD".
           05  FILLER          PIC X(63)   VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "ERROR".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(7)    VALUE "MESSAGE".
           05  FILLER          PIC X(42)   VALUE SPACES.

       01  DETAIL-LINE.
           05  FILLER          PIC X       VALUE SPACES.
           05  O-ERR-FILE      PIC X(69).
           05  FILLER          PIC XXX     VALUE SPACES.
           05  O-ERR-MSG       PIC X(40).
           05  FILLER          PIC X(19)   VALUE SPACES.

       
       01  ERR-COUNTER-AREA.
           05  FILLER          PIC X           VALUE SPACES.
           05  FILLER          PIC X(5)        VALUE 'ERROR'.
           05  FILLER          PIC X           VALUE SPACES.
           05  FILLER          PIC X(8)        VALUE 'COUNTER:'.
           05  FILLER          PIC X           VALUE SPACES.
           05  O-ERR-CTR       PIC ZZ9.
           05  FILLER          PIC X(4)        VALUE SPACES.
           05  FILLER          PIC X(9)        VALUE 'INVALID: '.
           05  O-INV-CTR       PIC ZZ9.
           05  FILLER          PIC X(97)       VALUE SPACES.


       PROCEDURE DIVISION.

       0000-MAIN.
           PERFORM 1000-INIT.
           PERFORM 2000-MAINLINE
               UNTIL MORE-RECS = "NO".
           PERFORM 3000-CLOSING.
           STOP RUN.

       1000-INIT.
           OPEN INPUT  I-RECS.
           OPEN OUTPUT O-RECS.
           OPEN OUTPUT ERR-REPORT.
           MOVE FUNCTION CURRENT-DATE TO CURRENT-DATE-AND-TIME.
           MOVE I-YEAR  TO O-YEAR.
           MOVE I-MONTH TO O-MONTH.
           MOVE I-DAY   TO O-DAY.
           COMPUTE CURR-YY   = FUNCTION MOD(I-YEAR, 100).
           COMPUTE CURR-DATE = I-YEAR  * 10000
                              + I-MONTH * 100
                              + I-DAY.
           PERFORM 9100-READ.
           PERFORM 9200-ERR-HEADINGS.

       2000-MAINLINE.
           PERFORM 2400-VALIDATION.
           IF ERR-SW = 'NO '
               PERFORM 2100-CALCS
               PERFORM 2200-OUTPUT
           END-IF.
           PERFORM 9100-READ.

       2100-CALCS.
           SET LOAN-IDX TO 1.
           SEARCH LOAN-ENTRY
               AT END
                   MOVE 'UNKNOWN   ' TO O-LOAN-TYPE
                   MOVE 0            TO BASE-RATE
               WHEN LT-CODE(LOAN-IDX) = I-LOAN-TYPE
                   MOVE LT-RATE(LOAN-IDX) TO BASE-RATE
                   MOVE LT-NAME(LOAN-IDX) TO O-LOAN-TYPE
           END-SEARCH.

           EVALUATE I-CREDIT-RATING
               WHEN 'A'
                   COMPUTE TOTAL-RATE ROUNDED = BASE-RATE
               WHEN 'S'
                   COMPUTE TOTAL-RATE ROUNDED = BASE-RATE - .005
               WHEN 'H'
                   COMPUTE TOTAL-RATE ROUNDED = BASE-RATE - .002
               WHEN 'M'
                   COMPUTE TOTAL-RATE ROUNDED = BASE-RATE + .007
               WHEN 'R'
                   COMPUTE TOTAL-RATE ROUNDED = BASE-RATE + .016
           END-EVALUATE.

           PERFORM 2150-DUE-DATE.
           COMPUTE INTEREST ROUNDED =
               I-PRINCIPAL * TOTAL-RATE * I-LENGTH / 12.
           COMPUTE TOTAL   ROUNDED = I-PRINCIPAL + INTEREST.
           COMPUTE PAYMENT ROUNDED = TOTAL / I-LENGTH.

       2110-ERR.
           ADD 1 TO CTR-ERRORS.
           IF ERR-SW = 'NO '
               ADD 1 TO CTR-INVALID
               MOVE I-REC   TO O-ERR-FILE
               MOVE 'YES'   TO ERR-SW
           ELSE
               MOVE SPACES TO O-ERR-FILE
           END-IF.
           WRITE ERRPRTLINE FROM DETAIL-LINE
               AFTER ADVANCING 1 LINE
               AT EOP
                   PERFORM 9200-ERR-HEADINGS
           END-WRITE.
           MOVE SPACES TO O-ERR-MSG.

       2150-DUE-DATE.
           DIVIDE I-LENGTH BY 12
               GIVING   C-YEARS
               REMAINDER C-MONTHS.
           ADD I-YY  C-YEARS   GIVING DUE-YY.
           ADD I-MM  C-MONTHS  GIVING DUE-MM.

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

           MOVE I-DD TO DUE-DD.

           IF DUE-MM30 AND DUE-DD > 30
               SUBTRACT 30 FROM DUE-DD
               ADD 1 TO DUE-MM
           END-IF.

           IF DUE-MM-FEB
               DIVIDE DUE-YY BY 4
                   GIVING    ANS
                   REMAINDER DUE-LEAP
               IF DUE-LEAP = 0 AND DUE-DD > 29
                   SUBTRACT 29 FROM DUE-DD
                   ADD 1 TO DUE-MM
               END-IF
               IF DUE-LEAP > 0 AND DUE-DD > 28
                   SUBTRACT 28 FROM DUE-DD
                   ADD 1 TO DUE-MM
               END-IF
           END-IF.

       2200-OUTPUT.
           MOVE 1 TO STRING-PTR.
           STRING I-NUM-SECTION-1  DELIMITED SIZE
                  '/'              DELIMITED SIZE
                  I-NUM-SECTION-2  DELIMITED SIZE
               INTO O-NUMBER
               WITH POINTER STRING-PTR.
           MOVE 1 TO STRING-PTR.
           STRING I-CUST-SSN (1:3)  DELIMITED SIZE
                  '-'               DELIMITED SIZE
                  I-CUST-SSN (4:2)  DELIMITED SIZE
                  '-'               DELIMITED SIZE
                  I-CUST-SSN (6:4)  DELIMITED SIZE
               INTO O-CUST-SSN
               WITH POINTER STRING-PTR.
           MOVE 1 TO STRING-PTR.
           STRING I-CUST-LNAME DELIMITED SPACE
                  ', '          DELIMITED SIZE
                  I-CUST-FNAME  DELIMITED SPACE
               INTO O-CUST-NAME
               WITH POINTER STRING-PTR.
           MOVE I-CREDIT-RATING  TO O-CREDIT-RATING.
           MOVE I-PRINCIPAL      TO O-PRINCIPAL.
           MOVE I-DATE           TO O-DATE.
           MOVE I-LENGTH         TO O-LENGTH.
           MOVE DUE-DATE         TO O-DUE-DATE.
           COMPUTE O-INT-RATE ROUNDED = TOTAL-RATE * 100.
           MOVE PAYMENT          TO O-MON-PAYMENT.
           WRITE O-REC.
           EVALUATE I-LOAN-TYPE
               WHEN 'C'  ADD 1 TO CTR-CONSUMER
               WHEN 'F'  ADD 1 TO CTR-FARM
               WHEN 'H'  ADD 1 TO CTR-HOME
               WHEN 'R'  ADD 1 TO CTR-RECREATION
               WHEN 'V'  ADD 1 TO CTR-VEHICLE
           END-EVALUATE.
           ADD 1 TO CTR-VALID-TOT.

       2400-VALIDATION.
           MOVE 'NO ' TO ERR-SW.
           IF I-NUM-SECTION-1 NOT = CURR-YY
               MOVE MSG-TABLE(1) TO O-ERR-MSG
               PERFORM 2110-ERR
           END-IF.
           IF I-NUM-SECTION-2 NOT NUMERIC
               MOVE MSG-TABLE(2) TO O-ERR-MSG
               PERFORM 2110-ERR
           END-IF.
           IF I-CUST-LNAME = SPACES
               MOVE MSG-TABLE(3) TO O-ERR-MSG
               PERFORM 2110-ERR
           END-IF.
           IF I-CUST-FNAME = SPACES
               MOVE MSG-TABLE(4) TO O-ERR-MSG
               PERFORM 2110-ERR
           END-IF.
           IF NOT VAL-CRED
               MOVE MSG-TABLE(5) TO O-ERR-MSG
               PERFORM 2110-ERR
           END-IF.
           IF NOT VAL-LOAN
               MOVE MSG-TABLE(6) TO O-ERR-MSG
               PERFORM 2110-ERR
           END-IF.
           IF I-PRINCIPAL NOT NUMERIC
               MOVE MSG-TABLE(2) TO O-ERR-MSG
               PERFORM 2110-ERR
           ELSE
               IF I-PRINCIPAL NOT > 500
                   MOVE MSG-TABLE(7) TO O-ERR-MSG
                   PERFORM 2110-ERR
               END-IF
           END-IF.
           IF I-DATE NOT NUMERIC
               MOVE MSG-TABLE(8) TO O-ERR-MSG
               PERFORM 2110-ERR
           ELSE
               MOVE 'N' TO DATE-ERR
               IF NOT VAL-MM
                   MOVE MSG-TABLE(9) TO O-ERR-MSG
                   PERFORM 2110-ERR
                   MOVE 'Y' TO DATE-ERR
               ELSE
                   PERFORM 2410-DAY-CHECK
                   IF ERR-SW = 'YES'
                       MOVE 'Y' TO DATE-ERR
                   END-IF
               END-IF
               IF DATE-ERR = 'N'
                   IF I-YY < I-YEAR
                       MOVE MSG-TABLE(10) TO O-ERR-MSG
                       PERFORM 2110-ERR
                   ELSE
                       COMPUTE INPUT-DATE = I-YY  * 10000
                                           + I-MM  * 100
                                           + I-DD
                       IF INPUT-DATE < CURR-DATE
                           MOVE MSG-TABLE(12) TO O-ERR-MSG
                           PERFORM 2110-ERR
                       END-IF
                   END-IF
               END-IF
           END-IF.
           IF I-LENGTH NOT NUMERIC
               MOVE MSG-TABLE(11) TO O-ERR-MSG
               PERFORM 2110-ERR
           ELSE
               IF I-LENGTH < 3
                   MOVE MSG-TABLE(13) TO O-ERR-MSG
                   PERFORM 2110-ERR
               END-IF
               IF I-LENGTH > 360
                   MOVE MSG-TABLE(14) TO O-ERR-MSG
                   PERFORM 2110-ERR
               END-IF
           END-IF.

       2410-DAY-CHECK.
           IF VAL-MM-31
               IF NOT VAL-DD-31
                   MOVE 'DAYS MUST BE 1-31' TO O-ERR-MSG
                   PERFORM 2110-ERR
               END-IF
           END-IF.
           IF VAL-MM-30
               IF NOT VAL-DD-30
                   MOVE 'DAYS MUST BE 1-30' TO O-ERR-MSG
                   PERFORM 2110-ERR
               END-IF
           END-IF.
           IF VAL-MM-FEB
               DIVIDE I-YY BY 4
                   GIVING ANS
                   REMAINDER LEAP-YR
               IF LEAP-YR = 0
                   IF NOT VAL-DD-29
                       MOVE 'DAYS MUST BE 1-29' TO O-ERR-MSG
                       PERFORM 2110-ERR
                   END-IF
               ELSE
                   IF NOT VAL-DD-28
                       MOVE 'DAYS MUST BE 1-28' TO O-ERR-MSG
                       PERFORM 2110-ERR
                   END-IF
               END-IF
           END-IF.

       3000-CLOSING.
           MOVE CTR-ERRORS  TO O-ERR-CTR.
           MOVE CTR-INVALID TO O-INV-CTR.
           WRITE ERRPRTLINE FROM ERR-COUNTER-AREA
               AFTER ADVANCING 2 LINES.
           DISPLAY 'VALID LOAN TRANSACTION TOTALS BY TYPE:'.
           DISPLAY 'CONSUMER:    ' CTR-CONSUMER.
           DISPLAY 'FARM:        ' CTR-FARM.
           DISPLAY 'HOME:        ' CTR-HOME.
           DISPLAY 'RECREATION:  ' CTR-RECREATION.
           DISPLAY 'VEHICLE:     ' CTR-VEHICLE.
           DISPLAY '-----------------------------'.
           DISPLAY 'TOTAL VALID: ' CTR-VALID-TOT.
           DISPLAY 'PRESS ENTER TO EXIT...'.
           ACCEPT STRING-PTR.
           CLOSE I-RECS
                 O-RECS
                 ERR-REPORT.

       9100-READ.
           READ I-RECS
               AT END MOVE 'NO ' TO MORE-RECS.

       9200-ERR-HEADINGS.
           ADD 1 TO C-PCTR.
           MOVE C-PCTR TO O-PCTR.
           WRITE ERRPRTLINE FROM COMPANY-TITLE-LINE
               AFTER ADVANCING PAGE.
           WRITE ERRPRTLINE FROM COMPANY-TITLE-LINE-2
               AFTER ADVANCING 1 LINE.
           WRITE ERRPRTLINE FROM COLUMN-HEADINGS
               AFTER ADVANCING 2 LINES.