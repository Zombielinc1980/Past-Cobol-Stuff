       IDENTIFICATION DIVISION.

      *    THIS PROGRAM WILL READ A POPULATION FILE.  TWO LEVEL
      *    SUBTOTAL LOGIC WILL BE USED.  MAJOR BREAK IS STATE.
      *    MINOR BREAK IS COUNTY CODE.  CITY POPULATION OVER
      *    500,000 WILL BE FLAGGED WITH '***'.  FEDERAL FUNDS
      *    WILL BE FIGURED BY MULTIPLING STATE POPULATION BY
      *    0.28.  IF STATE POPULATION IS LESS THAN 200,000
      *    150,000 WILL BE ADDED TO FEDERAL FUNDS.  IF STATE
      *    POPULATION IS GREATER THAN 1,000,000 THEN 150,000
      *    WILL BE SUBTRACTED FROM FEDERAL FUNDS.  TOTAL
      *    POPULATION, TOTAL FEDERAL FUNDS, AND TOTAL RECORDS
      *    READ WILL BE PRINTED AT THE END OF THE REPORT.
      *    CHANGES MADE 05-06-26:
      *    DATE NOW PRINTS IN MM/DD/YYYY FORMAT ON TITLE LINE.
      *    COMPANY NAME CHANGED TO CLASSROOM HARMONY.
      *    STATE NAME PRINTS ONLY ON FIRST OCCURRENCE PER STATE.
      *    COUNTY NUMBER PRINTS ONLY ON FIRST OCCURRENCE
      *    PER COUNTY.
      *    TOTAL STATES PROCESSED NOW TRACKED AND PRINTED ON
      *    THE FINAL TOTAL LINE.
      *    COMMENTS UPDATED TO REFLECT ALL CHANGES AND DATE.
      *    SECOND REPORT COBXXXN2.PRT ADDED TO PROGRAM WITH
      *    TITLE POPULATION REPORT SUMMARY.
      *    STATE SUBTOTAL LINES AND GRAND TOTAL LINE NOW PRINT
      *    ON BOTH REPORTS.
      *    SECOND REPORT DOES NOT CONTAIN A PAGE NUMBER.

       PROGRAM-ID. COBJLK2.
       AUTHOR.     SUSAN WILSON.
       DATE-WRITTEN. 09-30-03.
       DATE-COMPILED.

       ENVIRONMENT DIVISION.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT POP-FILE
               ASSIGN TO 'C:\COBOL\COBPOP2.DAT'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT REPORT-FILE
               ASSIGN TO 'C:\COBOL\COBXXXN.PRT'
               ORGANIZATION IS SEQUENTIAL.
           SELECT REPORT-FILE-2
               ASSIGN TO 'C:\COBOL\COBXXXN2.PRT'
               ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.

       FILE SECTION.

       FD  POP-FILE
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 38 CHARACTERS
           DATA RECORD IS POP-RECORD.

       01  POP-RECORD                  PIC X(38).

       FD  REPORT-FILE
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS PRINT-RECORD
           LINAGE IS 60 LINES WITH FOOTING AT 56.

       01  PRINT-RECORD                PIC X(132).

       FD  REPORT-FILE-2
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS PRINT-RECORD-2
           LINAGE IS 60 LINES WITH FOOTING AT 56.

       01  PRINT-RECORD-2              PIC X(132).

       WORKING-STORAGE SECTION.

       01  CURRENT-DATE.
           05    I-CURRENT-DATE.
               10 I-YEAR       PIC 9(4).
               10 I-MONTH      PIC 99.
               10 I-DAY        PIC 99.
           05    I-TIME        PIC X(11).

       01  GENERAL-WORKING-STORAGE.
           05  PAGE-CTR                PIC 999      VALUE 0.
           05  RECORD-CTR              PIC 999      VALUE 0.
           05  END-OF-FILE             PIC XXX      VALUE 'NO'.
           05  COUNTY-POP              PIC 9(10)    VALUE 0.
           05  STATE-POP               PIC 9(12)    VALUE 0.
           05  TOTAL-POP               PIC 9(14)    VALUE 0.
           05  FEDERAL-FUNDS           PIC 9(12)    VALUE 0.
           05  TOTAL-FUNDS             PIC 9(14)    VALUE 0.
           05  STORED-COUNTY-CODE      PIC 99.
           05  STORED-STATE            PIC XX.
           05  C-STATE-CTR             PIC 99       VALUE 0.
           05  FIRST-IN-STATE          PIC XXX      VALUE 'YES'.
           05  FIRST-IN-COUNTY         PIC XXX      VALUE 'YES'.

       01  WORKING-POP-RECORD.
           05  REC-STATE               PIC XX.
           05  FILLER                  PIC X.
           05  REC-COUNTY-CODE         PIC 99.
           05  FILLER                  PIC X.
           05  REC-CITY                PIC X(20).
           05  FILLER                  PIC X(4).
           05  REC-POPULATION          PIC 9(8).

       01  TITLE-LINE.
           05  FILLER                  PIC X(5)     VALUE 'DATE'.
           05  FILLER                  PIC X        VALUE SPACES.
           05  O-MONTH                 PIC 99.
           05  FILLER                  PIC X        VALUE '/'.
           05  O-DAY                   PIC 99.
           05  FILLER                  PIC X        VALUE '/'.
           05  O-YEAR                  PIC 9(4).
           05  FILLER                  PIC X(42)    VALUE SPACES.
           05  FILLER                  PIC X(66)
               VALUE 'CLASSROOM HARMONY'.
           05  FILLER                  PIC X(5)     VALUE 'PAGE'.
           05  PRT-PAGE-CTR            PIC ZZ9.

       01  REPORT-LINE.
           05  FILLER                  PIC X(58)    VALUE SPACES.
           05  FILLER                  PIC X(17)
               VALUE 'POPULATION REPORT'.

       01  TITLE-LINE-2.
           05  FILLER                  PIC X(5)     VALUE 'DATE'.
           05  FILLER                  PIC X        VALUE SPACES.
           05  O-MONTH-2               PIC 99.
           05  FILLER                  PIC X        VALUE '/'.
           05  O-DAY-2                 PIC 99.
           05  FILLER                  PIC X        VALUE '/'.
           05  O-YEAR-2                PIC 9(4).
           05  FILLER                  PIC X(42)    VALUE SPACES.
           05  FILLER                  PIC X(66)
               VALUE 'CLASSROOM HARMONY'.

       01  REPORT-LINE-2.
           05  FILLER                  PIC X(57)    VALUE SPACES.
           05  FILLER                  PIC X(25)
               VALUE 'POPULATION REPORT SUMMARY'.

       01  COLUMN-HEADING1.
           05  FILLER                  PIC X(112)   VALUE SPACES.
           05  FILLER                  PIC X(7)     VALUE 'FEDERAL'.

       01  COLUMN-HEADING2.
           05  FILLER                  PIC X(28)    VALUE SPACES.
           05  FILLER                  PIC X(12)    VALUE 'STATE'.
           05  FILLER                  PIC X(14)    VALUE 'COUNTY'.
           05  FILLER                  PIC X(30)    VALUE 'CITY'.
           05  FILLER                  PIC X(29)    VALUE 'POPULATION'.
           05  FILLER                  PIC X(5)     VALUE 'FUNDS'.

       01  DETAIL-LINE.
           05  FILLER                  PIC X(30)    VALUE SPACES.
           05  PRT-STATE               PIC XX.
           05  FILLER                  PIC X(10)    VALUE SPACES.
           05  PRT-COUNTY-CODE         PIC XX.
           05  FILLER                  PIC X(10)    VALUE SPACES.
           05  PRT-CITY                PIC X(20).
           05  FILLER                  PIC X(10)    VALUE SPACES.
           05  PRT-POPULATION          PIC ZZ,ZZZ,ZZ9.
           05  FILLER                  PIC XX       VALUE SPACES.
           05  PRT-FLAG                PIC XXX.

       01  COUNTY-SUBTOTAL-LINE.
           05  FILLER                  PIC X(58)    VALUE SPACES.
           05  PRT-STORED-COUNTY       PIC 99.
           05  FILLER                  PIC X(21)
               VALUE ' COUNTY SUBTOTAL -'.
           05  PRT-COUNTY-POP          PIC Z,ZZZ,ZZZ,ZZ9.

       01  STATE-TOTAL-LINE.
           05  FILLER                  PIC X(62)    VALUE SPACES.
           05  PRT-STORED-STATE        PIC XX.
           05  FILLER                  PIC X(15)
               VALUE ' STATE TOTAL -'.
           05  PRT-STATE-POP           PIC ZZZ,ZZZ,ZZZ,ZZ9.
           05  FILLER                  PIC X(10)    VALUE SPACES.
           05  PRT-FEDERAL-FUNDS       PIC ZZZ,ZZZ,ZZZ,ZZ9.

       01  FINAL-TOTAL-LINE.
           05  FILLER                  PIC X(20)    VALUE SPACES.
           05  FILLER                  PIC X(16)
               VALUE 'TOTAL RECORDS -'.
           05  PRT-REC-CTR             PIC ZZ9.
           05  FILLER                  PIC X(5)     VALUE SPACES.
           05  FILLER                  PIC X(15)
               VALUE 'TOTAL STATES -'.
           05  PRT-STATE-CTR           PIC ZZ9.
           05  FILLER                  PIC X(5)     VALUE SPACES.
           05  FILLER                  PIC X(32)
               VALUE 'CLASSROOM HARMONY FINAL TOTALS -'.
           05  PRT-TOTAL-POP           PIC ZZ,ZZZ,ZZZ,ZZZ,ZZ9.
           05  FILLER                  PIC X(6)     VALUE SPACES.
           05  PRT-TOTAL-FUNDS         PIC $$$,$$$,$$$,$$$,$$9.

       01  ERROR-LINE.
           05  FILLER                  PIC X(46)    VALUE SPACES.
           05  FILLER                  PIC X(39)
               VALUE 'THERE ARE NO RECORDS IN POPULATION FILE'.

       PROCEDURE DIVISION.

       L1-CONTROL.
           PERFORM L2-INITIALIZE.
           PERFORM L2-DETAIL-PROCESS
               UNTIL END-OF-FILE EQUAL 'YES'.

           IF RECORD-CTR GREATER 0
               PERFORM L3-COUNTY-SUBTOTAL
               PERFORM L3-STATE-TOTALS
               PERFORM L2-FINAL-TOTALS
           ELSE
               PERFORM L2-NO-REC-ERROR.

           PERFORM L2-CLOSING.
           STOP RUN.

       L2-INITIALIZE.
           OPEN INPUT POP-FILE.
           OPEN OUTPUT REPORT-FILE.
           OPEN OUTPUT REPORT-FILE-2.
           MOVE FUNCTION CURRENT-DATE TO CURRENT-DATE.
           MOVE I-YEAR  TO O-YEAR.
           MOVE I-MONTH TO O-MONTH.
           MOVE I-DAY   TO O-DAY.
           MOVE I-YEAR  TO O-YEAR-2.
           MOVE I-MONTH TO O-MONTH-2.
           MOVE I-DAY   TO O-DAY-2.
           PERFORM L9-HEADINGS.
           PERFORM L9-SECOND-REPORT.
           READ POP-FILE INTO WORKING-POP-RECORD
               AT END
                   MOVE 'YES' TO END-OF-FILE.

           IF END-OF-FILE EQUAL 'NO'
               MOVE REC-COUNTY-CODE TO STORED-COUNTY-CODE
               MOVE REC-STATE TO STORED-STATE.

       L2-DETAIL-PROCESS.
           IF REC-STATE NOT EQUAL STORED-STATE
               PERFORM L3-COUNTY-SUBTOTAL
               PERFORM L3-STATE-TOTALS
               MOVE 'YES' TO FIRST-IN-STATE
               MOVE 'YES' TO FIRST-IN-COUNTY.

           IF REC-COUNTY-CODE NOT EQUAL STORED-COUNTY-CODE
               PERFORM L3-COUNTY-SUBTOTAL
               MOVE 'YES' TO FIRST-IN-COUNTY.

           PERFORM L3-DETAIL-CALCS.
           PERFORM L3-DETAIL-MOVES.
           WRITE PRINT-RECORD FROM DETAIL-LINE
               AFTER ADVANCING 1 LINE
                   AT EOP
                       PERFORM L9-HEADINGS.
           READ POP-FILE INTO WORKING-POP-RECORD
               AT END
                   MOVE 'YES' TO END-OF-FILE.

       L2-NO-REC-ERROR.
           WRITE PRINT-RECORD FROM ERROR-LINE
               AFTER ADVANCING 3 LINES.

       L2-FINAL-TOTALS.
           MOVE RECORD-CTR TO PRT-REC-CTR.
           MOVE C-STATE-CTR TO PRT-STATE-CTR.
           MOVE TOTAL-POP TO PRT-TOTAL-POP.
           MOVE TOTAL-FUNDS TO PRT-TOTAL-FUNDS.
           WRITE PRINT-RECORD FROM FINAL-TOTAL-LINE
               AFTER ADVANCING 1 LINE.
           WRITE PRINT-RECORD-2 FROM FINAL-TOTAL-LINE
               AFTER ADVANCING 1 LINE.

       L2-CLOSING.
           CLOSE POP-FILE.
           CLOSE REPORT-FILE.
           CLOSE REPORT-FILE-2.

       L3-DETAIL-CALCS.
           ADD 1 TO RECORD-CTR.
           ADD REC-POPULATION TO COUNTY-POP.

       L3-DETAIL-MOVES.
           IF FIRST-IN-STATE EQUAL 'YES'
               MOVE REC-STATE TO PRT-STATE
               MOVE 'NO' TO FIRST-IN-STATE
           ELSE
               MOVE SPACES TO PRT-STATE.

           IF FIRST-IN-COUNTY EQUAL 'YES'
               MOVE REC-COUNTY-CODE TO PRT-COUNTY-CODE
               MOVE 'NO' TO FIRST-IN-COUNTY
           ELSE
               MOVE SPACES TO PRT-COUNTY-CODE.

           MOVE REC-CITY TO PRT-CITY.
           MOVE REC-POPULATION TO PRT-POPULATION.

           IF REC-POPULATION GREATER 500000
               MOVE '***' TO PRT-FLAG
           ELSE
               MOVE SPACES TO PRT-FLAG.

       L3-COUNTY-SUBTOTAL.
           ADD COUNTY-POP TO STATE-POP.
           MOVE STORED-COUNTY-CODE TO PRT-STORED-COUNTY.
           MOVE COUNTY-POP TO PRT-COUNTY-POP.
           WRITE PRINT-RECORD FROM COUNTY-SUBTOTAL-LINE
               AFTER ADVANCING 2 LINES
                   AT EOP
                       PERFORM L9-HEADINGS.
           WRITE PRINT-RECORD FROM SPACES
               AFTER ADVANCING 1 LINE
                   AT EOP
                       PERFORM L9-HEADINGS.
           MULTIPLY 0 BY COUNTY-POP.
           MOVE REC-COUNTY-CODE TO STORED-COUNTY-CODE.

       L3-STATE-TOTALS.
           ADD 1 TO C-STATE-CTR.
           ADD STATE-POP TO TOTAL-POP.
           MULTIPLY 0.28 BY STATE-POP GIVING FEDERAL-FUNDS.

           IF STATE-POP LESS 200000
               ADD 150000 TO FEDERAL-FUNDS
           ELSE
               IF STATE-POP GREATER 1000000
                   SUBTRACT 150000 FROM FEDERAL-FUNDS.

           MOVE STORED-STATE TO PRT-STORED-STATE.
           MOVE STATE-POP TO PRT-STATE-POP.
           MOVE FEDERAL-FUNDS TO PRT-FEDERAL-FUNDS.
           WRITE PRINT-RECORD FROM STATE-TOTAL-LINE
               AFTER ADVANCING 1 LINE
                   AT EOP
                       PERFORM L9-HEADINGS.
           WRITE PRINT-RECORD FROM SPACES
               AFTER ADVANCING 1 LINE
                   AT EOP
                       PERFORM L9-HEADINGS.
           WRITE PRINT-RECORD-2 FROM STATE-TOTAL-LINE
               AFTER ADVANCING 1 LINE.
           WRITE PRINT-RECORD-2 FROM SPACES
               AFTER ADVANCING 1 LINE.
           ADD FEDERAL-FUNDS TO TOTAL-FUNDS.
           MULTIPLY 0 BY STATE-POP.
           MOVE REC-STATE TO STORED-STATE.

       L9-HEADINGS.
           ADD 1 TO PAGE-CTR.
           MOVE PAGE-CTR TO PRT-PAGE-CTR.
           WRITE PRINT-RECORD FROM TITLE-LINE
               AFTER ADVANCING PAGE.
           WRITE PRINT-RECORD FROM REPORT-LINE
               AFTER ADVANCING 1 LINE.
           WRITE PRINT-RECORD FROM COLUMN-HEADING1
               AFTER ADVANCING 2 LINES.
           WRITE PRINT-RECORD FROM COLUMN-HEADING2
               AFTER ADVANCING 1 LINE.
           WRITE PRINT-RECORD FROM SPACES
               AFTER ADVANCING 1 LINE.

       L9-SECOND-REPORT.
           WRITE PRINT-RECORD-2 FROM TITLE-LINE-2
               AFTER ADVANCING PAGE.
           WRITE PRINT-RECORD-2 FROM REPORT-LINE-2
               AFTER ADVANCING 1 LINE.
           WRITE PRINT-RECORD-2 FROM SPACES
               AFTER ADVANCING 1 LINE.