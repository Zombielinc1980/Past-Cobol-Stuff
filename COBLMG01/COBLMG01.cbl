       IDENTIFICATION DIVISION.
       PROGRAM-ID. COBLMG01.
       AUTHOR. LINCOLN GILBERT.
       DATE-WRITTEN. 2/23/2026.
       DATE-COMPILED.





       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

           SELECT BOARD-RECORDS
               ASSIGN TO INPUT-FILE
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT BOARD-REPORT
               ASSIGN TO OUTPUT-FILE1
               ORGANIZATION IS RECORD SEQUENTIAL.

           SELECT BOARD-REPORT-2
               ASSIGN TO OUTPUT-FILE2
               ORGANIZATION IS RECORD SEQUENTIAL.
           

       DATA DIVISION.
       FILE SECTION.

       FD BOARD-RECORDS
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 16 CHARACTERS
           DATA RECORD IS I-WAKEBOARD.

       01  I-WAKEBOARD.
           05  I-UPC           PIC X(12).
           05  I-BOARD         PIC 99.
           05  I-LENGTH        PIC XX.

       FD BOARD-REPORT
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS PRTLINE
           LINAGE IS 60 WITH FOOTING AT 55.

       01  PRTLINE             PIC X(132). 

       FD BOARD-REPORT-2
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS PRTLINE
           LINAGE IS 60 WITH FOOTING AT 55.
	
	   01  OTHER-PRTLINE             PIC X(132).


       WORKING-STORAGE SECTION.

       01  WORK-AREA.
           05      MORE-RECS      PIC XXX     VALUE SPACES.
           05      C-PCTR         PIC 99      VALUE 0.
           05      C-PCTR-2       PIC 99      VALUE 0.
           05      C-BOARD-COST   PIC 9(4)V99 VALUE 0.
           05      C-GRAND-TOTALS PIC 9(7)V99 VALUE 0.
           05      X              PIC 99      VALUE 0.
       
       77  INPUT-FILE             PIC X(50).
       77  OUTPUT-FILE1           PIC X(50).
       77  OUTPUT-FILE2           PIC X(50).

       01  BOARD-SIZES.
           05      FILLER      PIC X(9)    VALUE "1111117XS".
           05      FILLER      PIC X(9)    VALUE "2118123S".
           05      FILLER      PIC X(9)    VALUE "3124133M".
           05      FILLER      PIC X(9)    VALUE "4134141L".
           05      FILLER      PIC X(9)    VALUE "5142146XL".

       01  BOARD-TABLE REDEFINES BOARD-SIZES.
           05  BOARD           OCCURS 5 INDEXED BY A1.
               10  BOARD-ID    PIC 9.
               10  MEASURE1    PIC XXX.
               10  MEASURE2    PIC XXX.
               10  BOARD-SIGN  PIC XX.

       COPY "BASETABLE.CPY".

       01  ACCUMULATOR-TABLE.
           05  ACCUMULATED-TOTAL PIC 9(7)V99 OCCURS 18 TIMES.

       01  SIZE-COUNTER.
           05  BOARD-CTR           PIC 9(3)        OCCURS 5 TIMES.

       01 CURRENT-DATE-AND-TIME.
           05    I-DATE.
               10 I-YEAR       PIC 9(4).
               10 I-MONTH      PIC 99.
               10 I-DAY        PIC 99.
           05    I-TIME        PIC X(11).

       01 COMPANY-TITLE-LINE.
           05  FILLER          PIC X(5)    VALUE 'DATE:'.
           05  FILLER          PIC X       VALUE SPACES.
           05  O-MONTH         PIC 99.
           05  FILLER          PIC X       VALUE '/'.
           05  O-DAY           PIC 99.
           05  FILLER          PIC X       VALUE'/'.
           05  O-YEAR          PIC 9(4).
           05  FILLER          PIC X(39)   VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "LINCOLN'S".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "WAKEBOARD".
           05  FILLER          PIC X(50)   VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "PAGE:".
           05  FILLER          PIC X       VALUE SPACES.
           05  O-PCTR          PIC Z9.

       01 COMPANY-TITLE-LINE-2.
           05  FILLER          PIC X(8)    VALUE "CBLLMG01".
           05  FILLER          PIC X(52)   VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "SUPER".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "WATER".
           05  FILLER          PIC X(61)   VALUE SPACES.
           
       01  COMPANY-TITLE-LINE-3.
           05  FILLER          PIC X(63)   VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "STORE".
           05  FILLER          PIC X(64)   VALUE SPACES.

       01  COLUMN-HEADING.
           05  FILLER          PIC XX      VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "BOARD".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "NAME".
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "LENGTH".
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "UNIVERSAL".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(7)    VALUE "PRODUCT".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "CODE".
           05  FILLER          PIC X(6)    VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "PRICE".
           05  FILLER          PIC X(67)   VALUE SPACES.

       01  COLUMN-HEADING-2.
           05  FILLER          PIC XX      VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "BOARD".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "NUMBER".
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "BOARD".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "NAME".
           05  FILLER          PIC X(15)    VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "SALES".
           05  FILLER          PIC X(83)   VALUE SPACES.
           

       01  DETAIL-LINE.
           05  FILLER          PIC XX      VALUE SPACES.
           05  O-BOARD-NAME    PIC X(13).
           05  FILLER          PIC XXX      VALUE SPACES.
           05  O-SIZE          PIC X(7).
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC XX      VALUE "CM".
           05  FILLER          PIC X(8)    VALUE SPACES.
           05  O-UPC           PIC X(15).
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  O-PRICE         PIC $$$$.99.
           05  FILLER          PIC X(67)   VALUE SPACES.

       01  DETAIL-LINE-2.
           05  FILLER          PIC X(12)   VALUE SPACES.
           05  O-BOARD-NUM     PIC Z9.
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  O-BOARD-NAME-2  PIC X(13).
           05  FILLER          PIC X(4)    VALUE SPACES.
           05  O-BOARD-SALES   PIC $$,$$$,$$$.99.
           05  FILLER          PIC X(83)   VALUE SPACES.

       01  GRAND-TOTALS-HEADING.
           05  FILLER          PIC XX      VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "GRAND".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "TOTALS".
           05  FILLER          PIC X(118)  VALUE SPACES.

       01  GRAND-TOTALS-HEADING-2.
           05  FILLER          PIC XX      VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "SIZE".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "RANGE".
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "BOARD".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(7)    VALUE "COUNTER".
           05  FILLER          PIC X(100)  VALUE SPACES.

       01  GRAND-TOTALS.
           05  FILLER          PIC XXX     VALUE SPACES.
           05  O-GRAND-TOTALS  PIC $$$$,$$$.99.
           05  FILLER          PIC X(118)  VALUE SPACES.

       01  GRAND-TOTALS-2.
           05  FILLER          PIC XX      VALUE SPACES.
           05  O-SIZE-2        PIC X(7).
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC XX      VALUE "CM".
           05  FILLER          PIC X(17)   VALUE SPACES.
           05  O-BOARD-CTR     PIC ZZ9.
           05  FILLER          PIC X(100)  VALUE SPACES.



       PROCEDURE DIVISION.

       0000-MAIN.
           PERFORM 1000-INIT.
           PERFORM 2000-MAINLINE
               UNTIL MORE-RECS = "NO".
           PERFORM 3000-CLOSING.
           STOP RUN.

       1000-INIT.
           CALL "GETFILES" USING INPUT-FILE
                                 OUTPUT-FILE1
                                 OUTPUT-FILE2.                                                      
           OPEN INPUT BOARD-RECORDS.
           OPEN OUTPUT BOARD-REPORT.
           OPEN OUTPUT BOARD-REPORT-2.
           MOVE FUNCTION CURRENT-DATE TO CURRENT-DATE-AND-TIME.
           MOVE I-YEAR TO O-YEAR.
           MOVE I-MONTH TO O-MONTH.
           MOVE I-DAY TO O-DAY.
           PERFORM VARYING X FROM 1 BY 1
               UNTIL X > 18
                   MOVE 0 TO ACCUMULATED-TOTAL(X).
           PERFORM VARYING X FROM 1 BY 1
               UNTIL X > 5
                   MOVE 0 TO BOARD-CTR(X).
           PERFORM 9200-READ.
           PERFORM 9100-HEADINGS.
           
           

       2000-MAINLINE.
           PERFORM 2300-CALCS.
           PERFORM 2400-OUTPUT.
           PERFORM 9200-READ.

       3000-CLOSING.
           PERFORM 3100-GRANDTOTALS.
           CLOSE BOARD-RECORDS.
           CLOSE BOARD-REPORT.
           CLOSE BOARD-REPORT-2.

       2300-CALCS.
           MOVE BOARD-NAME(I-BOARD) TO O-BOARD-NAME.
           MOVE BOARD-PRICE(I-BOARD) TO C-BOARD-COST.
           ADD C-BOARD-COST TO ACCUMULATED-TOTAL(I-BOARD).
           ADD C-BOARD-COST TO C-GRAND-TOTALS.

           SET A1 TO 1.
           SEARCH BOARD
               WHEN BOARD-SIGN(A1) = I-LENGTH
                   STRING MEASURE1(A1)
                     "-" MEASURE2(A1)
                     INTO O-SIZE
                   ADD 1 TO BOARD-CTR(BOARD-ID(A1)).

       2400-OUTPUT.
           MOVE C-BOARD-COST TO O-PRICE.
           STRING I-UPC(1:2)
             "/" I-UPC(3:3)
             "-" I-UPC(6:3)
             "-" I-UPC(9:4)
             INTO O-UPC.
           WRITE PRTLINE FROM DETAIL-LINE
            AFTER ADVANCING 2 LINES. 



       9100-HEADINGS.
           ADD 1 TO C-PCTR.
           MOVE C-PCTR TO O-PCTR.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE
               AFTER ADVANCING PAGE.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE-2
               AFTER ADVANCING 1 LINES.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE-3
               AFTER ADVANCING 1 LINES.
           WRITE PRTLINE FROM COLUMN-HEADING
               AFTER ADVANCING 2 LINES.

       9300-HEADINGS2.
           ADD 1 TO C-PCTR-2.
           MOVE C-PCTR-2 TO O-PCTR.
           WRITE OTHER-PRTLINE FROM COMPANY-TITLE-LINE
               AFTER ADVANCING PAGE.
           WRITE OTHER-PRTLINE FROM COMPANY-TITLE-LINE-2
               AFTER ADVANCING 1 LINES.
           WRITE OTHER-PRTLINE FROM COMPANY-TITLE-LINE-3
               AFTER ADVANCING 1 LINES.
           WRITE OTHER-PRTLINE FROM COLUMN-HEADING-2
               AFTER ADVANCING 2 LINES.

       

       9200-READ.
           READ BOARD-RECORDS
               AT END
                   MOVE "NO" TO MORE-RECS.

           
       3100-GRANDTOTALS.
           MOVE C-GRAND-TOTALS TO O-GRAND-TOTALS.
           WRITE PRTLINE FROM GRAND-TOTALS-HEADING
               AFTER ADVANCING 4 LINES.
           WRITE PRTLINE FROM GRAND-TOTALS
               AFTER ADVANCING 2 LINES.
           PERFORM 9300-HEADINGS2.
           PERFORM VARYING X FROM 1 BY 1
               UNTIL X > 18
                   MOVE BOARD-NAME(X) TO O-BOARD-NAME-2
                   MOVE X TO O-BOARD-NUM
                   MOVE ACCUMULATED-TOTAL(X) TO O-BOARD-SALES
                   WRITE OTHER-PRTLINE FROM DETAIL-LINE-2
                       AFTER ADVANCING 2 LINES.
           WRITE OTHER-PRTLINE FROM GRAND-TOTALS-HEADING-2
               AFTER ADVANCING 4 LINES.
           PERFORM VARYING X FROM 1 BY 1
               UNTIL X > 5
                   STRING MEASURE1(X)
                     "-" MEASURE2(X)
                     INTO O-SIZE-2
                   MOVE BOARD-CTR(X) TO O-BOARD-CTR
                   WRITE OTHER-PRTLINE FROM GRAND-TOTALS-2
                       AFTER ADVANCING 2 LINES.
                   




          
