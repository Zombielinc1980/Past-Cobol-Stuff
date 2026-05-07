       IDENTIFICATION DIVISION.
       PROGRAM-ID. CBLLMG06.
       AUTHOR. LINCOLN GILBERT.
       DATE-WRITTEN. 4/30/2026.
       DATE-COMPILED.
      *******************************************************************
      *THIS PROGRAM WILL READ SALESMAN DATA AND PRINT OUT 2 REPORTS IN 1
      *REPORT FILE GIVING SALES DATA FOR THE DAYS OF THE WEEK AND FOR
      *THE DIFFERENT FURNITURE TYPES 
      *******************************************************************

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

       SELECT EMPLOYEE-REC
           ASSIGN TO "C:/COBOL/FURN.DAT"
           ORGANIZATION IS LINE SEQUENTIAL.

       SELECT WORK-REPORT
           ASSIGN TO "C:/COBOL/CBLSMRY.PRT"
           ORGANIZATION IS RECORD SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.

       FD EMPLOYEE-REC
           LABEL RECORD IS STANDARD
           DATA RECORD IS EMP-REC
           RECORD CONTAINS 42 CHARACTERS.

       01  EMP-REC.
             05	ST-SLM-NUM		    PIC 99.
		     05	ST-DAY			    PIC 9.
		     05	ST-AMOUNT			PIC S9(5)V99.
		     05	ST-FUR-CODE		    PIC 9.
		     05	ST-SALES-DATE		PIC 9(6).	
       		 05	ST-SLM-NAME		    PIC X(25).


       FD WORK-REPORT
           LABEL RECORD IS OMITTED
           DATA RECORD IS PRTLINE
           RECORD CONTAINS 132 CHARACTERS
           LINAGE IS 60 WITH FOOTING AT 55.

       01  PRTLINE         PIC X(132).



       WORKING-STORAGE SECTION.

       01 CURRENT-DATE-AND-TIME.
           05    I-CURRENT-DATE.
               10 I-YEAR       PIC 9(4).
               10 I-MONTH      PIC 99.
               10 I-DAY        PIC 99.
           05    I-TIME        PIC X(11).

       01  WORK-AREA.
           05  C-PCTR          PIC 999     VALUE ZEROS.
           05  MORE-RECS       PIC XXX     VALUE "NO".
           05  SUB1            PIC 99      VALUE ZEROS.
           05  SUB2            PIC 99      VALUE ZEROS.

       
       01  EMPLOYEE-TABLE.
           05 SLSMEN-ENTRY OCCURS 16 TIMES.
               10 SLM-NAME     PIC X(25).
               10 DAY-AMOUNT OCCURS 8 TIMES PIC 9(7)V99.


        01  FURNITURE-TABLE.
           05  FURN-ENTRY OCCURS 9 TIMES.
               10  FURN-NAME   PIC X(22).
       01  FURN-NAME-VALUES.
           05  FILLER  PIC X(22)   VALUE "SOFAS/LOVESEATS".
           05  FILLER  PIC X(22)   VALUE "CHAIRS".
           05  FILLER  PIC X(22)   VALUE "COFFEE/END TABLES".
           05  FILLER  PIC X(22)   VALUE "DINING ROOM TABLES".
           05  FILLER  PIC X(22)   VALUE "DINING ROOM CHAIRS".
           05  FILLER  PIC X(22)   VALUE "HUTCHES/CURIO CABINETS".
           05  FILLER  PIC X(22)   VALUE "LAMPS".
           05  FILLER  PIC X(22)   VALUE "MATTRESS/BOX SPRINGS".
           05  FILLER  PIC X(22)   VALUE "BEDROOM FURNITURE".

       01  FURN-TOT-TABLE.
           05  FURN-TOT OCCURS 9 TIMES   PIC 9(8)V99.


       01  COMPANY-TITLE-LINE-1.
           05  FILLER          PIC X(5)    VALUE 'DATE:'.
           05  FILLER          PIC X       VALUE SPACES.
           05  O-MONTH         PIC 99.
           05  FILLER          PIC X       VALUE '/'.
           05  O-DAY           PIC 99.
           05  FILLER          PIC X       VALUE'/'.
           05  O-YEAR          PIC 9(4).
           05  FILLER          PIC X(36)   VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "JUST".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "FITS".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "FURNITURE".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(8)    VALUE "EMPORIUM".
           05  FILLER          PIC X(44)   VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "PAGE:".
           05  FILLER          PIC X       VALUE SPACES.
           05  O-PCTR          PIC Z9.

       01  COMPANY-TITLE-LINE-2.
           05  FILLER          PIC X(58)   VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "FURNITURE".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "REPORT".
           05  FILLER          PIC X(58)   VALUE SPACES.

       01  DETAIL-HEADING-1.
           05  FILLER          PIC X(33)   VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "FURNITURE".
           05  FILLER          PIC X(49)   VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "FURNITURE".
           05  FILLER          PIC X(32)   VALUE SPACES.

       01  DETAIL-HEADING-2.
           05  FILLER          PIC X(33)   VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "TYPE".
           05  FILLER          PIC X(53)   VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "TYPE".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "TOTAL".
           05  FILLER          PIC X(32)   VALUE SPACES.

       01  COMPANY-TITLE-LINE-3.
           05  FILLER          PIC X(56)   VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "WEEKLY".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "SALES".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "REPORT".
           05  FILLER          PIC X(57)   VALUE SPACES.

       01  DETAIL-HEADING-3.
           05  FILLER          PIC X(11)   VALUE "SALESPERSON".
           05  FILLER          PIC X(21)   VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "SUNDAY".
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "MONDAY".
           05  FILLER          PIC X(6)    VALUE SPACES.
           05  FILLER          PIC X(7)    VALUE "TUESDAY".
           05  FILLER          PIC X(4)    VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "WEDNESDAY".
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  FILLER          PIC X(8)    VALUE "THURSDAY".
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "FRIDAY".
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  FILLER          PIC X(8)    VALUE "SATURDAY".
           05  FILLER          PIC X(10)   VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "WEEKLY".

       01  DETAIL-HEADING-4.
           05  FILLER          PIC XXX     VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "NAME".
           05  FILLER          PIC X(119)  VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "TOTALS".

       01  DIVIDER-LINE.
           05  FILLER          PIC X(132)  VALUE ALL "-".

       01  DETAIL-LINE-1.
           05  O-SL-PRS-NAME       PIC X(25).
           05  FILLER              PIC XXX     VALUE SPACES.
           05  O-DAY-OUT OCCURS 7 TIMES.
               10  O-DAY-TOTAL-AMT PIC ZZZ,ZZZ.99.
               10  FILLER          PIC XXX     VALUE SPACES.
           05  O-WEEKLY-TOTALS     PIC ZZ,ZZZ,ZZZ.99.

       01  WEEKLY-GRANDTOTALS.
           05  FILLER              PIC X(5)    VALUE "GRAND".
           05  FILLER              PIC X       VALUE SPACES.
           05  FILLER              PIC X(7)    VALUE "TOTALS:".
           05  FILLER              PIC X(11)   VALUE SPACES.
           05  O-SUN-GR-TOTALS     PIC $$$,$$$,$$$.99.
           05  FILLER              PIC X(12)   VALUE SPACES.
           05  O-TUES-GR-TOTALS    PIC $$$,$$$,$$$.99.
           05  FILLER              PIC X(12)   VALUE SPACES.
           05  O-THUR-GR-TOTALS    PIC $$$,$$$,$$$.99.
           05  FILLER              PIC X(12)   VALUE SPACES.
           05  O-SAT-GR-TOTALS     PIC $$$,$$$,$$$.99.
           05  FILLER              PIC X(16).

       01  WEEKLY-GRANDTOTALS-2.
           05  FILLER              PIC X(37)   VALUE SPACES.
           05  O-MON-GR-TOTALS     PIC $$$,$$$,$$$.99.
           05  FILLER              PIC X(12)   VALUE SPACES.
           05  O-WED-GR-TOTALS     PIC $$$,$$$,$$$.99.
           05  FILLER              PIC X(12)   VALUE SPACES.
           05  O-FRI-GR-TOTALS     PIC $$$,$$$,$$$.99.
           05  FILLER              PIC X(12)   VALUE SPACES.
           05  O-WEEKLY-GR-TOTALS  PIC $$,$$$,$$$,$$$.99.

       01  FURNITURE-TYPE.
           05  FILLER              PIC X(33)   VALUE SPACES.
           05  O-FURNITURE-TYPE    PIC X(22).
           05  FILLER              PIC X(32)   VALUE SPACES.
           05  O-FURNITURE-TOTAL   PIC ZZ,ZZZ,ZZZ.99.
           05  FILLER              PIC X(32)   VALUE SPACES.

       01  FURNITURE-GRAND-TOTALS.
           05  FILLER              PIC X(33)   VALUE SPACES.
           05  FILLER              PIC X(9)    VALUE "FURNITURE".
           05  FILLER              PIC X       VALUE SPACES.
           05  FILLER              PIC X(5)    VALUE "GRAND".
           05  FILLER              PIC X       VALUE SPACES.
           05  FILLER              PIC X(5)    VALUE "TOTAL".
           05  FILLER              PIC X(29)   VALUE SPACES.
           05  O-FURN-GR-TOTALS    PIC $$,$$$,$$$,$$$.99.
           05  FILLER              PIC X(32)   VALUE SPACES.



       PROCEDURE DIVISION.
          
       0000-MAIN.
           PERFORM 1000-INIT.
           PERFORM 2000-MAINLINE
               UNTIL MORE-RECS = "YES".
           PERFORM 3000-CLOSING.
           STOP RUN.

       1000-INIT.
           OPEN INPUT EMPLOYEE-REC.
           OPEN OUTPUT WORK-REPORT.
           MOVE FUNCTION CURRENT-DATE TO CURRENT-DATE-AND-TIME.
           MOVE I-YEAR  TO O-YEAR.
           MOVE I-MONTH TO O-MONTH.
           MOVE I-DAY   TO O-DAY.
           INITIALIZE EMPLOYEE-TABLE.
           INITIALIZE FURN-TOT-TABLE.
           MOVE FURN-NAME-VALUES TO FURNITURE-TABLE.
           PERFORM 9100-READ.

       2000-MAINLINE.
           PERFORM 2100-CALCS.
           PERFORM 9100-READ.

       2100-CALCS.
           ADD ST-AMOUNT TO DAY-AMOUNT(ST-SLM-NUM, ST-DAY).
           ADD ST-AMOUNT TO DAY-AMOUNT(16, ST-DAY).
           ADD ST-AMOUNT TO FURN-TOT(ST-FUR-CODE).
           MOVE ST-SLM-NAME TO SLM-NAME(ST-SLM-NUM).

       3000-CLOSING.
           PERFORM VARYING SUB1 FROM 1 BY 1 UNTIL SUB1 > 16
               PERFORM VARYING SUB2 FROM 1 BY 1 UNTIL SUB2 > 7
                   ADD DAY-AMOUNT(SUB1, SUB2) TO DAY-AMOUNT(SUB1, 8).
           PERFORM 4000-WEEKLY-REPORT.
           PERFORM 5000-FURN-REPORT.
           CLOSE EMPLOYEE-REC.
           CLOSE WORK-REPORT.

       4000-WEEKLY-REPORT.
           PERFORM 9200-WEEKLY-HDGS.
           PERFORM VARYING SUB1 FROM 1 BY 1 UNTIL SUB1 > 15
               IF DAY-AMOUNT(SUB1, 8) > ZERO
                   PERFORM 4100-WEEKLY-DETAIL.
           PERFORM 4200-WEEKLY-TOTALS.

       4100-WEEKLY-DETAIL.
           MOVE SLM-NAME(SUB1)     TO O-SL-PRS-NAME.
           PERFORM VARYING SUB2 FROM 1 BY 1 UNTIL SUB2 > 7
               MOVE DAY-AMOUNT(SUB1, SUB2) TO O-DAY-TOTAL-AMT(SUB2)
           END-PERFORM.
           MOVE DAY-AMOUNT(SUB1, 8) TO O-WEEKLY-TOTALS.
           WRITE PRTLINE FROM DETAIL-LINE-1 AFTER ADVANCING 1 LINE
               AT EOP PERFORM 9200-WEEKLY-HDGS.

       4200-WEEKLY-TOTALS.
           MOVE DAY-AMOUNT(16, 1,) TO O-SUN-GR-TOTALS.
           MOVE DAY-AMOUNT(16, 3) TO O-TUES-GR-TOTALS.
           MOVE DAY-AMOUNT(16, 5) TO O-THUR-GR-TOTALS.
           MOVE DAY-AMOUNT (16, 7) TO O-SAT-GR-TOTALS.
           WRITE PRTLINE FROM DIVIDER-LINE
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM WEEKLY-GRANDTOTALS
               AFTER ADVANCING 2 LINES.
           MOVE DAY-AMOUNT(16, 2) TO O-MON-GR-TOTALS.
           MOVE DAY-AMOUNT(16, 4) TO O-WED-GR-TOTALS.
           MOVE DAY-AMOUNT(16, 6) TO O-FRI-GR-TOTALS.
           MOVE DAY-AMOUNT(16, 8) TO O-WEEKLY-GR-TOTALS.
           WRITE PRTLINE FROM WEEKLY-GRANDTOTALS-2
               AFTER ADVANCING 1 LINE.

       5000-FURN-REPORT.
           PERFORM 9300-FURN-HDGS.
           PERFORM VARYING SUB1 FROM 1 BY 1 UNTIL SUB1 > 9
               PERFORM 5100-FURN-DETAIL.
           MOVE DAY-AMOUNT(16, 8) TO O-FURN-GR-TOTALS.
           WRITE PRTLINE FROM DIVIDER-LINE
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM FURNITURE-GRAND-TOTALS
               AFTER ADVANCING 2 LINES.

       5100-FURN-DETAIL.
           MOVE FURN-NAME(SUB1)    TO O-FURNITURE-TYPE.
           MOVE FURN-TOT(SUB1)     TO O-FURNITURE-TOTAL.
           WRITE PRTLINE FROM FURNITURE-TYPE
               AFTER ADVANCING 1 LINE.

       9100-READ.
           READ EMPLOYEE-REC
               AT END
                   MOVE 'YES' TO MORE-RECS.

       9200-WEEKLY-HDGS.
           ADD 1 TO C-PCTR.
           MOVE C-PCTR TO O-PCTR.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE-1
               AFTER ADVANCING PAGE.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE-3
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM DETAIL-HEADING-3
               AFTER ADVANCING 2 LINES.
           WRITE PRTLINE FROM DETAIL-HEADING-4
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM DIVIDER-LINE
               AFTER ADVANCING 1 LINE.

       9300-FURN-HDGS.
           ADD 1 TO C-PCTR.
           MOVE C-PCTR TO O-PCTR.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE-1
               AFTER ADVANCING PAGE.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE-2
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM DETAIL-HEADING-1
               AFTER ADVANCING 2 LINES.
           WRITE PRTLINE FROM DETAIL-HEADING-2
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM DIVIDER-LINE
               AFTER ADVANCING 1 LINE.