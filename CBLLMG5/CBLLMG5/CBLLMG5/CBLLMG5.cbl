       IDENTIFICATION DIVISION.
       PROGRAM-ID. CBLLMG5.
       AUTHOR. LINCOLN GILBERT.
       DATE-WRITTEN. 4/15/2026.
      *******************************************************************
      *THIS PROGRAM WILL UPDATE 2 INDEXED DAT FILES FROM A 3RD DAT FILE *
      *AND A REPORT WILL BE GENERATED AFTERWARDS AND NOW HAS A NEAT     *
      *LITTLE CONTROL BREAK THAT WAS SHOCKINGLY EASIER TO CODE THAN     *
      *ANTICIPATED                                                      *
      *******************************************************************
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       
       SELECT STUD-MAST
           ASSIGN TO "C:\COBOL\STUDMAST.DAT"
           ORGANIZATION IS INDEXED
           ACCESS MODE IS RANDOM
           RECORD KEY IS STUDENT-ID
           FILE STATUS IS STUD-STATUS.

       SELECT TRAN-FILE
               ASSIGN TO 'C:\COBOL\STCRTRAN.DAT'
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS TRAN-STATUS.

       SELECT COURSE-FILE
           ASSIGN TO 'C:\COBOL\STCOURSE.DAT'
           ORGANIZATION IS INDEXED
           ACCESS MODE IS DYNAMIC
           RECORD KEY IS C-KEY
           FILE STATUS IS COURSE-STATUS.

       SELECT STUDENT-COURSE
           ASSIGN TO "C:\COBOL\STDNCRS.PRT"
           ORGANIZATION IS LINE SEQUENTIAL.

           
       DATA DIVISION.
       FILE SECTION.

       FD TRAN-FILE
           LABEL RECORD IS STANDARD
           DATA RECORD IS TRAN-REC
           RECORD CONTAINS 92 CHARACTERS.
           COPY "TRANREC.CPY".

       FD STUD-MAST
           LABEL RECORD IS STANDARD
           DATA RECORD IS STUDENT-MAST
           RECORD CONTAINS 53 CHARACTERS.
           COPY "CBLSTUD.CPY".

       FD COURSE-FILE
           LABEL RECORD IS STANDARD
           DATA RECORD IS COURSE-MAST
           RECORD CONTAINS 54 CHARACTERS.
           COPY "CBLCRSE.CPY".

       FD STUDENT-COURSE
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS PRTLINE
           LINAGE IS 60 WITH FOOTING AT 55.

       01  PRTLINE         PIC X(132).

       

       WORKING-STORAGE SECTION.

       01 CURRENT-DATE-AND-TIME.
           05    I-CURRENT-DATE.
               10 I-YEAR       PIC 9(4).
               10 I-MONTH      PIC 99.
               10 I-DAY        PIC 99.
           05    I-TIME        PIC X(11).

       01  TRAN-STATUS              PIC XX      VALUE SPACES.
       01  STUD-STATUS              PIC XX      VALUE SPACES.
       01  COURSE-STATUS            PIC XX      VALUE SPACES.
           88  NOT-FOUND                        VALUE '23'.
       01  C-PCTR                   PIC 99      VALUE 0.
       01  C-TOT-CREDITS            PIC 999     VALUE 0.
       01  C-TOT-STUDENTS           PIC 999     VALUE 0.
       01  PREV-STUD-ID             PIC X(6)    VALUE SPACES.
       01  GPA-NUMERATOR            PIC 9(6)V99 VALUE 0.
       01  C-CALC-GPA               PIC 9V999   VALUE 0.
       


       01  MORE-RECS                PIC X(3)   VALUE "YES".
           88  MORE-TRANSACTIONS    VALUE 'YES'.
           88  NO-MORE-TRANSACTIONS VALUE 'NO'.

       01  COMPANY-TITLE-LINE.
           05  FILLER          PIC X(5)    VALUE 'DATE:'.
           05  FILLER          PIC X       VALUE SPACES.
           05  O-MONTH         PIC 99.
           05  FILLER          PIC X       VALUE '/'.
           05  O-DAY           PIC 99.
           05  FILLER          PIC X       VALUE'/'.
           05  O-YEAR          PIC 9(4).
           05  FILLER          PIC X(42)   VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "LINCOLN'S".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(7)    VALUE "STUDENT".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "COURSE".
           05  FILLER          PIC X(42)   VALUE SPACES.
           05  FILLER          PIC X(5)    VALUE "PAGE:".
           05  FILLER          PIC X       VALUE SPACES.
           05  O-PCTR          PIC Z9.
          
       01  COMPANY-TITLE-LINE-2.
           05  FILLER          PIC X(63)   VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "REPORT".
           05  FILLER          PIC X(63)   VALUE SPACES.

       01  COLUMN-HEADINGS.
           05  FILLER          PIC X(10)   VALUE "STUDENT ID".
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  FILLER          PIC X(12)   VALUE "STUDENT NAME".
           05  FILLER          PIC X(15)   VALUE SPACES.
           05  FILLER          PIC X(9)    VALUE "COURSE ID".
           05  FILLER          PIC X(12)   VALUE SPACES.
           05  FILLER          PIC X(11)   VALUE "COURSE NAME".
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  FILLER          PIC X(14)   VALUE "COURSE CREDITS".
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  FILLER          PIC X(10)   VALUE "COURSE GPA".
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  FILLER          PIC X(14)   VALUE "DATE COMPLETED".
           05  FILLER          PIC X(5)    VALUE SPACES.
     

       01  SUBTOTAL-HEADING-LINE.
           05  FILLER          PIC X(10)   VALUE "STUDENT ID".
           05  FILLER          PIC X(13)    VALUE SPACES.
           05  FILLER          PIC X(12)   VALUE "STUDENT NAME".
           05  FILLER          PIC X(16)   VALUE SPACES.
           05  FILLER          PIC X(20)   VALUE "TOTAL CREDITS EARNED".
           05  FILLER          PIC X(16)    VALUE SPACES.
           05  FILLER          PIC XXX     VALUE "GPA".
           05  FILLER          PIC X(42)   VALUE SPACES.

       01  DETAIL-LINE.
           05  O-STUD-ID-1     PIC X.
           05  FILLER          PIC X       VALUE '-'.
           05  O-STUD-ID-2     PIC X(4).
           05  FILLER          PIC X       VALUE '-'.
           05  O-STUD-ID-3     PIC X.
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  O-DET-LNAME     PIC X(15).
           05  FILLER          PIC XX      VALUE ', '.
           05  O-DET-FNAME     PIC X(10).
           05  FILLER          PIC X       VALUE SPACES.
           05  O-DET-INIT      PIC X.
           05  FILLER          PIC X       VALUE '.'.
           05  FILLER          PIC X(4)    VALUE SPACES.
           05  O-COURSE-ID     PIC X(10).
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  O-COURSE-NAME   PIC X(20).
           05  FILLER          PIC X(3)    VALUE SPACES.
           05  O-COURSE-CRED   PIC ZZ9.
           05  FILLER          PIC X(8)    VALUE SPACES.
           05  O-COURSE-GPA    PIC 9.999.
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  O-TERM-COMP     PIC XX.
           05  FILLER          PIC X       VALUE '/'.
           05  O-YEAR-COMP     PIC 9(4).
           05  FILLER          PIC X(15)   VALUE SPACES.
           

       01  SUBTOTAL-DETAIL-LINE.
           05  O-STUD-ID-1     PIC X.
           05  FILLER          PIC X       VALUE '-'.
           05  O-STUD-ID-2     PIC X(4).
           05  FILLER          PIC X       VALUE '-'.
           05  O-STUD-ID-3     PIC X.
           05  FILLER          PIC X(7)    VALUE SPACES.
           05  O-SUB-LNAME     PIC X(15).
           05  FILLER          PIC XX      VALUE ', '.
           05  O-SUB-FNAME     PIC X(10).
           05  FILLER          PIC X       VALUE SPACES.
           05  O-SUB-INIT      PIC X.
           05  FILLER          PIC X       VALUE '.'.
           05  FILLER          PIC X(16)   VALUE SPACES.
           05  O-TOT-CREDITS   PIC ZZ9.
           05  FILLER          PIC X(22)   VALUE SPACES.
           05  O-SUB-GPA       PIC 9.999.
           05  FILLER          PIC X(36)   VALUE SPACES.

       01  TOTAL-LINE.
           05  FILLER          PIC X(5)    VALUE SPACES.
           05  FILLER          PIC X(26)   VALUE
                               'TOTAL NUMBER OF STUDENTS:'.
           05  FILLER          PIC X(3)    VALUE SPACES.
           05  O-TOT-STUDENTS  PIC ZZZ9.
           05  FILLER          PIC X(94)   VALUE SPACES.

       01  DIVIDER.
           05  FILLER          PIC X(15)   VALUE "---------------".
           05  FILLER          PIC X(117)  VALUE SPACES.




       PROCEDURE DIVISION.
       

       0000-MAIN.
           PERFORM 1000-OPEN-FILES.
           PERFORM 9100-READ.
           
           PERFORM 2000-PROCESS-TRANSACTIONS
               UNTIL NO-MORE-TRANSACTIONS.
           PERFORM 1200-CLOSE-FILES.
           PERFORM 0100-DATE-AND-TIME.
           OPEN OUTPUT STUDENT-COURSE.
           MOVE 'YES' TO MORE-RECS.
           PERFORM 2240-MINOR-BREAK.
           CLOSE STUDENT-COURSE.
           STOP RUN.

       0100-DATE-AND-TIME.
           MOVE FUNCTION CURRENT-DATE TO CURRENT-DATE-AND-TIME.
           MOVE I-YEAR  TO O-YEAR.
           MOVE I-MONTH TO O-MONTH.
           MOVE I-DAY   TO O-DAY.


       1000-OPEN-FILES.
           OPEN INPUT TRAN-FILE.
           OPEN I-O STUD-MAST.
           OPEN I-O COURSE-FILE.


       1200-CLOSE-FILES.
           CLOSE TRAN-FILE
                 STUD-MAST
                 COURSE-FILE.



       2000-PROCESS-TRANSACTIONS.
           PERFORM 2100-UPDATE-STUD-MAST.
           PERFORM 9100-READ.



       2100-UPDATE-STUD-MAST.
           MOVE TRAN-STUD-ID TO STUDENT-ID.

           READ STUD-MAST
               INVALID KEY
                   DISPLAY 'ERROR: STUDENT ID NOT FOUND - ID:'
                           TRAN-STUD-ID
               NOT INVALID KEY
                   PERFORM 2110-COMPLETE-UPDATE-TO-MAST.


       2110-COMPLETE-UPDATE-TO-MAST.
           MOVE TRAN-LNAME TO STUDENT-LNAME
           MOVE TRAN-FNAME TO STUDENT-FNAME
           MOVE TRAN-INIT TO STUDENT-INIT
           REWRITE STUDENT-MAST
               INVALID KEY
                   DISPLAY 'ERROR: REWRITE FAILED - ID:'
                       STUDENT-ID
               NOT INVALID KEY
                   PERFORM 2200-UPDATE-STCOURSE.

       2200-UPDATE-STCOURSE.
           MOVE TRAN-STUD-ID TO C-STUDENT-ID.
           MOVE TRAN-COURSE-NO TO C-COURSE-ID.

           READ COURSE-FILE
               INVALID KEY
                   IF NOT-FOUND
                      PERFORM 2210-ADD-COURSE-RECORD
                   ELSE 
                       DISPLAY 'UNDETERMINED ERROR - ID: '
                           STUDENT-ID ' KEY: ' C-KEY
               NOT INVALID KEY
                   IF TRAN-YEAR = 0
                       PERFORM 2220-DELETE-COURSE-RECORD
                   ELSE
                       PERFORM 2230-UPDATE-RECORD.

       

       2210-ADD-COURSE-RECORD.
           MOVE TRAN-STUD-ID TO C-STUDENT-ID.
           MOVE TRAN-COURSE-NO TO C-COURSE-ID.
           MOVE TRAN-COURSE-NAME TO C-COURSE-NAME.
           MOVE TRAN-COURSE-CREDITS TO C-COURSE-CREDITS.
           MOVE TRAN-COURSE-GPA TO C-COURSE-GPA.
           MOVE TRAN-TERM TO C-TERM-COMPLETED.
           MOVE TRAN-YEAR TO C-YEAR-COMPLETED.

           WRITE COURSE-MAST
               INVALID KEY
                   DISPLAY 'ERROR: WRITE FAILED - COURSE: '
                           C-COURSE-ID ' STUDENT: ' C-STUDENT-ID.


       2220-DELETE-COURSE-RECORD.
           DELETE COURSE-FILE RECORD
               INVALID KEY
                       DISPLAY 'ERROR: DELETE FAILED - COURSE: '
                               C-COURSE-ID ' STUDENT: ' C-STUDENT-ID.

       2230-UPDATE-RECORD.
           MOVE TRAN-TERM TO C-TERM-COMPLETED.
           MOVE TRAN-YEAR TO C-YEAR-COMPLETED.
           MOVE TRAN-COURSE-GPA TO C-COURSE-GPA.
           REWRITE COURSE-MAST
               INVALID KEY
                   DISPLAY 'ERROR: REWRITE FAILED - COURSE: '
                           C-COURSE-ID ' STUDENT: ' C-STUDENT-ID.

       2240-MINOR-BREAK.
           OPEN INPUT COURSE-FILE.
           OPEN INPUT STUD-MAST.
           PERFORM 9300-HEADINGS.
           MOVE LOW-VALUES TO C-KEY
           START COURSE-FILE KEY >= C-KEY
               INVALID KEY
                   DISPLAY 'ERROR: COULD NOT START COURSE FILE'.
           PERFORM 9200-READ-COURSE-FILE.
           PERFORM 3000-PROCESS-COURSE
               UNTIL NO-MORE-TRANSACTIONS.
           PERFORM 3200-SUBTOTAL-BREAK.
           PERFORM 3300-PRINT-TOTALS.


       3000-PROCESS-COURSE.
           IF C-STUDENT-ID NOT EQUAL PREV-STUD-ID
               IF PREV-STUD-ID NOT EQUAL SPACES
                   PERFORM 3200-SUBTOTAL-BREAK
               END-IF
               MOVE C-STUDENT-ID TO PREV-STUD-ID
               ADD 1 TO C-TOT-STUDENTS
           END-IF
           PERFORM 3100-INIT-DETAIL
           PERFORM 9200-READ-COURSE-FILE.
           

       3100-INIT-DETAIL.
           MOVE C-STUDENT-ID TO STUDENT-ID
           READ STUD-MAST
               INVALID KEY
                   DISPLAY 'ERROR: STUDENT NOT FOUND - ID: '
                           C-STUDENT-ID
               NOT INVALID KEY
                   PERFORM 3110-MOVE-AND-WRITE
           ADD C-COURSE-CREDITS TO C-TOT-CREDITS
           COMPUTE GPA-NUMERATOR = GPA-NUMERATOR +
             (C-COURSE-CREDITS * C-COURSE-GPA).



       3110-MOVE-AND-WRITE.
           MOVE C-STUDENT-ID(1:1) TO O-STUD-ID-1 OF DETAIL-LINE.
           MOVE C-STUDENT-ID(2:4) TO O-STUD-ID-2 OF DETAIL-LINE.
           MOVE C-STUDENT-ID(6:1) TO O-STUD-ID-3 OF DETAIL-LINE.
           MOVE STUDENT-FNAME TO O-DET-FNAME.
           MOVE STUDENT-LNAME TO O-DET-LNAME.
           MOVE STUDENT-INIT TO O-DET-INIT.
           MOVE C-COURSE-ID TO O-COURSE-ID.
           MOVE C-COURSE-NAME TO O-COURSE-NAME.
           MOVE C-COURSE-CREDITS TO O-COURSE-CRED.
           MOVE C-COURSE-GPA TO O-COURSE-GPA.
           MOVE C-TERM-COMPLETED TO O-TERM-COMP.
           MOVE C-YEAR-COMPLETED TO O-YEAR-COMP.
           WRITE PRTLINE FROM DETAIL-LINE
               AFTER ADVANCING 2 LINES
               AT END-OF-PAGE
                       PERFORM 9300-HEADINGS.


       3200-SUBTOTAL-BREAK.
           COMPUTE C-CALC-GPA ROUNDED =
               GPA-NUMERATOR / C-TOT-CREDITS
           MOVE PREV-STUD-ID(1:1) TO O-STUD-ID-1 OF SUBTOTAL-DETAIL-LINE
           MOVE PREV-STUD-ID(2:4) TO O-STUD-ID-2 OF SUBTOTAL-DETAIL-LINE
           MOVE PREV-STUD-ID(6:1) TO O-STUD-ID-3 OF SUBTOTAL-DETAIL-LINE
           MOVE STUDENT-FNAME TO O-SUB-FNAME.
           MOVE STUDENT-LNAME TO O-SUB-LNAME.
           MOVE STUDENT-INIT TO O-SUB-INIT.
           MOVE C-TOT-CREDITS TO O-TOT-CREDITS.
           MOVE C-CALC-GPA TO O-SUB-GPA.
           WRITE PRTLINE FROM SUBTOTAL-HEADING-LINE
               AFTER ADVANCING 3 LINES.
           WRITE PRTLINE FROM SUBTOTAL-DETAIL-LINE
               AFTER ADVANCING 2 LINES.
           WRITE PRTLINE FROM DIVIDER
               AFTER ADVANCING 2 LINES.
           MOVE 0 TO GPA-NUMERATOR.
           MOVE 0 TO C-TOT-CREDITS.


       3300-PRINT-TOTALS.
           MOVE C-TOT-STUDENTS TO O-TOT-STUDENTS.
           WRITE PRTLINE FROM TOTAL-LINE
               AFTER ADVANCING 2 LINES.

       9100-READ.
           READ TRAN-FILE
               AT END
                   MOVE 'NO' TO MORE-RECS.
           
       9200-READ-COURSE-FILE.
           READ COURSE-FILE NEXT
               AT END
                   MOVE 'NO' TO MORE-RECS.



       9300-HEADINGS.
           ADD 1 TO C-PCTR.
           MOVE C-PCTR TO O-PCTR.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE
               AFTER ADVANCING PAGE.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE-2
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM COLUMN-HEADINGS
               AFTER ADVANCING 2 LINES.