       IDENTIFICATION DIVISION.
       PROGRAM-ID.              PROGRAM1.
	   AUTHOR.                  DOMINIKE DEEVERS.
       DATE-WRITTEN.            4/10/2026.
       DATE-COMPILED.
      ******************************************************************
      * CREATES AN INDEXED FILE FROM A LINE SEQUENTIAL FILE.            *
      * ALL VALID RECORDS ARE WRITTEN TO A REPORT.                      *
      ******************************************************************

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

           SELECT STCRTRAN
               ASSIGN TO "C:\COBOL\STCRTRAN.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT STUDMAST
               ASSIGN TO "C:\COBOL\STUDMAST.DAT"
               ORGANIZATION IS INDEXED
               ACCESS IS RANDOM
               RECORD KEY IS STUDENT-ID
               FILE STATUS IS RESP-CODE-STUD.

           SELECT COURSE
               ASSIGN TO "C:\COBOL\STCOURSE.DAT"
               ORGANIZATION IS INDEXED
               ACCESS IS DYNAMIC
               RECORD KEY IS C-KEY
               FILE STATUS IS RESP-CODE-COUR.
           SELECT PRTOUT
               ASSIGN TO "C:\COBOL\STDNTCRS.PRT"
               ORGANIZATION IS RECORD SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.

       FD  STCRTRAN
       LABEL RECORD IS STANDARD
       RECORD CONTAINS 113 CHARACTERS
       DATA RECORD IS TRAN-REC.

       01 TRAN-REC.
           05  TRAN-STUD-ID            PIC X(6).
           05  TRAN-COURSE-NO          PIC X(8).
           05  TRAN-COURSE-NAME        PIC X(30).
           05  TRAN-COURSE-CREDITS     PIC 9.
           05  TRAN-COURSE-GPA         PIC 9V99.
           05  TRAN-TERM               PIC XX.
           05  TRAN-YEAR               PIC 9(4).
           05  TRAN-LNAME              PIC X(20).
           05  TRAN-FNAME              PIC X(20).
           05  TRAN-INIT               PIC X.

       FD  STUDMAST
       LABEL RECORD IS STANDARD
       RECORD CONTAINS 53 CHARACTERS
       DATA RECORD IS STUDENT-MAST.

       01 STUDENT-MAST.
           05  STUDENT-ID              PIC X(6).
           05  STUDENT-LNAME           PIC X(20).
           05  STUDENT-FNAME           PIC X(20).
           05  STUDENT-INIT            PIC X.
           05  STUDENT-TERM-LAST-ATT   PIC XX.
           05  STUDENT-YEAR-LAST-ATT   PIC 9(4).
           
       FD  COURSE
       LABEL RECORD IS STANDARD
       RECORD CONTAINS 54 CHARACTERS
       DATA RECORD IS COURSE-MAST.

       01  COURSE-MAST.
           05  C-KEY.
               10  C-STUDENT-ID        PIC X(6).
               10  C-COURSE-ID         PIC X(8).
           05  C-COURSE-NAME           PIC X(30).
           05  C-COURSE-CREDITS        PIC 9.
           05  C-COURSE-GPA            PIC 9V99.
           05  C-TERM-COMPLETED        PIC XX.
           05  C-YEAR-COMPLETED        PIC 9999.

       FD  PRTOUT
           LABEL RECORD IS OMITTED
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS PRTLINE
           LINAGE IS 60 WITH FOOTING AT 55.

       01 PRTLINE              PIC X(132).

       WORKING-STORAGE SECTION.
       01 WORK-AREA.
           05  MORE-RECS           PIC XXX          VALUE SPACES.
           05  RESP-CODE-STUD      PIC XX.
               88  STUD-VAL-CODE       VALUE '00'.
               88  STUD-NFND-CODE      VALUE '23'.
           05  RESP-CODE-COUR      PIC XX.
               88  COUR-VAL-CODE       VALUE '00'.
               88  COUR-NFND-CODE      VALUE '23'.
           05  X                   PIC 9            VALUE 0.
           05  H-ID                PIC X(6)         VALUE SPACES.
           05  STUDENT-TOT-CRED    PIC 9(5)V99      VALUE 0.
           05  STUDENT-TOT-PTS     PIC 9(7)V99      VALUE 0.
           05  STUDENT-GPA         PIC 9V999        VALUE 0.
           05  C-GRAND-STUDENTS    PIC 9(4)         VALUE 0.
           05  FIRST-REC           PIC X            VALUE "Y".

       01 CURRENT-DATE-AND-TIME.
           05  I-CUR-DATE.
               10  I-CUR-YEAR      PIC 9(4).
               10  I-CUR-MONTH     PIC 9(2).
               10  I-CUR-DAY       PIC 9(2).
           05  I-TIME              PIC X(11).

       01 COMPANY-TITLE-LINE.
           05  FILLER          PIC X(7)    VALUE "STUDENT".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "COURSE".
           05  FILLER          PIC X       VALUE SPACES.
           05  FILLER          PIC X(6)    VALUE "REPORT".
           05  FILLER          PIC X       VALUE SPACES.
           05  O-CUR-DATE      PIC X(10).

       01  COLUMN-HEADING-LINE.
           05  FILLER          PIC X(8)    VALUE "STUD ID".
           05  FILLER          PIC X(2)    VALUE SPACES.
           05  FILLER          PIC X(20)   VALUE "NAME".
           05  FILLER          PIC X(2)    VALUE SPACES.
           05  FILLER          PIC X(10)   VALUE "COURSE ID".
           05  FILLER          PIC X(2)    VALUE SPACES.
           05  FILLER          PIC X(30)   VALUE "COURSE NAME".
           05  FILLER          PIC X(2)    VALUE SPACES.
           05  FILLER          PIC X(3)    VALUE "CRD".
           05  FILLER          PIC X(2)    VALUE SPACES.
           05  FILLER          PIC X(4)    VALUE "GPA".
           05  FILLER          PIC X(2)    VALUE SPACES.
           05  FILLER          PIC X(7)    VALUE "COMPLTD".
           05  FILLER          PIC X(38)   VALUE SPACES.

       01  DETAIL-LINE.
           05  O-STUDENT-ID            PIC X(8).
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  O-NAME                  PIC X(20).
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  O-COURSE-ID             PIC X(10).
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  O-COURSE-NAME           PIC X(30).
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  O-CREDITS               PIC 9.
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  O-GPA                   PIC 9.99.
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  O-DATE-COMP             PIC X(7).
           05  FILLER                  PIC X(39)   VALUE SPACES.

       01  SUBTOTAL-LINE.
           05  FILLER                  PIC X(10)   VALUE SPACES.
           05  SUB-STUD-ID             PIC X(8).
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  SUB-NAME                PIC X(20).
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  SUB-CREDITS             PIC ZZ9.
           05  FILLER                  PIC X(2)    VALUE SPACES.
           05  SUB-GPA               PIC 9.999.
           05  FILLER                  PIC X(66)   VALUE SPACES.

       01  GRAND-TOTALS.
           05  FILLER                  PIC X(25)   VALUE
                                       "TOTAL STUDENTS PROCESSED: ".                                                
           05  O-COUNT                 PIC ZZZ9.
           05  FILLER                  PIC X(103)  VALUE SPACES.

       01  SPACING-LINE.
           05  FILLER          PIC X(132)    VALUE ALL "-".

       PROCEDURE DIVISION.

       0000-MAIN.
           PERFORM 1000-INIT.
           PERFORM 2000-MAINLINE
               UNTIL MORE-RECS = "NO".
           PERFORM 2400-OUTPUT.
           PERFORM 3000-CLOSING.
           STOP RUN.
       1000-INIT.
           OPEN INPUT STCRTRAN.
           OPEN I-O STUDMAST.
           OPEN I-O COURSE.
           OPEN OUTPUT PRTOUT.

           MOVE FUNCTION CURRENT-DATE TO CURRENT-DATE-AND-TIME.
           STRING I-CUR-MONTH
             "/" I-CUR-DAY
             "/" I-CUR-YEAR
              INTO O-CUR-DATE.
           PERFORM 9000-HEADINGS.
           PERFORM 9100-TRAN-READ.

       2000-MAINLINE.
           PERFORM 9200-STUD-READ.
           IF STUD-VAL-CODE
               PERFORM 2200-STUD-PROCESS.
           PERFORM 9100-TRAN-READ.

       2200-STUD-PROCESS.
           MOVE TRAN-FNAME TO STUDENT-FNAME
           MOVE TRAN-LNAME TO STUDENT-LNAME
           MOVE TRAN-INIT TO STUDENT-INIT
           MOVE TRAN-TERM TO STUDENT-TERM-LAST-ATT
           MOVE TRAN-YEAR TO STUDENT-YEAR-LAST-ATT

           REWRITE STUDENT-MAST
               INVALID KEY
                   PERFORM 9800-STUD-ERROR-ROUT
               NOT INVALID KEY
                   PERFORM 9300-COURSE-READ
                   IF COUR-VAL-CODE
                       PERFORM 2300-COURSE-PROCESS
                   PERFORM 9100-TRAN-READ.

       2300-COURSE-PROCESS.
           WRITE COURSE-MAST FROM TRAN-REC
           INVALID KEY
               PERFORM 2310-ADD
           NOT INVALID KEY
               PERFORM 2320-UPDATE.

       2310-ADD.
           MOVE TRAN-STUD-ID TO C-STUDENT-ID.
           MOVE TRAN-COURSE-NO TO C-COURSE-ID.
           MOVE TRAN-COURSE-NAME TO C-COURSE-NAME.
           MOVE TRAN-COURSE-CREDITS TO C-COURSE-CREDITS.
           MOVE TRAN-COURSE-GPA TO C-COURSE-GPA.
           MOVE TRAN-TERM TO C-TERM-COMPLETED.
           MOVE TRAN-YEAR TO C-YEAR-COMPLETED.

           WRITE COURSE-MAST
               INVALID KEY
                       PERFORM 9900-COURSE-ERROR-ROUT.

       2320-UPDATE.
           IF TRAN-YEAR = 0
               DELETE COURSE
                   INVALID KEY
                       PERFORM 9900-COURSE-ERROR-ROUT
           ELSE
               MOVE TRAN-TERM TO C-TERM-COMPLETED
               MOVE TRAN-YEAR TO C-YEAR-COMPLETED
               MOVE TRAN-COURSE-GPA TO C-COURSE-GPA

               REWRITE COURSE-MAST
                   INVALID KEY
                       PERFORM 9900-COURSE-ERROR-ROUT.
           
       2400-OUTPUT.
           MOVE LOW-VALUES TO C-KEY
           START COURSE KEY >= C-KEY
               INVALID KEY
                   DISPLAY 'ERROR: COULD NOT START COURSE FILE'
                   MOVE "NO" TO MORE-RECS
           END-START

           PERFORM 9400-OUTPUT-READ
           
           PERFORM 2420-PROCESS-COURSE
               UNTIL MORE-RECS = "NO"

           PERFORM 2450-SUBTOTAL-PRINT.

       2450-SUBTOTAL-PRINT.
           ADD 1 TO C-GRAND-STUDENTS.

           IF STUDENT-TOT-CRED > 0
               COMPUTE STUDENT-GPA ROUNDED =
                   STUDENT-TOT-PTS / STUDENT-TOT-CRED
           ELSE
               MOVE 0 TO STUDENT-GPA.
           MOVE H-ID TO STUDENT-ID.

           READ STUDMAST
               INVALID KEY
                   MOVE SPACES TO SUB-NAME
               NOT INVALID KEY
                   STRING STUDENT-LNAME ", "
                          STUDENT-FNAME " "
                          STUDENT-INIT  "."
                       DELIMITED SIZE INTO SUB-NAME.

           MOVE H-ID TO SUB-STUD-ID.
           MOVE STUDENT-TOT-CRED TO SUB-CREDITS.
           MOVE STUDENT-GPA TO SUB-GPA.

           WRITE PRTLINE FROM SPACING-LINE
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM SUBTOTAL-LINE
               AFTER ADVANCING 1 LINE.
           WRITE PRTLINE FROM SPACING-LINE
               AFTER ADVANCING 1 LINE.


       2420-PROCESS-COURSE.

           IF C-STUDENT-ID NOT = H-ID
               
               IF H-ID NOT = SPACES
                   PERFORM 2450-SUBTOTAL-PRINT
               END-IF

               MOVE C-STUDENT-ID TO H-ID
               MOVE 0 TO STUDENT-TOT-CRED
               MOVE 0 TO STUDENT-TOT-PTS
           END-IF

           ADD C-COURSE-CREDITS TO STUDENT-TOT-CRED

           COMPUTE STUDENT-TOT-PTS ROUNDED =
               STUDENT-TOT-PTS +
               (C-COURSE-CREDITS * C-COURSE-GPA)

           PERFORM 3100-INIT-DETAIL

           PERFORM 9400-OUTPUT-READ.

       3100-INIT-DETAIL.
           MOVE C-STUDENT-ID TO STUDENT-ID

           READ STUDMAST
               INVALID KEY
                   DISPLAY 'ERROR: STUDENT NOT FOUND - ID: '
                           C-STUDENT-ID
               NOT INVALID KEY
                   PERFORM 2430-PRINT-DETAIL
           END-READ.
       2430-PRINT-DETAIL.
           MOVE C-STUDENT-ID TO O-STUDENT-ID.
           MOVE C-STUDENT-ID TO STUDENT-ID.

           READ STUDMAST
               INVALID KEY
                   MOVE SPACES TO O-NAME
               NOT INVALID KEY

                   STRING STUDENT-LNAME ", "
                          STUDENT-FNAME " "
                          STUDENT-INIT  "."
                       DELIMITED SIZE INTO O-NAME.

           MOVE C-COURSE-ID TO O-COURSE-ID.
           MOVE C-COURSE-NAME TO O-COURSE-NAME.
           MOVE C-COURSE-CREDITS TO O-CREDITS.
           MOVE C-COURSE-GPA TO O-GPA.

           STRING C-TERM-COMPLETED "/" C-YEAR-COMPLETED
               DELIMITED BY SIZE INTO O-DATE-COMP.

           WRITE PRTLINE FROM DETAIL-LINE
               AFTER ADVANCING 1 LINE.


       3000-CLOSING.
           MOVE C-GRAND-STUDENTS TO O-COUNT.
           WRITE PRTLINE FROM GRAND-TOTALS
               AFTER ADVANCING 2 LINES.

           CLOSE STCRTRAN.
           CLOSE STUDMAST.
           CLOSE COURSE.
           CLOSE PRTOUT.

       9000-HEADINGS.
           WRITE PRTLINE FROM COMPANY-TITLE-LINE
               AFTER ADVANCING PAGE.
           WRITE PRTLINE FROM COLUMN-HEADING-LINE
               AFTER ADVANCING 2 LINES.

       9100-TRAN-READ.
           READ STCRTRAN
               AT END
                   MOVE "NO" TO MORE-RECS.
       9200-STUD-READ.
           MOVE TRAN-STUD-ID TO STUDENT-ID.
           READ STUDMAST.

       9300-COURSE-READ.
           MOVE TRAN-STUD-ID TO C-STUDENT-ID.
           MOVE TRAN-COURSE-NO TO C-COURSE-ID.
           READ COURSE.

       9400-OUTPUT-READ.
           READ COURSE NEXT RECORD
               AT END
                   MOVE "NO" TO MORE-RECS.

       9800-STUD-ERROR-ROUT.
           IF STUD-NFND-CODE
               DISPLAY "RECORD NOT FOUND. ID = " STUDENT-ID
               ACCEPT X
           ELSE
               IF NOT STUD-VAL-CODE
                   DISPLAY "UNDETERMINED ERROR. ID = " STUDENT-ID
                       " RESPONSE CODE: " RESP-CODE-STUD
                   ACCEPT X
               END-IF
           END-IF.

       9900-COURSE-ERROR-ROUT.
           IF COUR-NFND-CODE
               DISPLAY "RECORD NOT FOUND. ID = " C-STUDENT-ID
               ACCEPT X
           ELSE
               IF NOT COUR-VAL-CODE
                   DISPLAY "UNDETERMINED ERROR. ID = " C-STUDENT-ID
                       " RESPONSE CODE: " RESP-CODE-COUR
                   ACCEPT X
               END-IF
           END-IF.

