       IDENTIFICATION DIVISION.
       PROGRAM-ID. CBLXXX4B.
       AUTHOR. LINCOLN GILBERT.
       DATE-WRITTEN. 04/13/2026.
      *******************************************************************
      *THIS PART OF A PROGRAM WILL WRITE A REPORT ON ALL VALID RECORDS  *
      *******************************************************************
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       INPUT-OUTPUT SECTION.
              FILE-CONTROL.
           SELECT SEQ-FILE  ASSIGN TO "C:\COBOL\CRSESEQ.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT CRSE-FILE ASSIGN TO "C:\COBOL\STCOURSE.DAT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS C-KEY
               FILE STATUS IS CRSE-STATUS.
           SELECT RPT-FILE  ASSIGN TO "C:\COBOL\COURSE.PRT"
               ORGANIZATION IS RECORD SEQUENTIAL.

        
       DATA DIVISION.
       FILE SECTION.
       FD  SEQ-FILE
           LABEL RECORDS ARE STANDARD
           DATA RECORD IS SEQ-RECORD
           RECORD CONTAINS 54 CHARACTERS.
       01  SEQ-RECORD.
           05  SEQ-STUDENT-ID          PIC X(6).
           05  SEQ-COURSE-ID           PIC X(8).
           05  SEQ-COURSE-NAME         PIC X(30).
           05  SEQ-CREDITS             PIC 9.
           05  SEQ-GPA                 PIC 9V99.
           05  SEQ-TERM                PIC XX.
           05  SEQ-YEAR                PIC 9(4).
       
 
       FD  CRSE-FILE
           RECORD CONTAINS 54 CHARACTERS.
           COPY CBLCRSE.
 
       FD  RPT-FILE
           LABEL RECORDS ARE OMITTED
           DATA RECORD IS RPT-LINE
           RECORD CONTAINS 132 CHARACTERS.
       01  RPT-LINE                    PIC X(132).
 
       WORKING-STORAGE SECTION.
       01  CRSE-STATUS                 PIC XX      VALUE SPACES.
       01  EOF-FLAG                    PIC X       VALUE "N".
       01  RECORD-COUNT                PIC 9(4)    VALUE ZEROS.
       01  FORMATTED-TERM-YEAR         PIC X(7)    VALUE SPACES.
       01  YEAR-X                      PIC X(4)    VALUE SPACES.
       01  PAUSE                       PIC X   VALUE SPACES.
 
       01  RPT-HEADING-1.
           05  FILLER  PIC X(55)   VALUE
               "STUDENT COURSE FILE REPORT".
 
       01  RPT-HEADING-2.
           05  FILLER  PIC X(6)    VALUE "STU-ID".
           05  FILLER  PIC XX      VALUE SPACES.
           05  FILLER  PIC X(8)    VALUE "CRSE-ID ".
           05  FILLER  PIC XX      VALUE SPACES.
           05  FILLER  PIC X(30)   VALUE "COURSE NAME".
           05  FILLER  PIC XX      VALUE SPACES.
           05  FILLER  PIC XX      VALUE "CR".
           05  FILLER  PIC XX      VALUE SPACES.
           05  FILLER  PIC X(4)    VALUE "GPA ".
           05  FILLER  PIC XX      VALUE SPACES.
           05  FILLER  PIC X(9)    VALUE "TERM/YEAR".
 
       01  DETAIL-LINE.
           05  DL-STUDENT-ID       PIC X(6).
           05  FILLER              PIC XX      VALUE SPACES.
           05  DL-COURSE-ID        PIC X(8).
           05  FILLER              PIC XX      VALUE SPACES.
           05  DL-COURSE-NAME      PIC X(30).
           05  FILLER              PIC XX      VALUE SPACES.
           05  DL-CREDITS          PIC 9.
           05  FILLER              PIC XX      VALUE SPACES.
           05  DL-GPA              PIC 9.99.
           05  FILLER              PIC XX      VALUE SPACES.
           05  DL-TERM-YEAR        PIC X(7).
 
       01  COUNT-LINE.
           05  FILLER              PIC X(17)   VALUE "RECORDS PRINTED:".
           05  CL-COUNT            PIC ZZZ9.

       PROCEDURE DIVISION.

       0000-MAIN.
           OPEN INPUT  SEQ-FILE
                OUTPUT CRSE-FILE
                OUTPUT RPT-FILE
           WRITE RPT-LINE FROM RPT-HEADING-1
           WRITE RPT-LINE FROM RPT-HEADING-2
           MOVE SPACES TO RPT-LINE
           WRITE RPT-LINE
           PERFORM 1000-READ
           PERFORM 2000-REPORT.
           
       2000-REPORT.
           PERFORM UNTIL EOF-FLAG = "Y"
               MOVE SEQ-STUDENT-ID     TO C-STUDENT-ID
               MOVE SEQ-COURSE-ID      TO C-COURSE-ID
               MOVE SEQ-COURSE-NAME    TO C-COURSE-NAME
               MOVE SEQ-CREDITS        TO C-COURSE-CREDITS
               MOVE SEQ-GPA            TO C-COURSE-GPA
               MOVE SEQ-TERM           TO C-TERM-COMPLETED
               MOVE SEQ-YEAR           TO C-YEAR-COMPLETED
               WRITE COURSE-MAST
               EVALUATE CRSE-STATUS
                   WHEN "00"
                       PERFORM 3000-WRITE-REPORT
                   WHEN "22"
                       DISPLAY "DUPLICATE KEY: " C-KEY
                       DISPLAY 'PRESS ENTER TO EXIT...'
                       ACCEPT PAUSE
                   WHEN "21"
                       DISPLAY "SEQUENCE KEY: " C-KEY
                       DISPLAY 'PRESS ENTER TO EXIT...'
                       ACCEPT PAUSE
                   WHEN OTHER
                       DISPLAY "OTHER ERROR - KEY: " C-KEY
                               " RESPONSE CODE: " CRSE-STATUS
                       DISPLAY 'PRESS ENTER TO EXIT...'
                       ACCEPT PAUSE
               END-EVALUATE
               PERFORM 1000-READ
           END-PERFORM
           MOVE RECORD-COUNT TO CL-COUNT
           WRITE RPT-LINE FROM COUNT-LINE
           CLOSE SEQ-FILE
                 CRSE-FILE
                 RPT-FILE
           STOP RUN.

       1000-READ.
           READ SEQ-FILE
               AT END MOVE "Y" TO EOF-FLAG
           END-READ.

       3000-WRITE-REPORT.
           MOVE SPACES               TO FORMATTED-TERM-YEAR
           MOVE C-YEAR-COMPLETED     TO YEAR-X
           STRING C-TERM-COMPLETED   DELIMITED SIZE
                  "/"                DELIMITED SIZE
                  YEAR-X             DELIMITED SIZE
                  INTO FORMATTED-TERM-YEAR
           MOVE C-STUDENT-ID         TO DL-STUDENT-ID
           MOVE C-COURSE-ID          TO DL-COURSE-ID
           MOVE C-COURSE-NAME        TO DL-COURSE-NAME
           MOVE C-COURSE-CREDITS     TO DL-CREDITS
           MOVE C-COURSE-GPA         TO DL-GPA
           MOVE FORMATTED-TERM-YEAR  TO DL-TERM-YEAR
           WRITE RPT-LINE FROM DETAIL-LINE
           ADD 1 TO RECORD-COUNT.
       