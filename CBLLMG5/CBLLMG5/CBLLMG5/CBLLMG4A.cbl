       IDENTIFICATION DIVISION.
       PROGRAM-ID. CBLLMG4A.
       AUTHOR. LINCOLN GILBERT.
       DATE-WRITTEN. 04/13/2026.
      *******************************************************************
      *THIS PART OF A PROGRAM WILL WRITE A REPORT ON ALL VALID RECORDS  *
      *AND WILL LATER BE UPDATED BY ANOTHER PROGRAM
      *******************************************************************
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SEQ-FILE  ASSIGN TO "C:\COBOL\STUDSEQ.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT MAST-FILE ASSIGN TO "C:\COBOL\STUDMAST.DAT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS STUDENT-ID
               FILE STATUS IS MAST-STATUS.
           SELECT RPT-FILE  ASSIGN TO "C:\COBOL\STUDRPT.PRT"
               ORGANIZATION IS RECORD SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  SEQ-FILE
           LABEL RECORDS ARE STANDARD
           DATA RECORD IS SEQ-RECORD
           RECORD CONTAINS 53 CHARACTERS.
       01  SEQ-RECORD.
           05  SEQ-ID                  PIC X(6).
           05  SEQ-LNAME               PIC X(20).
           05  SEQ-FNAME               PIC X(20).
           05  SEQ-INIT                PIC X.
           05  SEQ-TERM                PIC XX.
           05  SEQ-YEAR                PIC 9(4).
       
 
       FD  MAST-FILE
           RECORD CONTAINS 53 CHARACTERS.
           COPY CBLSTUD.
 
       FD  RPT-FILE
           LABEL RECORDS ARE OMITTED
           DATA RECORD IS RPT-LINE
           RECORD CONTAINS 132 CHARACTERS.
       01  RPT-LINE                    PIC X(132).

       WORKING-STORAGE SECTION.
       01  MAST-STATUS                 PIC XX      VALUE SPACES.
       01  EOF-FLAG                    PIC X       VALUE "N".
       01  RECORD-COUNT                PIC 9(4)    VALUE ZEROS.
       01  FORMATTED-NAME              PIC X(44)   VALUE SPACES.
       01  FORMATTED-TERM-YEAR         PIC X(7)    VALUE SPACES.
       01  YEAR-X                      PIC X(4)    VALUE SPACES.
       01  PAUSE                       PIC X   VALUE SPACES.

       01  RPT-HEADING-1.
           05  FILLER  PIC X(55)   VALUE
               "STUDENT MASTER FILE REPORT".
 
       01  RPT-HEADING-2.
           05  FILLER  PIC X(6)    VALUE "STU-ID".
           05  FILLER  PIC XX      VALUE SPACES.
           05  FILLER  PIC X(44)   VALUE "STUDENT NAME".
           05  FILLER  PIC XX      VALUE SPACES.
           05  FILLER  PIC X(9)    VALUE "TERM/YEAR".
 
       01  DETAIL-LINE.
           05  DL-ID               PIC X(6).
           05  FILLER              PIC XX      VALUE SPACES.
           05  DL-NAME             PIC X(44).
           05  FILLER              PIC XX      VALUE SPACES.
           05  DL-TERM-YEAR        PIC X(7).
 
       01  COUNT-LINE.
           05  FILLER             PIC X(17)   VALUE "RECORDS PRINTED: ".
           05  CL-COUNT           PIC ZZZ9.

       PROCEDURE DIVISION.

       0000-MAIN.
           OPEN INPUT  SEQ-FILE
                OUTPUT MAST-FILE
                OUTPUT RPT-FILE
           WRITE RPT-LINE FROM RPT-HEADING-1
           WRITE RPT-LINE FROM RPT-HEADING-2
           MOVE SPACES TO RPT-LINE
           WRITE RPT-LINE
           PERFORM 1000-READ
           PERFORM 2000-REPORT.

       1000-READ.
           READ SEQ-FILE
               AT END MOVE "Y" TO EOF-FLAG
           END-READ.


       2000-REPORT.
           PERFORM UNTIL EOF-FLAG = "Y"
               MOVE SEQ-ID    TO STUDENT-ID
               MOVE SEQ-LNAME TO STUDENT-LNAME
               MOVE SEQ-FNAME TO STUDENT-FNAME
               MOVE SEQ-INIT  TO STUDENT-INIT
               MOVE SEQ-TERM  TO STUDENT-TERM-LAST-ATT
               MOVE SEQ-YEAR  TO STUDENT-YEAR-LAST-ATT
               WRITE STUDENT-MAST
               EVALUATE MAST-STATUS
                   WHEN "00"
                       PERFORM 3000-WRITE-REPORT
                   WHEN "22"
                       DISPLAY "DUPLICATE KEY: " STUDENT-ID
                       DISPLAY 'PRESS ENTER TO EXIT...'
                       ACCEPT PAUSE
                   WHEN "21"
                       DISPLAY "SEQUENCE KEY: " STUDENT-ID
                       DISPLAY 'PRESS ENTER TO EXIT...'
                       ACCEPT PAUSE
                   WHEN OTHER
                       DISPLAY "OTHER ERROR - KEY: " STUDENT-ID
                               " RESPONSE CODE: " MAST-STATUS
                       DISPLAY 'PRESS ENTER TO EXIT...'
                       ACCEPT PAUSE
               END-EVALUATE
               PERFORM 1000-READ
           END-PERFORM
           MOVE RECORD-COUNT TO CL-COUNT
           WRITE RPT-LINE FROM COUNT-LINE
           CLOSE SEQ-FILE
                 MAST-FILE
                 RPT-FILE
           STOP RUN.
       3000-WRITE-REPORT.
           MOVE SPACES                  TO FORMATTED-NAME
                                           FORMATTED-TERM-YEAR
           MOVE STUDENT-YEAR-LAST-ATT   TO YEAR-X
           STRING STUDENT-LNAME         DELIMITED SPACE
                  ", "                  DELIMITED SIZE
                  STUDENT-FNAME         DELIMITED SPACE
                  " "                   DELIMITED SIZE
                  STUDENT-INIT          DELIMITED SIZE
                  "."                   DELIMITED SIZE
                  INTO FORMATTED-NAME
           STRING STUDENT-TERM-LAST-ATT DELIMITED SIZE
                  "/"                   DELIMITED SIZE
                  YEAR-X                DELIMITED SIZE
                  INTO FORMATTED-TERM-YEAR
           MOVE STUDENT-ID              TO DL-ID
           MOVE FORMATTED-NAME          TO DL-NAME
           MOVE FORMATTED-TERM-YEAR     TO DL-TERM-YEAR
           WRITE RPT-LINE FROM DETAIL-LINE
           ADD 1 TO RECORD-COUNT.