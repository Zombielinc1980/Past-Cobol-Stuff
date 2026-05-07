       01  I-REC.
           05  I-NUMBER.
               10  I-NUM-SECTION-1     PIC 99.
               10  I-NUM-SECTION-2     PIC 999.
           05  I-CUST-SSN              PIC 9(9).
           05  I-CUST-LNAME            PIC X(15).
           05  I-CUST-FNAME            PIC X(15).
           05  I-CREDIT-RATING         PIC X.
               88  VAL-CRED            VALUE 'A' 'S' 'H' 'M' 'R'.
           05  I-LOAN-TYPE             PIC X.
               88  VAL-LOAN            VALUE 'C' 'F' 'H' 'R' 'V'.
           05  I-PRINCIPAL             PIC 9(9)V99.
           05  I-DATE.
               10  I-YY                PIC 9(4).
               10  I-MM                PIC 99.
                   88  VAL-MM          VALUE 1 THRU 12.
                   88  VAL-MM-31       VALUE 1, 3, 5, 7, 8, 10, 12.
                   88  VAL-MM-30       VALUE 4, 6, 9, 11.
                   88  VAL-MM-FEB      VALUE 2.
               10  I-DD                PIC 99.
                   88  VAL-DD-31       VALUE 1 THRU 31.
                   88  VAL-DD-30       VALUE 1 THRU 30.
                   88  VAL-DD-29       VALUE 1 THRU 29.
                   88  VAL-DD-28       VALUE 1 THRU 28.
           05  I-LENGTH                PIC 9(3).
