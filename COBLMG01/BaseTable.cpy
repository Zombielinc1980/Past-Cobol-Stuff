	   01  BOARD-NAMES.
           05  FILLER          PIC X(15)   VALUE "SHANE HYBRID".
           05  FILLER          PIC 999V99  VALUE 529.99.
           
           05  FILLER          PIC X(15)   VALUE "WATSON HYBRID".
           05  FILLER          PIC 999V99  VALUE 469.99.
           
           05  FILLER          PIC X(15)   VALUE "PEAK HYBRID".
           05  FILLER          PIC 999V99  VALUE 8.99.
           
           05  FILLER          PIC X(15)   VALUE "FLX".
           05  FILLER          PIC 999V99  VALUE 649.99.
           
           05  FILLER          PIC X(15)   VALUE "SLAB".
           05  FILLER          PIC 999V99  VALUE 579.99.

           05  FILLER          PIC X(15)   VALUE "DELUXE HYBRID".
           05  FILLER          PIC 999V99  VALUE 499.00.
           
           05  FILLER          PIC X(15)   VALUE "B.O.B. GRIND".
           05  FILLER          PIC 999V99  VALUE 549.99.

           05  FILLER          PIC X(15)   VALUE "SUPER GRIND".
           05  FILLER          PIC 999V99  VALUE 499.50.

           05  FILLER          PIC X(15)   VALUE "TEX".
           05  FILLER          PIC 999V99  VALUE 429.99.

           05  FILLER          PIC X(15)   VALUE "WITNESS".
           05  FILLER          PIC 999V99  VALUE 299.99.
           
           05  FILLER          PIC X(15)   VALUE "S4".
           05  FILLER          PIC 999V99  VALUE 349.99.
           
           05  FILLER          PIC X(15)   VALUE "NEMESIS".
           05  FILLER          PIC 999V99  VALUE 299.99.

           05  FILLER          PIC X(15)   VALUE "NEMESIS GRIND".
           05  FILLER          PIC 999V99  VALUE 279.99.

           05  FILLER          PIC X(15)   VALUE "WING".
           05  FILLER          PIC 999V99  VALUE 549.99.
           
           05  FILLER          PIC X(15)   VALUE "ANGEL".
           05  FILLER          PIC 999V99  VALUE 339.99.
           
           05  FILLER          PIC X(15)   VALUE "MELISSA GRIND".
           05  FILLER          PIC 999V99  VALUE 499.00.

           05  FILLER          PIC X(15)   VALUE "STAR".
           05  FILLER          PIC 999V99  VALUE 278.99.
           
           05  FILLER          PIC X(15)   VALUE "JETT GRIND".
           05  FILLER          PIC 999V99  VALUE 349.99.

       01  BOARD-NAME-TABLE REDEFINES BOARD-NAMES.
           05  BOARD-DESC  OCCURS 18 TIMES.
               10  BOARD-NAME  PIC X(15).
               10  BOARD-PRICE PIC 999V99.