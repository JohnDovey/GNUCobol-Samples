       IDENTIFICATION DIVISION.
       PROGRAM-ID.  CHECKSRC.
       *>***************************************************************
       *> This subprogram will scan a line of source code it is given **
       *> looking for 'LINKAGE SECTION' or 'IDENTIFICATION DIVISION'. **
       *>                                                             **
       *>  ****NOTE****   ****NOTE****    ****NOTE****   ****NOTE***  **
       *>                                                             **
       *> These two strings must be found IN THEIR ENTIRETY within    **
       *> the 1st 80 columns of program source records, and cannot    **
       *> follow either a '*>' sequence OR a '*' in col 7.            **
       *>***************************************************************
       *>  DATE  CHANGE DESCRIPTION                                   **
       *> ====== ==================================================== **
       *> GC0809 Initial coding.                                      **
       *>***************************************************************
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-Compressed-Src-TXT.
           05 WS-CS-CHR                          OCCURS 80 TIMES
                                                 PIC X(1).

       01  WS-Runtime-Switches-TXT.
           05 WS-RS-Found-SPACE-CHR              PIC X(1).
              88 WS-RS-Skipping-SPACE-BOOL     VALUE 'Y'.
              88 WS-RS-Not-Skipping-SPACE-BOOL VALUE 'N'.

       01  WS-I-SUB                              USAGE BINARY-CHAR.

       01  WS-J-SUB                              USAGE BINARY-CHAR.
       LINKAGE SECTION.
       01  L-Argument-1-TXT.
           02 L-A1-CHR                           OCCURS 80 TIMES
                                                 PIC X(1).

       01  L-Argument-2-CHR                      PIC X(1).
           88 L-A2-LINKAGE-SECTION-BOOL VALUE 'L'.
           88 L-A2-IDENT-DIVISION-BOOL  VALUE 'I'.
           88 L-A2-Nothing-Special-BOOL VALUE ' '.
       PROCEDURE DIVISION USING L-Argument-1-TXT
                                L-Argument-2-CHR.
       000-Main SECTION.
           SET L-A2-Nothing-Special-BOOL TO TRUE
           IF L-A1-CHR (7) = '*'
               GOBACK
           END-IF
           .
      *>
      *> Compress multiple consecutive spaces
      *>
           SET WS-RS-Not-Skipping-SPACE-BOOL TO TRUE
           MOVE 0 TO WS-J-SUB
           MOVE SPACES TO WS-Compressed-Src-TXT
           PERFORM VARYING WS-I-SUB FROM 1 BY 1
                     UNTIL WS-I-SUB > 80
               IF L-A1-CHR (WS-I-SUB) = SPACE
                   IF WS-RS-Not-Skipping-SPACE-BOOL
                       ADD 1 TO WS-J-SUB
                       MOVE UPPER-CASE(L-A1-CHR (WS-I-SUB))
                         TO WS-CS-CHR (WS-J-SUB)
                       SET WS-RS-Skipping-SPACE-BOOL TO TRUE
                   END-IF
               ELSE
                   SET WS-RS-Not-Skipping-SPACE-BOOL TO TRUE
                   ADD 1 TO WS-J-SUB
                   MOVE L-A1-CHR (WS-I-SUB) TO WS-CS-CHR (WS-J-SUB)
               END-IF
           END-PERFORM
      *>
      *> Scan the compressed source line
      *>
           PERFORM VARYING WS-I-SUB FROM 1 BY 1
                     UNTIL WS-I-SUB > 66
               EVALUATE TRUE
                   WHEN WS-CS-CHR (WS-I-SUB) = '*'
                       IF WS-Compressed-Src-TXT (WS-I-SUB : 2) = '*>'
                           GOBACK
                       END-IF
                   WHEN (WS-CS-CHR (WS-I-SUB) = 'L') AND (WS-I-SUB < 66)
                       IF WS-Compressed-Src-TXT (WS-I-SUB : 15)
                          = 'LINKAGE SECTION'
                           SET L-A2-LINKAGE-SECTION-BOOL TO TRUE
                           GOBACK
                       END-IF
                   WHEN (WS-CS-CHR (WS-I-SUB) = 'I') AND (WS-I-SUB < 58)
                       IF WS-Compressed-Src-TXT (WS-I-SUB : 23)
                          = 'IDENTIFICATION DIVISION'
                           SET L-A2-IDENT-DIVISION-BOOL TO TRUE
                           GOBACK
                       END-IF
               END-EVALUATE
           END-PERFORM
      *>
      *> If we get to here, we never found anything!
      *>
           GOBACK
           .
       END PROGRAM CHECKSRC.
