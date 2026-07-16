       >>SOURCE FREE
      *>*****************************************************************
      *> PEOPLE.CBL - CRUD maintenance for a People master file         *
      *>                                                                *
      *> Compile:                                                       *
      *>   cobc -x -free -o PEOPLE.exe PEOPLE.cbl                       *
      *>                                                                *
      *> Run (GnuCOBOL runtime on PATH - use set_env.cmd first):        *
      *>   PEOPLE.exe                                                   *
      *>   run-people.cmd                                                *
      *>                                                                *
      *> Indexed data file: PEOPLE.DAT  (key = PERSON-ID)               *
      *>*****************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PEOPLE.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PEOPLE-FILE
               ASSIGN TO "PEOPLE.DAT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS PERSON-ID OF PERSON-RECORD
               FILE STATUS IS WS-FILE-STATUS.
           SELECT CSV-FILE
               ASSIGN TO "PEOPLE.CSV"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-CSV-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  PEOPLE-FILE.
       01  PERSON-RECORD.
           COPY "person-rec.cpy".

       FD  CSV-FILE.
       01  CSV-RECORD                  PIC X(800).

       WORKING-STORAGE SECTION.
       COPY "screenio.cpy".

       01  WS-FILE-STATUS              PIC X(02).
           88  FS-OK                   VALUE "00".
           88  FS-EOF                  VALUE "10".
           88  FS-INVALID-KEY          VALUE "23".
           88  FS-DUP-KEY              VALUE "22".
           88  FS-NOT-FOUND            VALUE "35".

       01  WS-CSV-STATUS               PIC X(02).
           88  CSV-OK                  VALUE "00".

       01  WS-MENU-CHOICE              PIC X(01) VALUE SPACE.
       01  WS-CONFIRM                  PIC X(01) VALUE SPACE.
       01  WS-SEARCH-TEXT              PIC X(60) VALUE SPACES.
       01  WS-SEARCH-KIND              PIC X(01) VALUE "N".
           88  SEARCH-BY-NAME          VALUE "N".
           88  SEARCH-BY-EMAIL         VALUE "E".
           88  SEARCH-BY-CITY          VALUE "C".
       01  WS-SEARCH-LABEL             PIC X(28) VALUE SPACES.
       01  WS-FOUND-COUNT              PIC 9(04) VALUE 0.
       01  WS-LIST-COUNT               PIC 9(04) VALUE 0.
       01  WS-EXPORT-COUNT             PIC 9(04) VALUE 0.
       01  WS-SCAN-POS                 PIC 9(04) VALUE 0.
       01  WS-HAY-LEN                  PIC 9(04) VALUE 0.
       01  WS-NEEDLE-LEN               PIC 9(04) VALUE 0.
       01  WS-TODAY                    PIC 9(08) VALUE 0.
       01  WS-NEXT-ID                  PIC 9(08) VALUE 0.
       01  WS-EOF-FLAG                 PIC X(01) VALUE "N".
           88  WS-EOF                  VALUE "Y".
           88  WS-NOT-EOF              VALUE "N".
       01  WS-MATCH-FLAG               PIC X(01) VALUE "N".
           88  WS-MATCH                VALUE "Y".
           88  WS-NO-MATCH             VALUE "N".
       01  WS-MESSAGE                  PIC X(70) VALUE SPACES.
       01  WS-HAYSTACK                 PIC X(60) VALUE SPACES.
       01  WS-WORK-SEARCH              PIC X(60) VALUE SPACES.
       01  WS-PAUSE                    PIC X(01) VALUE SPACE.
       01  WS-EDIT-ID                  PIC 9(08) VALUE 0.
       01  WS-ID-DISPLAY               PIC Z(7)9.
      *> Fixed-width list row (80 cols) so columns line up under headers
       01  WS-LIST-ROW-NUM             PIC 9(02) VALUE 3.
       01  WS-LIST-LINE.
           05  WS-LL-ID                PIC X(08).
           05  FILLER                  PIC X(01) VALUE SPACE.
           05  WS-LL-STATUS            PIC X(01).
           05  FILLER                  PIC X(01) VALUE SPACE.
           05  WS-LL-LAST              PIC X(18).
           05  FILLER                  PIC X(01) VALUE SPACE.
           05  WS-LL-FIRST             PIC X(14).
           05  FILLER                  PIC X(01) VALUE SPACE.
           05  WS-LL-CITY              PIC X(12).
           05  FILLER                  PIC X(01) VALUE SPACE.
           05  WS-LL-EMAIL             PIC X(22).
       01  WS-LIST-HDR-1               PIC X(80) VALUE
           "ID       S Last Name           First          City         Email".
       01  WS-LIST-HDR-2               PIC X(80) VALUE
           "-------- - ------------------ -------------- ------------ ----------------------".
       01  WS-CSV-LINE                 PIC X(800) VALUE SPACES.
       01  WS-CSV-FIELD                PIC X(120) VALUE SPACES.
       01  WS-CSV-PIECE                PIC X(120) VALUE SPACES.
       01  WS-CSV-Q                    PIC X(140) VALUE SPACES.
       01  WS-CSV-POS                  PIC 9(04) VALUE 1.
       01  WS-FLD-LEN                  PIC 9(04) VALUE 0.
       01  WS-I                        PIC 9(04) VALUE 0.
       01  WS-J                        PIC 9(04) VALUE 0.
       01  WS-DOB-TEXT                 PIC X(08) VALUE SPACES.

      *> Form buffer (same layout; qualified names avoid duplicates)
       01  WS-PERSON-REC.
           COPY "person-rec.cpy".

       SCREEN SECTION.
       01  SCR-CLEAR BLANK SCREEN.

       01  SCR-MENU BACKGROUND-COLOR COB-COLOR-BLACK
                    FOREGROUND-COLOR COB-COLOR-WHITE.
           05 LINE 01 COL 01 VALUE
              "============================================================".
           05 LINE 02 COL 01 VALUE
              "   PEOPLE MASTER  -  Create / Read / Update / Delete".
           05 LINE 03 COL 01 VALUE
              "============================================================".
           05 LINE 04 COL 05 VALUE "1. Add a new person".
           05 LINE 05 COL 05 VALUE "2. View person by ID".
           05 LINE 06 COL 05 VALUE "3. Update person by ID".
           05 LINE 07 COL 05 VALUE "4. Soft-delete person (status=D)".
           05 LINE 08 COL 05 VALUE "5. Hard-delete person (remove record)".
           05 LINE 09 COL 05 VALUE "6. List all people".
           05 LINE 10 COL 05 VALUE "7. Search by last name".
           05 LINE 11 COL 05 VALUE "8. Search by email".
           05 LINE 12 COL 05 VALUE "9. Search by city (physical)".
           05 LINE 13 COL 05 VALUE "E. Export all active people to PEOPLE.CSV".
           05 LINE 14 COL 05 VALUE "0. Exit".
           05 LINE 16 COL 05 VALUE "Choice: ".
           05 LINE 16 COL 14 PIC X USING WS-MENU-CHOICE.
           05 LINE 18 COL 05 PIC X(70) FROM WS-MESSAGE
              FOREGROUND-COLOR COB-COLOR-YELLOW HIGHLIGHT.

       01  SCR-ID-PROMPT BACKGROUND-COLOR COB-COLOR-BLACK
                         FOREGROUND-COLOR COB-COLOR-WHITE.
           05 LINE 01 COL 01 BLANK SCREEN.
           05 LINE 03 COL 05 VALUE "Enter Person ID (0 to cancel): ".
           05 LINE 03 COL 37 PIC Z(7)9 USING WS-EDIT-ID.
           05 LINE 05 COL 05 PIC X(70) FROM WS-MESSAGE
              FOREGROUND-COLOR COB-COLOR-YELLOW HIGHLIGHT.

       01  SCR-PERSON-FORM BACKGROUND-COLOR COB-COLOR-BLACK
                           FOREGROUND-COLOR COB-COLOR-WHITE.
           05 LINE 01 COL 01 BLANK SCREEN.
           05 LINE 01 COL 01 VALUE
              "---------------- PERSON DETAILS ----------------".
           05 LINE 02 COL 01 VALUE "ID      : ".
           05 LINE 02 COL 11 PIC Z(7)9
              FROM PERSON-ID OF WS-PERSON-REC.
           05 LINE 02 COL 25 VALUE "Status (A/I): ".
           05 LINE 02 COL 40 PIC X
              USING PERSON-STATUS OF WS-PERSON-REC.
           05 LINE 03 COL 01 VALUE "Title   : ".
           05 LINE 03 COL 11 PIC X(10)
              USING PERSON-TITLE OF WS-PERSON-REC.
           05 LINE 03 COL 25 VALUE "Gender(M/F/O/U): ".
           05 LINE 03 COL 42 PIC X
              USING PERSON-GENDER OF WS-PERSON-REC.
           05 LINE 04 COL 01 VALUE "First   : ".
           05 LINE 04 COL 11 PIC X(30)
              USING PERSON-FIRST-NAME OF WS-PERSON-REC.
           05 LINE 05 COL 01 VALUE "Middle  : ".
           05 LINE 05 COL 11 PIC X(30)
              USING PERSON-MIDDLE-NAME OF WS-PERSON-REC.
           05 LINE 06 COL 01 VALUE "Last    : ".
           05 LINE 06 COL 11 PIC X(40)
              USING PERSON-LAST-NAME OF WS-PERSON-REC.
           05 LINE 07 COL 01 VALUE "Prefer  : ".
           05 LINE 07 COL 11 PIC X(30)
              USING PERSON-PREFERRED-NAME OF WS-PERSON-REC.
           05 LINE 08 COL 01 VALUE "DOB YMD : ".
           05 LINE 08 COL 11 PIC 9(08)
              USING PERSON-DATE-OF-BIRTH OF WS-PERSON-REC.
           05 LINE 08 COL 25 VALUE "(YYYYMMDD)".
           05 LINE 09 COL 01 VALUE "Email   : ".
           05 LINE 09 COL 11 PIC X(50)
              USING PERSON-EMAIL OF WS-PERSON-REC.
           05 LINE 10 COL 01 VALUE "Phone   : ".
           05 LINE 10 COL 11 PIC X(20)
              USING PERSON-PHONE OF WS-PERSON-REC.
           05 LINE 10 COL 35 VALUE "Mobile: ".
           05 LINE 10 COL 43 PIC X(20)
              USING PERSON-MOBILE OF WS-PERSON-REC.
           05 LINE 12 COL 01 VALUE "-- Physical address --".
           05 LINE 13 COL 01 VALUE "Line 1  : ".
           05 LINE 13 COL 11 PIC X(40)
              USING PHYS-LINE-1 OF WS-PERSON-REC.
           05 LINE 14 COL 01 VALUE "Line 2  : ".
           05 LINE 14 COL 11 PIC X(40)
              USING PHYS-LINE-2 OF WS-PERSON-REC.
           05 LINE 15 COL 01 VALUE "City    : ".
           05 LINE 15 COL 11 PIC X(30)
              USING PHYS-CITY OF WS-PERSON-REC.
           05 LINE 16 COL 01 VALUE "State   : ".
           05 LINE 16 COL 11 PIC X(30)
              USING PHYS-STATE-PROV OF WS-PERSON-REC.
           05 LINE 16 COL 45 VALUE "Zip: ".
           05 LINE 16 COL 50 PIC X(15)
              USING PHYS-POSTAL-CODE OF WS-PERSON-REC.
           05 LINE 17 COL 01 VALUE "Country : ".
           05 LINE 17 COL 11 PIC X(30)
              USING PHYS-COUNTRY OF WS-PERSON-REC.
           05 LINE 18 COL 01 VALUE "Postal same as physical (Y/N): ".
           05 LINE 18 COL 32 PIC X
              USING POSTAL-SAME-AS-PHYSICAL OF WS-PERSON-REC.
           05 LINE 19 COL 01 VALUE
              "-- Postal address (if different) --".
           05 LINE 20 COL 01 VALUE "Line 1  : ".
           05 LINE 20 COL 11 PIC X(40)
              USING POST-LINE-1 OF WS-PERSON-REC.
           05 LINE 21 COL 01 VALUE "Line 2  : ".
           05 LINE 21 COL 11 PIC X(40)
              USING POST-LINE-2 OF WS-PERSON-REC.
           05 LINE 22 COL 01 VALUE "City    : ".
           05 LINE 22 COL 11 PIC X(30)
              USING POST-CITY OF WS-PERSON-REC.
           05 LINE 23 COL 01 VALUE "State   : ".
           05 LINE 23 COL 11 PIC X(30)
              USING POST-STATE-PROV OF WS-PERSON-REC.
           05 LINE 23 COL 45 VALUE "Zip: ".
           05 LINE 23 COL 50 PIC X(15)
              USING POST-POSTAL-CODE OF WS-PERSON-REC.
           05 LINE 24 COL 01 VALUE "Country : ".
           05 LINE 24 COL 11 PIC X(30)
              USING POST-COUNTRY OF WS-PERSON-REC.

       01  SCR-NOTES-CONFIRM BACKGROUND-COLOR COB-COLOR-BLACK
                             FOREGROUND-COLOR COB-COLOR-WHITE.
           05 LINE 01 COL 01 BLANK SCREEN.
           05 LINE 02 COL 01 VALUE "Notes   : ".
           05 LINE 02 COL 11 PIC X(60)
              USING PERSON-NOTES OF WS-PERSON-REC.
           05 LINE 04 COL 01 VALUE "Save this person? (Y/N): ".
           05 LINE 04 COL 26 PIC X USING WS-CONFIRM.
           05 LINE 06 COL 01 PIC X(70) FROM WS-MESSAGE
              FOREGROUND-COLOR COB-COLOR-YELLOW HIGHLIGHT.

       01  SCR-VIEW BACKGROUND-COLOR COB-COLOR-BLACK
                    FOREGROUND-COLOR COB-COLOR-WHITE.
           05 LINE 01 COL 01 BLANK SCREEN.
           05 LINE 01 COL 01 VALUE
              "==================== VIEW PERSON ====================".
           05 LINE 02 COL 01 VALUE "ID      : ".
           05 LINE 02 COL 11 PIC Z(7)9
              FROM PERSON-ID OF WS-PERSON-REC.
           05 LINE 02 COL 25 VALUE "Status: ".
           05 LINE 02 COL 34 PIC X
              FROM PERSON-STATUS OF WS-PERSON-REC.
           05 LINE 03 COL 01 VALUE "Name    : ".
           05 LINE 03 COL 11 PIC X(10)
              FROM PERSON-TITLE OF WS-PERSON-REC.
           05 LINE 03 COL 22 PIC X(20)
              FROM PERSON-FIRST-NAME OF WS-PERSON-REC.
           05 LINE 03 COL 43 PIC X(20)
              FROM PERSON-LAST-NAME OF WS-PERSON-REC.
           05 LINE 04 COL 01 VALUE "Middle  : ".
           05 LINE 04 COL 11 PIC X(30)
              FROM PERSON-MIDDLE-NAME OF WS-PERSON-REC.
           05 LINE 05 COL 01 VALUE "Prefer  : ".
           05 LINE 05 COL 11 PIC X(30)
              FROM PERSON-PREFERRED-NAME OF WS-PERSON-REC.
           05 LINE 06 COL 01 VALUE "DOB     : ".
           05 LINE 06 COL 11 PIC 9999/99/99
              FROM PERSON-DATE-OF-BIRTH OF WS-PERSON-REC.
           05 LINE 06 COL 25 VALUE "Gender: ".
           05 LINE 06 COL 34 PIC X
              FROM PERSON-GENDER OF WS-PERSON-REC.
           05 LINE 07 COL 01 VALUE "Email   : ".
           05 LINE 07 COL 11 PIC X(50)
              FROM PERSON-EMAIL OF WS-PERSON-REC.
           05 LINE 08 COL 01 VALUE "Phone   : ".
           05 LINE 08 COL 11 PIC X(20)
              FROM PERSON-PHONE OF WS-PERSON-REC.
           05 LINE 08 COL 35 VALUE "Mobile: ".
           05 LINE 08 COL 43 PIC X(20)
              FROM PERSON-MOBILE OF WS-PERSON-REC.
           05 LINE 10 COL 01 VALUE "PHYSICAL ADDRESS".
           05 LINE 11 COL 03 PIC X(40)
              FROM PHYS-LINE-1 OF WS-PERSON-REC.
           05 LINE 12 COL 03 PIC X(40)
              FROM PHYS-LINE-2 OF WS-PERSON-REC.
           05 LINE 13 COL 03 PIC X(30)
              FROM PHYS-CITY OF WS-PERSON-REC.
           05 LINE 13 COL 35 PIC X(20)
              FROM PHYS-STATE-PROV OF WS-PERSON-REC.
           05 LINE 13 COL 56 PIC X(12)
              FROM PHYS-POSTAL-CODE OF WS-PERSON-REC.
           05 LINE 14 COL 03 PIC X(30)
              FROM PHYS-COUNTRY OF WS-PERSON-REC.
           05 LINE 15 COL 01 VALUE "POSTAL ADDRESS (same Y/N): ".
           05 LINE 15 COL 28 PIC X
              FROM POSTAL-SAME-AS-PHYSICAL OF WS-PERSON-REC.
           05 LINE 16 COL 03 PIC X(40)
              FROM POST-LINE-1 OF WS-PERSON-REC.
           05 LINE 17 COL 03 PIC X(40)
              FROM POST-LINE-2 OF WS-PERSON-REC.
           05 LINE 18 COL 03 PIC X(30)
              FROM POST-CITY OF WS-PERSON-REC.
           05 LINE 18 COL 35 PIC X(20)
              FROM POST-STATE-PROV OF WS-PERSON-REC.
           05 LINE 18 COL 56 PIC X(12)
              FROM POST-POSTAL-CODE OF WS-PERSON-REC.
           05 LINE 19 COL 03 PIC X(30)
              FROM POST-COUNTRY OF WS-PERSON-REC.
           05 LINE 21 COL 01 VALUE "Notes   : ".
           05 LINE 21 COL 11 PIC X(60)
              FROM PERSON-NOTES OF WS-PERSON-REC.
           05 LINE 23 COL 01 VALUE "Press Enter to continue...".
           05 LINE 23 COL 28 PIC X USING WS-PAUSE.

       01  SCR-SEARCH BACKGROUND-COLOR COB-COLOR-BLACK
                      FOREGROUND-COLOR COB-COLOR-WHITE.
           05 LINE 01 COL 01 BLANK SCREEN.
           05 LINE 03 COL 05 PIC X(28) FROM WS-SEARCH-LABEL.
           05 LINE 03 COL 34 PIC X(40) USING WS-SEARCH-TEXT.
           05 LINE 05 COL 05 PIC X(70) FROM WS-MESSAGE
              FOREGROUND-COLOR COB-COLOR-YELLOW HIGHLIGHT.

       01  SCR-PAUSE-LINE.
           05 LINE 24 COL 01 VALUE "Press Enter to continue...".
           05 LINE 24 COL 28 PIC X USING WS-PAUSE.

       PROCEDURE DIVISION.
       000-MAIN.
           PERFORM 100-INIT
           PERFORM UNTIL WS-MENU-CHOICE = "0"
               MOVE SPACE TO WS-MENU-CHOICE
               DISPLAY SCR-MENU
               ACCEPT SCR-MENU
               EVALUATE FUNCTION UPPER-CASE(WS-MENU-CHOICE)
                   WHEN "1"
                       PERFORM 200-ADD-PERSON
                   WHEN "2"
                       PERFORM 300-VIEW-PERSON
                   WHEN "3"
                       PERFORM 400-UPDATE-PERSON
                   WHEN "4"
                       PERFORM 500-SOFT-DELETE
                   WHEN "5"
                       PERFORM 550-HARD-DELETE
                   WHEN "6"
                       PERFORM 600-LIST-PEOPLE
                   WHEN "7"
                       SET SEARCH-BY-NAME TO TRUE
                       MOVE "Last name contains: " TO WS-SEARCH-LABEL
                       PERFORM 700-SEARCH
                   WHEN "8"
                       SET SEARCH-BY-EMAIL TO TRUE
                       MOVE "Email contains: " TO WS-SEARCH-LABEL
                       PERFORM 700-SEARCH
                   WHEN "9"
                       SET SEARCH-BY-CITY TO TRUE
                       MOVE "City contains: " TO WS-SEARCH-LABEL
                       PERFORM 700-SEARCH
                   WHEN "E"
                       PERFORM 750-EXPORT-CSV
                   WHEN "0"
                       MOVE "Goodbye." TO WS-MESSAGE
                   WHEN OTHER
                       MOVE "Invalid choice - use 0-9 or E."
                           TO WS-MESSAGE
               END-EVALUATE
           END-PERFORM
           PERFORM 900-CLOSE
           DISPLAY SCR-CLEAR
           STOP RUN.

      *>================================================================
       100-INIT.
           SET ENVIRONMENT "COB_SCREEN_EXCEPTIONS" TO "Y"
           SET ENVIRONMENT "COB_SCREEN_ESC" TO "Y"
           ACCEPT WS-TODAY FROM DATE YYYYMMDD
           MOVE SPACES TO WS-MESSAGE
           OPEN I-O PEOPLE-FILE
           IF FS-NOT-FOUND
               OPEN OUTPUT PEOPLE-FILE
               IF NOT FS-OK
                   DISPLAY SCR-CLEAR
                   DISPLAY "Cannot create PEOPLE.DAT status="
                       WS-FILE-STATUS
                   STOP RUN
               END-IF
               CLOSE PEOPLE-FILE
               OPEN I-O PEOPLE-FILE
           END-IF
           IF NOT FS-OK
               DISPLAY SCR-CLEAR
               DISPLAY "Cannot open PEOPLE.DAT status=" WS-FILE-STATUS
               STOP RUN
           END-IF
           MOVE "File ready. Choose an option." TO WS-MESSAGE
           .

      *>================================================================
       200-ADD-PERSON.
           PERFORM 210-ALLOCATE-NEXT-ID
           IF WS-NEXT-ID = 0
               MOVE "Could not allocate a new ID." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           INITIALIZE WS-PERSON-REC
           MOVE WS-NEXT-ID TO PERSON-ID OF WS-PERSON-REC
           MOVE "A" TO PERSON-STATUS OF WS-PERSON-REC
           MOVE "U" TO PERSON-GENDER OF WS-PERSON-REC
           MOVE "Y" TO POSTAL-SAME-AS-PHYSICAL OF WS-PERSON-REC
           MOVE WS-TODAY TO PERSON-CREATED-DATE OF WS-PERSON-REC
           MOVE WS-TODAY TO PERSON-UPDATED-DATE OF WS-PERSON-REC
           MOVE SPACES TO WS-MESSAGE
           DISPLAY SCR-PERSON-FORM
           ACCEPT SCR-PERSON-FORM
           MOVE "N" TO WS-CONFIRM
           DISPLAY SCR-NOTES-CONFIRM
           ACCEPT SCR-NOTES-CONFIRM
           IF WS-CONFIRM NOT = "Y" AND WS-CONFIRM NOT = "y"
               MOVE "Add cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           PERFORM 800-NORMALIZE
           IF PERSON-LAST-NAME OF WS-PERSON-REC = SPACES
               MOVE "Last name is required. Add cancelled."
                   TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE WS-PERSON-REC TO PERSON-RECORD
           WRITE PERSON-RECORD
           IF FS-DUP-KEY
               MOVE "Duplicate ID - add failed." TO WS-MESSAGE
           ELSE
               IF FS-OK
                   MOVE PERSON-ID OF WS-PERSON-REC TO WS-ID-DISPLAY
                   STRING "Person " DELIMITED BY SIZE
                          WS-ID-DISPLAY DELIMITED BY SIZE
                          " added." DELIMITED BY SIZE
                       INTO WS-MESSAGE
               ELSE
                   STRING "Write failed, status=" DELIMITED BY SIZE
                          WS-FILE-STATUS DELIMITED BY SIZE
                       INTO WS-MESSAGE
               END-IF
           END-IF
           .

       210-ALLOCATE-NEXT-ID.
           MOVE 0 TO WS-NEXT-ID
           MOVE 0 TO PERSON-ID OF PERSON-RECORD
           SET WS-NOT-EOF TO TRUE
           START PEOPLE-FILE
               KEY IS >= PERSON-ID OF PERSON-RECORD
               INVALID KEY
                   MOVE 1 TO WS-NEXT-ID
                   EXIT PARAGRAPH
           END-START
           PERFORM UNTIL WS-EOF
               READ PEOPLE-FILE NEXT RECORD
                   AT END
                       SET WS-EOF TO TRUE
                   NOT AT END
                       IF PERSON-ID OF PERSON-RECORD > WS-NEXT-ID
                           MOVE PERSON-ID OF PERSON-RECORD
                               TO WS-NEXT-ID
                       END-IF
               END-READ
           END-PERFORM
           ADD 1 TO WS-NEXT-ID
           .

      *>================================================================
       300-VIEW-PERSON.
           MOVE 0 TO WS-EDIT-ID
           MOVE SPACES TO WS-MESSAGE
           DISPLAY SCR-ID-PROMPT
           ACCEPT SCR-ID-PROMPT
           IF WS-EDIT-ID = 0
               MOVE "View cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE WS-EDIT-ID TO PERSON-ID OF PERSON-RECORD
           READ PEOPLE-FILE
               INVALID KEY
                   MOVE "Person not found." TO WS-MESSAGE
                   EXIT PARAGRAPH
           END-READ
           IF PERSON-DELETED OF PERSON-RECORD
               MOVE "That person is marked deleted." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE PERSON-RECORD TO WS-PERSON-REC
           MOVE SPACE TO WS-PAUSE
           DISPLAY SCR-VIEW
           ACCEPT SCR-VIEW
           MOVE SPACES TO WS-MESSAGE
           .

      *>================================================================
       400-UPDATE-PERSON.
           MOVE 0 TO WS-EDIT-ID
           MOVE SPACES TO WS-MESSAGE
           DISPLAY SCR-ID-PROMPT
           ACCEPT SCR-ID-PROMPT
           IF WS-EDIT-ID = 0
               MOVE "Update cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE WS-EDIT-ID TO PERSON-ID OF PERSON-RECORD
           READ PEOPLE-FILE
               INVALID KEY
                   MOVE "Person not found." TO WS-MESSAGE
                   EXIT PARAGRAPH
           END-READ
           IF PERSON-DELETED OF PERSON-RECORD
               MOVE "Cannot update a deleted person." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE PERSON-RECORD TO WS-PERSON-REC
           MOVE SPACES TO WS-MESSAGE
           DISPLAY SCR-PERSON-FORM
           ACCEPT SCR-PERSON-FORM
           MOVE "N" TO WS-CONFIRM
           DISPLAY SCR-NOTES-CONFIRM
           ACCEPT SCR-NOTES-CONFIRM
           IF WS-CONFIRM NOT = "Y" AND WS-CONFIRM NOT = "y"
               MOVE "Update cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           PERFORM 800-NORMALIZE
           IF PERSON-LAST-NAME OF WS-PERSON-REC = SPACES
               MOVE "Last name is required. Update cancelled."
                   TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE WS-TODAY TO PERSON-UPDATED-DATE OF WS-PERSON-REC
           MOVE WS-PERSON-REC TO PERSON-RECORD
           REWRITE PERSON-RECORD
           IF FS-OK
               MOVE "Person updated." TO WS-MESSAGE
           ELSE
               STRING "Rewrite failed, status=" DELIMITED BY SIZE
                      WS-FILE-STATUS DELIMITED BY SIZE
                   INTO WS-MESSAGE
           END-IF
           .

      *>================================================================
       500-SOFT-DELETE.
           MOVE 0 TO WS-EDIT-ID
           MOVE SPACES TO WS-MESSAGE
           DISPLAY SCR-ID-PROMPT
           ACCEPT SCR-ID-PROMPT
           IF WS-EDIT-ID = 0
               MOVE "Soft-delete cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE WS-EDIT-ID TO PERSON-ID OF PERSON-RECORD
           READ PEOPLE-FILE
               INVALID KEY
                   MOVE "Person not found." TO WS-MESSAGE
                   EXIT PARAGRAPH
           END-READ
           IF PERSON-DELETED OF PERSON-RECORD
               MOVE "Person is already soft-deleted." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE PERSON-RECORD TO WS-PERSON-REC
           MOVE SPACE TO WS-PAUSE
           DISPLAY SCR-VIEW
           ACCEPT SCR-VIEW
           DISPLAY SCR-CLEAR
           DISPLAY "Type Y to confirm SOFT-DELETE (status=D): "
           ACCEPT WS-CONFIRM
           IF WS-CONFIRM NOT = "Y" AND WS-CONFIRM NOT = "y"
               MOVE "Soft-delete cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE "D" TO PERSON-STATUS OF PERSON-RECORD
           MOVE WS-TODAY TO PERSON-UPDATED-DATE OF PERSON-RECORD
           REWRITE PERSON-RECORD
           IF FS-OK
               MOVE "Person soft-deleted (status=D)." TO WS-MESSAGE
           ELSE
               STRING "Soft-delete failed, status=" DELIMITED BY SIZE
                      WS-FILE-STATUS DELIMITED BY SIZE
                   INTO WS-MESSAGE
           END-IF
           .

      *>================================================================
       550-HARD-DELETE.
           MOVE 0 TO WS-EDIT-ID
           MOVE SPACES TO WS-MESSAGE
           DISPLAY SCR-ID-PROMPT
           ACCEPT SCR-ID-PROMPT
           IF WS-EDIT-ID = 0
               MOVE "Hard-delete cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE WS-EDIT-ID TO PERSON-ID OF PERSON-RECORD
           READ PEOPLE-FILE
               INVALID KEY
                   MOVE "Person not found." TO WS-MESSAGE
                   EXIT PARAGRAPH
           END-READ
           MOVE PERSON-RECORD TO WS-PERSON-REC
           MOVE SPACE TO WS-PAUSE
           DISPLAY SCR-VIEW
           ACCEPT SCR-VIEW
           DISPLAY SCR-CLEAR
           DISPLAY
               "Type Y to PERMANENTLY remove this record (cannot undo): "
           ACCEPT WS-CONFIRM
           IF WS-CONFIRM NOT = "Y" AND WS-CONFIRM NOT = "y"
               MOVE "Hard-delete cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           DELETE PEOPLE-FILE RECORD
           IF FS-OK
               MOVE "Person permanently removed from file."
                   TO WS-MESSAGE
           ELSE
               STRING "Hard-delete failed, status=" DELIMITED BY SIZE
                      WS-FILE-STATUS DELIMITED BY SIZE
                   INTO WS-MESSAGE
           END-IF
           .

      *>================================================================
       600-LIST-PEOPLE.
           MOVE 0 TO WS-LIST-COUNT
           MOVE 0 TO PERSON-ID OF PERSON-RECORD
           SET WS-NOT-EOF TO TRUE
           PERFORM 620-SHOW-LIST-HEADERS
           START PEOPLE-FILE
               KEY IS >= PERSON-ID OF PERSON-RECORD
               INVALID KEY
                   DISPLAY "  (no records)" AT LINE 4 COLUMN 1
                   MOVE SPACE TO WS-PAUSE
                   DISPLAY SCR-PAUSE-LINE
                   ACCEPT SCR-PAUSE-LINE
                   MOVE "No people on file." TO WS-MESSAGE
                   EXIT PARAGRAPH
           END-START
           PERFORM UNTIL WS-EOF
               READ PEOPLE-FILE NEXT RECORD
                   AT END
                       SET WS-EOF TO TRUE
                   NOT AT END
                       IF NOT PERSON-DELETED OF PERSON-RECORD
                           ADD 1 TO WS-LIST-COUNT
                           PERFORM 630-FORMAT-LIST-LINE
                           DISPLAY WS-LIST-LINE
                               AT LINE WS-LIST-ROW-NUM COLUMN 1
                           ADD 1 TO WS-LIST-ROW-NUM
                           IF WS-LIST-ROW-NUM > 22
                               MOVE SPACE TO WS-PAUSE
                               DISPLAY SCR-PAUSE-LINE
                               ACCEPT SCR-PAUSE-LINE
                               PERFORM 620-SHOW-LIST-HEADERS
                           END-IF
                       END-IF
               END-READ
           END-PERFORM
           IF WS-LIST-COUNT = 0
               DISPLAY "  (no active records)" AT LINE 4 COLUMN 1
           END-IF
           MOVE SPACE TO WS-PAUSE
           DISPLAY SCR-PAUSE-LINE
           ACCEPT SCR-PAUSE-LINE
           MOVE WS-LIST-COUNT TO WS-ID-DISPLAY
           STRING "Listed " DELIMITED BY SIZE
                  WS-ID-DISPLAY DELIMITED BY SIZE
                  " people." DELIMITED BY SIZE
               INTO WS-MESSAGE
           .

       620-SHOW-LIST-HEADERS.
           DISPLAY SCR-CLEAR
           DISPLAY WS-LIST-HDR-1 AT LINE 1 COLUMN 1
               WITH FOREGROUND-COLOR COB-COLOR-CYAN HIGHLIGHT
           DISPLAY WS-LIST-HDR-2 AT LINE 2 COLUMN 1
               WITH FOREGROUND-COLOR COB-COLOR-CYAN
           MOVE 3 TO WS-LIST-ROW-NUM
           .

       630-FORMAT-LIST-LINE.
      *> Build one fixed-width row from PERSON-RECORD.
      *> Note: use (field OF record) before (1:n) — otherwise
      *> FIELD OF RECORD(1:n) slices the whole record, not the field.
           MOVE SPACES TO WS-LIST-LINE
           MOVE PERSON-ID OF PERSON-RECORD TO WS-ID-DISPLAY
           MOVE WS-ID-DISPLAY TO WS-LL-ID
           MOVE PERSON-STATUS OF PERSON-RECORD TO WS-LL-STATUS
           MOVE PERSON-LAST-NAME OF PERSON-RECORD TO WS-LL-LAST
           MOVE PERSON-FIRST-NAME OF PERSON-RECORD TO WS-LL-FIRST
           MOVE PHYS-CITY OF PERSON-RECORD TO WS-LL-CITY
           MOVE PERSON-EMAIL OF PERSON-RECORD TO WS-LL-EMAIL
           .

      *>================================================================
       700-SEARCH.
           MOVE SPACES TO WS-SEARCH-TEXT WS-MESSAGE
           DISPLAY SCR-SEARCH
           ACCEPT SCR-SEARCH
           IF WS-SEARCH-TEXT = SPACES
               MOVE "Search cancelled." TO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(WS-SEARCH-TEXT))
               TO WS-WORK-SEARCH
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-WORK-SEARCH))
               TO WS-NEEDLE-LEN
           MOVE 0 TO WS-FOUND-COUNT
           MOVE 0 TO PERSON-ID OF PERSON-RECORD
           SET WS-NOT-EOF TO TRUE
           PERFORM 620-SHOW-LIST-HEADERS
           START PEOPLE-FILE
               KEY IS >= PERSON-ID OF PERSON-RECORD
               INVALID KEY
                   MOVE "No people on file." TO WS-MESSAGE
                   EXIT PARAGRAPH
           END-START
           PERFORM UNTIL WS-EOF
               READ PEOPLE-FILE NEXT RECORD
                   AT END
                       SET WS-EOF TO TRUE
                   NOT AT END
                       IF NOT PERSON-DELETED OF PERSON-RECORD
                           PERFORM 705-LOAD-HAYSTACK
                           PERFORM 710-CONTAINS
                           IF WS-MATCH
                               ADD 1 TO WS-FOUND-COUNT
                               PERFORM 630-FORMAT-LIST-LINE
                               DISPLAY WS-LIST-LINE
                                   AT LINE WS-LIST-ROW-NUM COLUMN 1
                               ADD 1 TO WS-LIST-ROW-NUM
                               IF WS-LIST-ROW-NUM > 22
                                   MOVE SPACE TO WS-PAUSE
                                   DISPLAY SCR-PAUSE-LINE
                                   ACCEPT SCR-PAUSE-LINE
                                   PERFORM 620-SHOW-LIST-HEADERS
                               END-IF
                           END-IF
                       END-IF
               END-READ
           END-PERFORM
           IF WS-FOUND-COUNT = 0
               DISPLAY "  (no matches)" AT LINE 4 COLUMN 1
           END-IF
           MOVE SPACE TO WS-PAUSE
           DISPLAY SCR-PAUSE-LINE
           ACCEPT SCR-PAUSE-LINE
           MOVE WS-FOUND-COUNT TO WS-ID-DISPLAY
           STRING "Found " DELIMITED BY SIZE
                  WS-ID-DISPLAY DELIMITED BY SIZE
                  " match(es)." DELIMITED BY SIZE
               INTO WS-MESSAGE
           .

       705-LOAD-HAYSTACK.
           MOVE SPACES TO WS-HAYSTACK
           EVALUATE TRUE
               WHEN SEARCH-BY-NAME
                   MOVE FUNCTION UPPER-CASE(
                       FUNCTION TRIM(
                           PERSON-LAST-NAME OF PERSON-RECORD))
                       TO WS-HAYSTACK
               WHEN SEARCH-BY-EMAIL
                   MOVE FUNCTION UPPER-CASE(
                       FUNCTION TRIM(
                           PERSON-EMAIL OF PERSON-RECORD))
                       TO WS-HAYSTACK
               WHEN SEARCH-BY-CITY
                   MOVE FUNCTION UPPER-CASE(
                       FUNCTION TRIM(
                           PHYS-CITY OF PERSON-RECORD))
                       TO WS-HAYSTACK
               WHEN OTHER
                   MOVE SPACES TO WS-HAYSTACK
           END-EVALUATE
           .

       710-CONTAINS.
           SET WS-NO-MATCH TO TRUE
           IF WS-NEEDLE-LEN = 0
               EXIT PARAGRAPH
           END-IF
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-HAYSTACK))
               TO WS-HAY-LEN
           IF WS-HAY-LEN < WS-NEEDLE-LEN
               EXIT PARAGRAPH
           END-IF
           PERFORM VARYING WS-SCAN-POS FROM 1 BY 1
               UNTIL WS-SCAN-POS > (WS-HAY-LEN - WS-NEEDLE-LEN + 1)
                  OR WS-MATCH
               IF WS-HAYSTACK(WS-SCAN-POS:WS-NEEDLE-LEN)
                      = WS-WORK-SEARCH(1:WS-NEEDLE-LEN)
                   SET WS-MATCH TO TRUE
               END-IF
           END-PERFORM
           .

      *>================================================================
       750-EXPORT-CSV.
           MOVE 0 TO WS-EXPORT-COUNT
           OPEN OUTPUT CSV-FILE
           IF NOT CSV-OK
               STRING "Cannot create PEOPLE.CSV status="
                   DELIMITED BY SIZE
                   WS-CSV-STATUS DELIMITED BY SIZE
                   INTO WS-MESSAGE
               EXIT PARAGRAPH
           END-IF
           MOVE
               "ID,Status,Title,FirstName,MiddleName,LastName,"
               & "PreferredName,DateOfBirth,Gender,Email,Phone,Mobile,"
               & "PhysLine1,PhysLine2,PhysCity,PhysState,PhysPostal,"
               & "PhysCountry,PostalSame,PostLine1,PostLine2,PostCity,"
               & "PostState,PostPostal,PostCountry,Notes,"
               & "CreatedDate,UpdatedDate"
               TO CSV-RECORD
           WRITE CSV-RECORD
           MOVE 0 TO PERSON-ID OF PERSON-RECORD
           SET WS-NOT-EOF TO TRUE
           START PEOPLE-FILE
               KEY IS >= PERSON-ID OF PERSON-RECORD
               INVALID KEY
                   CLOSE CSV-FILE
                   MOVE "No people to export." TO WS-MESSAGE
                   EXIT PARAGRAPH
           END-START
           PERFORM UNTIL WS-EOF
               READ PEOPLE-FILE NEXT RECORD
                   AT END
                       SET WS-EOF TO TRUE
                   NOT AT END
                       IF NOT PERSON-DELETED OF PERSON-RECORD
                           PERFORM 760-WRITE-CSV-ROW
                           ADD 1 TO WS-EXPORT-COUNT
                       END-IF
               END-READ
           END-PERFORM
           CLOSE CSV-FILE
           MOVE WS-EXPORT-COUNT TO WS-ID-DISPLAY
           STRING "Exported " DELIMITED BY SIZE
                  WS-ID-DISPLAY DELIMITED BY SIZE
                  " row(s) to PEOPLE.CSV" DELIMITED BY SIZE
               INTO WS-MESSAGE
           .

       760-WRITE-CSV-ROW.
           MOVE 1 TO WS-CSV-POS
           MOVE SPACES TO WS-CSV-LINE
           MOVE PERSON-ID OF PERSON-RECORD TO WS-ID-DISPLAY
           MOVE FUNCTION TRIM(WS-ID-DISPLAY) TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-STATUS OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-TITLE OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-FIRST-NAME OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-MIDDLE-NAME OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-LAST-NAME OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-PREFERRED-NAME OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-DATE-OF-BIRTH OF PERSON-RECORD TO WS-DOB-TEXT
           MOVE WS-DOB-TEXT TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-GENDER OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-EMAIL OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-PHONE OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-MOBILE OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PHYS-LINE-1 OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PHYS-LINE-2 OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PHYS-CITY OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PHYS-STATE-PROV OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PHYS-POSTAL-CODE OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PHYS-COUNTRY OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE POSTAL-SAME-AS-PHYSICAL OF PERSON-RECORD
               TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE POST-LINE-1 OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE POST-LINE-2 OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE POST-CITY OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE POST-STATE-PROV OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE POST-POSTAL-CODE OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE POST-COUNTRY OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-NOTES OF PERSON-RECORD TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-CREATED-DATE OF PERSON-RECORD TO WS-DOB-TEXT
           MOVE WS-DOB-TEXT TO WS-CSV-FIELD
           PERFORM 770-APPEND-CSV-FIELD
           MOVE PERSON-UPDATED-DATE OF PERSON-RECORD TO WS-DOB-TEXT
           MOVE WS-DOB-TEXT TO WS-CSV-FIELD
           PERFORM 780-APPEND-CSV-FIELD-LAST
           MOVE WS-CSV-LINE TO CSV-RECORD
           WRITE CSV-RECORD
           .

       770-APPEND-CSV-FIELD.
           PERFORM 790-QUOTE-CSV-FIELD
           MOVE FUNCTION TRIM(WS-CSV-Q) TO WS-CSV-PIECE
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-CSV-PIECE))
               TO WS-FLD-LEN
           IF WS-FLD-LEN = 0
               MOVE 2 TO WS-FLD-LEN
               MOVE '""' TO WS-CSV-PIECE
           END-IF
           MOVE WS-CSV-PIECE(1:WS-FLD-LEN)
               TO WS-CSV-LINE(WS-CSV-POS:WS-FLD-LEN)
           ADD WS-FLD-LEN TO WS-CSV-POS
           MOVE "," TO WS-CSV-LINE(WS-CSV-POS:1)
           ADD 1 TO WS-CSV-POS
           .

       780-APPEND-CSV-FIELD-LAST.
           PERFORM 790-QUOTE-CSV-FIELD
           MOVE FUNCTION TRIM(WS-CSV-Q) TO WS-CSV-PIECE
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-CSV-PIECE))
               TO WS-FLD-LEN
           IF WS-FLD-LEN = 0
               MOVE 2 TO WS-FLD-LEN
               MOVE '""' TO WS-CSV-PIECE
           END-IF
           MOVE WS-CSV-PIECE(1:WS-FLD-LEN)
               TO WS-CSV-LINE(WS-CSV-POS:WS-FLD-LEN)
           .

       790-QUOTE-CSV-FIELD.
      *> RFC-style: wrap in quotes; double any embedded quotes
           MOVE SPACES TO WS-CSV-Q
           MOVE 1 TO WS-J
           MOVE '"' TO WS-CSV-Q(WS-J:1)
           ADD 1 TO WS-J
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-CSV-FIELD))
               TO WS-FLD-LEN
           IF WS-FLD-LEN = 0
               MOVE '""' TO WS-CSV-Q
               EXIT PARAGRAPH
           END-IF
           PERFORM VARYING WS-I FROM 1 BY 1
               UNTIL WS-I > WS-FLD-LEN
               IF WS-CSV-FIELD(WS-I:1) = '"'
                   MOVE '""' TO WS-CSV-Q(WS-J:2)
                   ADD 2 TO WS-J
               ELSE
                   MOVE WS-CSV-FIELD(WS-I:1) TO WS-CSV-Q(WS-J:1)
                   ADD 1 TO WS-J
               END-IF
           END-PERFORM
           MOVE '"' TO WS-CSV-Q(WS-J:1)
           .

      *>================================================================
       800-NORMALIZE.
           IF PERSON-STATUS OF WS-PERSON-REC = "a"
               MOVE "A" TO PERSON-STATUS OF WS-PERSON-REC
           END-IF
           IF PERSON-STATUS OF WS-PERSON-REC = "i"
               MOVE "I" TO PERSON-STATUS OF WS-PERSON-REC
           END-IF
           IF PERSON-GENDER OF WS-PERSON-REC = "m"
               MOVE "M" TO PERSON-GENDER OF WS-PERSON-REC
           END-IF
           IF PERSON-GENDER OF WS-PERSON-REC = "f"
               MOVE "F" TO PERSON-GENDER OF WS-PERSON-REC
           END-IF
           IF PERSON-GENDER OF WS-PERSON-REC = "o"
               MOVE "O" TO PERSON-GENDER OF WS-PERSON-REC
           END-IF
           IF PERSON-GENDER OF WS-PERSON-REC = "u"
               MOVE "U" TO PERSON-GENDER OF WS-PERSON-REC
           END-IF
           IF POSTAL-SAME-AS-PHYSICAL OF WS-PERSON-REC = "y"
               MOVE "Y" TO POSTAL-SAME-AS-PHYSICAL OF WS-PERSON-REC
           END-IF
           IF POSTAL-SAME-AS-PHYSICAL OF WS-PERSON-REC = "n"
               MOVE "N" TO POSTAL-SAME-AS-PHYSICAL OF WS-PERSON-REC
           END-IF
           IF POSTAL-SAME-AS-PHYSICAL OF WS-PERSON-REC = "Y"
               MOVE PHYSICAL-ADDRESS OF WS-PERSON-REC
                   TO POSTAL-ADDRESS OF WS-PERSON-REC
           END-IF
           .

      *>================================================================
       900-CLOSE.
           CLOSE PEOPLE-FILE
           .

       END PROGRAM PEOPLE.
