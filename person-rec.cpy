      *>*****************************************************************
      *> Elementary fields for a Person master record (under a 01 level)*
      *> Used by PEOPLE.CBL  /  file PEOPLE.DAT (indexed by PERSON-ID)  *
      *>*****************************************************************
           05  PERSON-ID                   PIC 9(08).
           05  PERSON-STATUS               PIC X(01).
               88  PERSON-ACTIVE           VALUE "A".
               88  PERSON-INACTIVE         VALUE "I".
               88  PERSON-DELETED          VALUE "D".
           05  PERSON-TITLE                PIC X(10).
           05  PERSON-FIRST-NAME           PIC X(30).
           05  PERSON-MIDDLE-NAME          PIC X(30).
           05  PERSON-LAST-NAME            PIC X(40).
           05  PERSON-PREFERRED-NAME       PIC X(30).
           05  PERSON-DATE-OF-BIRTH        PIC 9(08).
           05  PERSON-GENDER               PIC X(01).
               88  GENDER-MALE             VALUE "M".
               88  GENDER-FEMALE           VALUE "F".
               88  GENDER-OTHER            VALUE "O".
               88  GENDER-UNSPECIFIED      VALUE "U" " ".
           05  PERSON-EMAIL                PIC X(60).
           05  PERSON-PHONE                PIC X(20).
           05  PERSON-MOBILE               PIC X(20).
           05  PHYSICAL-ADDRESS.
               10  PHYS-LINE-1             PIC X(40).
               10  PHYS-LINE-2             PIC X(40).
               10  PHYS-CITY               PIC X(30).
               10  PHYS-STATE-PROV         PIC X(30).
               10  PHYS-POSTAL-CODE        PIC X(15).
               10  PHYS-COUNTRY            PIC X(30).
           05  POSTAL-SAME-AS-PHYSICAL     PIC X(01).
               88  POSTAL-IS-SAME          VALUE "Y".
               88  POSTAL-IS-DIFFERENT     VALUE "N".
           05  POSTAL-ADDRESS.
               10  POST-LINE-1             PIC X(40).
               10  POST-LINE-2             PIC X(40).
               10  POST-CITY               PIC X(30).
               10  POST-STATE-PROV         PIC X(30).
               10  POST-POSTAL-CODE        PIC X(15).
               10  POST-COUNTRY            PIC X(30).
           05  PERSON-NOTES                PIC X(80).
           05  PERSON-CREATED-DATE         PIC 9(08).
           05  PERSON-UPDATED-DATE         PIC 9(08).
