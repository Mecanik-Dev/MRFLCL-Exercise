       CBL NOADATA,NOADV,APOST,ARITH(COMPAT),AWO,BUFSIZE(4096)
       CBL NOCICS,CODEPAGE(1140),NOCOMPILE(S),NOCURRENCY,DATA(31)
       CBL NODATEPROC,NODBCS,NODECK,NODIAGTRUNC,NODLL
       CBL NODUMP,DYNAM,NOEXIT,NOEXPORTALL,NOFASTSRT,FLAG(I,I)
       CBL NOFLAGSTD,INTDATE(ANSI),LANGUAGE(UENGLISH),NOLIB
       CBL LINECOUNT(77),NOLIST,MAP,NONAME,NSYMBOL(DBCS)
       CBL NONUMBER,NUMPROC(NOPFD),OBJECT,OFFSET,OPTIMIZE(STD)
       CBL OUTDD(SYSOUT),PGMNAME(COMPAT),RENT,RMODE(AUTO)
       CBL NOSEQUENCE,SIZE(2097152),SOURCE,SPACE(1),NOSQL,NOSSRANGE
       CBL NOTERMINAL,NOTEST,NOTHREAD,TRUNC(OPT),NOVBREF,NOWORD
       CBL XREF(FULL),YEARWINDOW(1900),ZWB
      **
      **LINKOPT: XREF
      **
      *****************************************************************
      **     I D E N T I F I C A T I O N   D I V I S I O N
      *****************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    MRFLCL.
       AUTHOR.        ROSS BURNETT.
       INSTALLATION.  CA-MMIS.
       DATE-WRITTEN.
       DATE-COMPILED.
      *****************************************************************
      **
      ** PROGRAM:    MRFLCL  --  READS LIST OF CODES (SINGLE AND RANGES)
      **                         AND COMBINES THEM INTO RANGES IN A
      **                         TABLE.
      **
      **  INPUT FILES:
      **      I-CDLIST: I-CODELIST-FILE
      **
      **  OUTPUT FILES:
      **      NONE
      **
      **  LINKAGE:
      **      TBLCL - TABLE OF CODE LIST
      **
      **  OUTPUT REPORTS:
      **
      **  JCL OPTIONS/LINKAGE:
      **      NONE.
      **
      ** PROGRAM INTERNALS:
      **
      **      INCLUDES:  STANDARD ABEND
      **
      **        TABLES:  NONE
      **
      **   CALLED PGMS:  PGMABORT --  FORCE USER ABEND
      **
      ** * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *****************************************************************
      **          E N V I R O N M E N T    D I V I S I O N
      *****************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.

       FILE-CONTROL.

           SELECT I-CODELIST-FILE ASSIGN ICDLIST
                                  STATUS W-FILE-STATUS.


      *****************************************************************
      **                D A T A   D I V I S I O N
      *****************************************************************
       DATA DIVISION.
       FILE SECTION.

      *****************************************************************
      **  FD  I-CODELIST-FILE                       DDNAME - I-CDLIST
      *****************************************************************
      **
       FD  I-CODELIST-FILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           LABEL RECORDS ARE STANDARD.
       01  I-CODELIST-REC                  PIC X(80).

      **
      *****************************************************************
      **         W O R K I N G   S T O R A G E   S E C T I O N
      *****************************************************************

       WORKING-STORAGE SECTION.

       01  WS-START PIC X(36)
                    VALUE 'MRFLCL WORKING STORAGE STARTS HERE'.

      **
      **              ****************************
      **              **       ACCUMULATORS      **
      **              ****************************

       01  ACCUMULATORS.

           05  A-CODELIST-RECS-READ        PIC 9(04)  VALUE 0.


      **              ****************************
      **              **        CONSTANTS        **
      **              ****************************
       01  CONSTANTS.

           05  C-ABEND-CODE COMP           PIC S9(04) VALUE +16.
           05  C-PROGRAM-ID                PIC X(08)  VALUE 'MRFLCL'.

      **              ****************************
      **              **        SWITCHES         **
      **              ****************************
       01  SWITCHES.

         02  S-ADD-NEW-ENTRY               PIC X(01) VALUE 'N'.
           88  S-ADD-NEW-ENTRY-NO              VALUE 'N'.
           88  S-ADD-NEW-ENTRY-YES             VALUE 'Y'.

         02  S-DEBUG                       PIC X(01) VALUE 'N'.
           88  S-DEBUG-NO                      VALUE 'N'.
           88  S-DEBUG-YES                     VALUE 'Y'.

         02  S-END-DATE                    PIC X(01) VALUE 'N'.
           88  S-END-DATE-NO                   VALUE 'N'.
           88  S-END-DATE-YES                  VALUE 'Y'.

         02  S-CODELIST-EOF                PIC X(01) VALUE 'N'.
           88  S-CODELIST-EOF-NO               VALUE 'N'.
           88  S-CODELIST-EOF-YES              VALUE 'Y'.

         02  S-TBL-DISPLAYED               PIC X(01) VALUE 'N'.
           88  S-TBL-DISPLAYED-NO              VALUE 'N'.
           88  S-TBL-DISPLAYED-YES             VALUE 'Y'.


      **              ****************************
      **              **       WORK AREAS        **
      **              ****************************

         02  W-FILE-STATUS                 PIC X(02).
             88  W-FILE-STATUS-IS-BAD          VALUE '35'.

         02  W-CL-REC.
           03  W-CL-RANGE                  PIC X(11).
           03                              PIC X(69).

         02  W-RUN-DATE.
             03  W-RUN-DATE-CC             PIC 9(02).
             03  W-RUN-DATE-YYMMDD         PIC 9(06).
         02  W-RUN-TIME.
             03  W-RUN-TIME-HH             PIC X(02).
             03  W-RUN-TIME-MM             PIC X(02).
             03  W-RUN-TIME-SS             PIC X(02).
             03  W-RUN-TIME-CC             PIC X(02).

         02  W-SORT-DATA.
           03  W-SORT-NUM-ENTRIES          PIC S9(04) COMP VALUE +0.
           03  W-SORT-ENTRY-LENGTH         PIC S9(04) COMP.
           03  W-SORT-KEY-LENGTH           PIC S9(04) COMP.
           03  W-SORT-RKP                  PIC S9(04) COMP VALUE +0.
           03  W-SORT-SEQ-TYPE             PIC X(01)       VALUE 'A'.

         02  W-SUB1                        PIC 9(03).
         02  W-SUB2                        PIC 9(03).

         02  W-PREV-CODE                   PIC X(05)  VALUE SPACE.

      *****************************************************************
       LINKAGE SECTION.

       ++INCLUDE TBLCL

      *****************************************************************
       PROCEDURE DIVISION USING CLA-CODE-LIST-AREA.

           PERFORM 1000-INITIALIZATION
           PERFORM 2000-MAINLINE UNTIL S-CODELIST-EOF-YES
           PERFORM 3000-FINALIZATION
           GOBACK
           .

      ***************************************************************
       1000-INITIALIZATION.

           ACCEPT W-RUN-DATE FROM DATE
           ACCEPT W-RUN-TIME FROM TIME
           DISPLAY ' '
           DISPLAY '***** MRFLCL - LOAD CODE LIST *****'

           OPEN INPUT I-CODELIST-FILE
           IF W-FILE-STATUS-IS-BAD
             SET CLW-LOAD-STATUS-IS-BAD TO TRUE
             DISPLAY 'UNABLE TO OPEN CODE LIST FILE'
             GOBACK
           END-IF
           .

      ***************************************************************
       2000-MAINLINE.

           PERFORM 2100-READ-CODELIST

           SET CLX TO 1
           MOVE 1 TO CLW-ENTRY-COUNT
           MOVE CLR-CODE-LIST-REC TO CLT-ENTRY (1)
           INITIALIZE CLT-RUNTIME-VARIABLES (1)

           PERFORM 2100-READ-CODELIST

           PERFORM UNTIL S-CODELIST-EOF-YES

             EVALUATE TRUE
             WHEN CLR-CODE-FMT NOT = CLT-CODE-FMT (CLX)
               SET S-ADD-NEW-ENTRY-YES TO TRUE
             WHEN CLR-CODE-FMT-IS-AN
               IF (CLR-FROM-CODE-NUM-2-5 -
                   CLT-THRU-CODE-NUM-2-5 (CLX)) = 1
                 MOVE CLR-THRU-CODE TO CLT-THRU-CODE (CLX)
               ELSE
                 SET S-ADD-NEW-ENTRY-YES TO TRUE
               END-IF
             WHEN CLR-CODE-FMT-IS-9N
               IF (CLR-FROM-CODE-NUM-1-5 -
                   CLT-THRU-CODE-NUM-1-5 (CLX)) = 1
                 MOVE CLR-THRU-CODE TO CLT-THRU-CODE (CLX)
               ELSE
                 SET S-ADD-NEW-ENTRY-YES TO TRUE
               END-IF
             WHEN OTHER
               IF (CLR-FROM-CODE-NUM-1-4 -
                   CLT-THRU-CODE-NUM-1-4 (CLX)) = 1
                 MOVE CLR-THRU-CODE TO CLT-THRU-CODE (CLX)
               ELSE
                 SET S-ADD-NEW-ENTRY-YES TO TRUE
               END-IF
             END-EVALUATE

             IF S-ADD-NEW-ENTRY-YES
               MOVE '-' TO CLT-DASH (CLX)

               IF CLW-ENTRY-COUNT > CLW-ENTRY-MAX
                 DISPLAY 'CODE-LIST FILE: CODE LIST TABLE EXCEEDED'
                 PERFORM 2900-LOAD-ERROR
               END-IF

               SET CLX UP BY 1
               MOVE CLR-CODE-LIST-REC TO CLT-ENTRY (CLX)
               INITIALIZE CLT-RUNTIME-VARIABLES (CLX)
               ADD 1 TO CLW-ENTRY-COUNT
               SET S-ADD-NEW-ENTRY-NO TO TRUE
             END-IF

             PERFORM 2100-READ-CODELIST
             IF S-CODELIST-EOF-YES
               MOVE '-' TO CLT-DASH (CLX)
               SET CLT-END-OF-TABLE (CLX + 1) TO TRUE
             END-IF
           END-PERFORM

      ** SORT BY CODE-FMT, RANGE
           PERFORM 2200-SORT-CL-TABLE

      ** SET UP SECTION TABLE TO INDEX THE MAIN TABLE
           SET CLX TO 1
           MOVE CLT-FROM-CODE (1) TO CLS-FROM-CODE (1)
           MOVE CLT-THRU-CODE (1) TO CLS-THRU-CODE (1)
                                     CLW-PREV-CODE
           MOVE CLT-CODE-FMT  (1) TO CLS-CODE-FMT (1)

           SET CLS-TABLE-INDEX (1) TO CLX
           INITIALIZE CLT-RUNTIME-VARIABLES (CLX)

      **   USE FMT AND STARTING CHARS TO DETERMINE
      **     WHEN TO START NEW CLS SECTION
           PERFORM VARYING CLX FROM 2 BY 1
                     UNTIL CLT-END-OF-TABLE (CLX)
                        OR CLSX > CLW-SECTION-MAX
             MOVE CLT-ENTRY (CLX) TO CLR-CODE-LIST-REC

             EVALUATE TRUE
      **     IF AN OR 9N AND CHAR 1-3 DIFF FROM PREV (CLW)
             WHEN (CLR-CODE-FMT-IS-AN OR CLR-CODE-FMT-IS-9N)
              AND CLR-FROM-CODE (1:3) NOT = CLW-PREV-CODE (1:3)

      **     IF NX, AND CHAR 1-2 DIFF FROM PREV
      **       OR DIFF ENDING ALPHA
             WHEN CLR-CODE-FMT-IS-NX
              AND (CLR-FROM-CODE-CHAR5 NOT = CLW-PREV-CODE (5:1)
                OR CLR-FROM-CODE (1:2) NOT = CLW-PREV-CODE (1:2))

               SET CLSX UP BY 1
               MOVE CLR-FROM-CODE TO CLS-FROM-CODE (CLSX)
               MOVE CLR-CODE-FMT  TO CLS-CODE-FMT  (CLSX)
               SET CLS-TABLE-INDEX (CLSX) TO CLX
             END-EVALUATE

             MOVE CLR-THRU-CODE TO CLS-THRU-CODE (CLSX)
                                   CLW-PREV-CODE
           END-PERFORM

           IF CLSX > CLW-SECTION-MAX
             DISPLAY 'CODE-LIST FILE: CODE SECTION TABLE EXCEEDED'
             PERFORM 2900-LOAD-ERROR
           ELSE
             SET CLW-SECTION-COUNT TO CLSX
             SET CLS-END-OF-TABLE (CLSX + 1) TO TRUE
           END-IF
           .
      ***************************************************************
       2100-READ-CODELIST.

           READ I-CODELIST-FILE INTO W-CL-REC
           AT END
             SET S-CODELIST-EOF-YES TO TRUE
           NOT AT END
             ADD 1 TO A-CODELIST-RECS-READ
             MOVE SPACE      TO CLR-CODE-LIST-REC
             MOVE W-CL-RANGE TO CLR-RANGE

      ** FMT-IS-AN = LEADING FMT IND (ALPHA)
      ** FMT-IS-9N = NUMERIC LEADING FMT IND
      ** FMT-IS-NX = ALPHA ALPHA TRAILING FMT IND (F/T/U/M/C)

             EVALUATE TRUE
             WHEN CLR-FROM-CODE-NUM-1-5 NUMERIC
               EVALUATE TRUE
               WHEN CLR-THRU-CODE         NOT = SPACE
               AND  CLR-THRU-CODE-NUM-1-5 NOT NUMERIC
                 DISPLAY 'CODE-LIST FILE: INVALID RANGE FORMAT'
                 PERFORM 2900-LOAD-ERROR

               WHEN OTHER
                 SET CLR-CODE-FMT-IS-9N TO TRUE
               END-EVALUATE

             WHEN CLR-FROM-CODE-NUM-2-5 NUMERIC
               EVALUATE TRUE
               WHEN CLR-FROM-CODE-CHAR1   NOT ALPHABETIC

               WHEN CLR-THRU-CODE         NOT = SPACE
               AND  CLR-THRU-CODE-NUM-2-5 NOT NUMERIC

               WHEN CLR-THRU-CODE         NOT = SPACE
               AND  CLR-THRU-CODE-CHAR1   NOT = CLR-FROM-CODE-CHAR1

                 DISPLAY 'CODE-LIST FILE: INVALID RANGE FORMAT'
                 PERFORM 2900-LOAD-ERROR

               WHEN OTHER
                 SET CLR-CODE-FMT-IS-AN TO TRUE
               END-EVALUATE

             WHEN CLR-FROM-CODE-NUM-1-4 NUMERIC
               EVALUATE TRUE
               WHEN CLR-FROM-CODE-CHAR5   NOT ALPHABETIC

               WHEN CLR-THRU-CODE         NOT = SPACE
               AND  CLR-THRU-CODE-NUM-1-4 NOT NUMERIC

               WHEN CLR-THRU-CODE         NOT = SPACE
               AND  CLR-THRU-CODE-CHAR5   NOT = CLR-FROM-CODE-CHAR5
                 DISPLAY 'CODE-LIST FILE: INVALID RANGE FORMAT'
                 PERFORM 2900-LOAD-ERROR

               WHEN OTHER
                 SET CLR-CODE-FMT-IS-NX TO TRUE
                 MOVE CLR-FROM-CODE-CHAR5 TO CLR-CODE-FMT (2:1)
               END-EVALUATE

             WHEN OTHER
               PERFORM 2900-LOAD-ERROR
             END-EVALUATE

             EVALUATE TRUE
             WHEN CLR-FROM-CODE NOT > W-PREV-CODE
               DISPLAY 'CODE-LIST FILE: INPUT OUT OF ORDER '
               PERFORM 2900-LOAD-ERROR
             WHEN CLR-THRU-CODE = SPACE
               MOVE CLR-FROM-CODE TO CLR-THRU-CODE
             WHEN CLR-FROM-CODE > CLR-THRU-CODE
               DISPLAY 'CODE-LIST FILE: FROM > THRU '
               PERFORM 2900-LOAD-ERROR
             END-EVALUATE

             MOVE CLR-THRU-CODE TO W-PREV-CODE
           END-READ
           .


      ****************************************************************
       2200-SORT-CL-TABLE.

           MOVE CLW-ENTRY-COUNT     TO W-SORT-NUM-ENTRIES
           MOVE LENGTH OF CLT-ENTRY TO W-SORT-ENTRY-LENGTH
           COMPUTE W-SORT-KEY-LENGTH
                 = LENGTH OF CLR-CODE-FMT + LENGTH OF CLR-RANGE + 1

           CALL 'WAASSRT1' USING CLT-CODE-LIST-TABLE
                                 W-SORT-DATA
           .

      ***************************************************************
       2900-LOAD-ERROR.

           DISPLAY 'CODE-LIST FILE - INVALID RECORD: '
                    CLR-CODE-LIST-REC

           SET CLW-LOAD-STATUS-IS-BAD TO TRUE

           GOBACK
           .

      ***************************************************************
       3000-FINALIZATION.
      **
           CLOSE I-CODELIST-FILE
      **
           DISPLAY 'RECORDS READ:    ' A-CODELIST-RECS-READ
           DISPLAY 'RANGES LOADED:   ' CLW-ENTRY-COUNT
           DISPLAY 'SECTIONS LOADED: ' CLW-SECTION-COUNT

      ** LIST TABLES PER LIST-OPTION
           IF CLW-LIST-TABLES-ON
             DISPLAY SPACE
             DISPLAY 'SECTION LIST'
             PERFORM VARYING CLSX FROM 1 BY 1
                       UNTIL CLS-END-OF-TABLE (CLSX)
               SET W-SUB1 TO CLSX
               SET CLX    TO CLS-TABLE-INDEX (CLSX)
               SET W-SUB2 TO CLX
               DISPLAY 'CLS (' W-SUB1 '): ' CLS-CODE-FMT  (CLSX)
                                        ' ' CLS-FROM-CODE (CLSX)
                                        '-' CLS-THRU-CODE (CLSX)
                                    ' IX: ' W-SUB2
             END-PERFORM

             DISPLAY SPACE
             DISPLAY 'CODE LIST'
             PERFORM VARYING CLX FROM 1 BY 1
                       UNTIL CLT-END-OF-TABLE (CLX)
               SET W-SUB1 TO CLX
               DISPLAY 'CLT (' W-SUB1 '): ' CLT-ENTRY (CLX)
             END-PERFORM
           END-IF

           DISPLAY '***** MRFLCL - LOAD COMPLETED *****'
           .