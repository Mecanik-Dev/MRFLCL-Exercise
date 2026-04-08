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
       PROGRAM-ID.    MRFXLCL.
       AUTHOR.        ROSS BURNETT.
       INSTALLATION.  CA-MMIS.
       DATE-WRITTEN.
       DATE-COMPILED.
      *****************************************************************
      **
      ** PROGRAM:    MRFXLCL  -- CALLS MRFLCL
      **
      **
      ** PROGRAM INTERNALS:
      **
      **        TABLES:  TBLCL
      **
      **   CALLED PGMS:  MRFLCL - LOAD CODE LIST TABLE
      **
      ** * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *****************************************************************
      **          E N V I R O N M E N T    D I V I S I O N
      *****************************************************************
       ENVIRONMENT DIVISION.

      *****************************************************************
      **                D A T A   D I V I S I O N
      *****************************************************************
       DATA DIVISION.
      **
      *****************************************************************
      **         W O R K I N G   S T O R A G E   S E C T I O N
      *****************************************************************

       WORKING-STORAGE SECTION.

       01  CONSTANTS.
         02  C-PROGRAM-ID                  PIC X(08)  VALUE 'MRFXLCL'.

       ++INCLUDE TBLCL

      *****************************************************************
       PROCEDURE DIVISION.

           SET CLW-LIST-TABLES-ON TO TRUE

           CALL 'MRFLCL' USING CLA-CODE-LIST-AREA

           IF CLW-LOAD-STATUS-IS-BAD
             DISPLAY '9220A ERROR IN MRFLCL LOAD CODE LIST'
           END-IF

           PERFORM VARYING CLX FROM 1 BY 1
                     UNTIL CLT-END-OF-TABLE (CLX)
             DISPLAY 'CLT: ' CLT-ENTRY (CLX)
           END-PERFORM

           GOBACK
           .

