      *    *** TEST103 できるネット EXCEL データ編集

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST157.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** 
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** 
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(1000).

       FD  POT1-F.
       01  POT1-REC.
           03                  PIC  X(1000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST157 ".
           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "DEKIRU_EXCEL.html".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE 
               "TEST103.DEKIRU_EXCEL.PIN1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-REC          PIC  X(1000) VALUE SPACE.
           03  WK-ITEM1        PIC  X(500) VALUE SPACE.
           03  WK-ITEM2        PIC  X(500) VALUE SPACE.
           03  WK-ITEM3        PIC  X(500) VALUE SPACE.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.

           03  WK-COUNT-1      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-2      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-3      BINARY-LONG SYNC VALUE ZERO.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I-MAX           BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-SEARCH       PIC  X(001) VALUE "N".

       01  TABLE-AREA.
           03  TBL01-AREA      OCCURS 1000
                               ASCENDING KEY TBL01-TITLE
                               INDEXED BY TBL01-IDX.
             05  TBL01-TITLE   PIC  X(300) VALUE HIGH-VALUE.
             05  TBL01-URL     PIC  X(200) VALUE SPACE.
             05  TBL01-IMG     PIC  X(200) VALUE SPACE.
             05  TBL01-TITLE-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-URL-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-IMG-LEN BINARY-LONG SYNC VALUE ZERO.

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

                   EVALUATE TRUE
                       WHEN PIN1-REC (1:38) =
                           '<h3 class="module-article-item-title">'
      *    *** TITLE SET
                           PERFORM S100-10     THRU    S100-EX
                       WHEN PIN1-REC (1:10) = '<img src="'
      *    *** IMG SET
                           PERFORM S110-10     THRU    S110-EX
                       WHEN PIN1-REC (1:42) =
                           '<li><a href="https://b.hatena.ne.jp/entry/'
      *    *** URL SET
                           PERFORM S120-10     THRU    S120-EX
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

           SORT    TBL01-AREA
                   ASCENDING KEY TBL01-TITLE

      *    *** WRITE POT1
           PERFORM S130-10     THRU    S130-EX

      *    *** CLOSE
           PERFORM S900-10     THRU    S900-EX
           .
       M100-EX.
           STOP    RUN.

      *    *** START DISPLAY,OPEN
       S010-10.

           DISPLAY WK-PGM-NAME " START"

           MOVE    WK-PGM-NAME TO      WDT-DATE-TIME-PGM
           MOVE    "S"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA

           OPEN    INPUT       PIN1-F
                   OUTPUT      POT1-F

           MOVE    "O"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

      *****     CALL "COBDUMP" USING  WK-DATA
           .
       S010-EX.
           EXIT.

      *    *** READ PIN1
       S020-10.


           READ    PIN1-F
               AT END
                   MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT AT END
                   ADD     1           TO      WK-PIN1-CNT

           END-READ
           .
       S020-EX.
           EXIT.

      *    *** TITLE SET
       S100-10.

           ADD     1           TO      I
           IF      I           >       1000
                   DISPLAY WK-PGM-NAME " TBL01 OVER I=" I
                   STOP    RUN
           END-IF

           COMPUTE L = WK-PIN1-LEN - 38 - 5
           MOVE    PIN1-REC (39:L) TO  TBL01-TITLE (I)
           MOVE    L           TO      TBL01-TITLE-LEN (I)
           MOVE    I           TO      I-MAX
            .
       S100-EX.
           EXIT.

      *    *** IMG SET
       S110-10.

           PERFORM VARYING J FROM 11 BY 1
                   UNTIL PIN1-REC (J:1) = '"'
                   MOVE    PIN1-REC (J:1) TO   TBL01-IMG (I) (J - 10:1)
           END-PERFORM
           COMPUTE TBL01-IMG-LEN (I) = J - 11
            .
       S110-EX.
           EXIT.

      *    *** URL SET
       S120-10.

           PERFORM VARYING J FROM 43 BY 1
                   UNTIL PIN1-REC (J:1) = '"'
                   MOVE    PIN1-REC (J:1) TO   TBL01-URL (I) (J - 42:1)
           END-PERFORM
           COMPUTE TBL01-URL-LEN (I) = J - 43
            .
       S120-EX.
           EXIT.

      *    *** UWRITE POT1
       S130-10.

           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > I-MAX
                   MOVE    TBL01-TITLE (I) TO  POT1-REC
                   COMPUTE P = TBL01-TITLE-LEN (I) + 1

                   MOVE    ","         TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    TBL01-URL-LEN (I) TO L
                   MOVE    TBL01-URL (I) TO    POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    ","         TO      POT1-REC (P:1)
                   ADD     1                   TO      P

                   MOVE    TBL01-IMG-LEN (I) TO L
                   MOVE    TBL01-IMG (I) TO    POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    ","         TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   WRITE   POT1-REC
                   ADD     1                   TO      WK-POT1-CNT
           END-PERFORM

            .
       S130-EX.
           EXIT.

      *    *** CLOSE,END DISPLAY
       S900-10.

           CLOSE   PIN1-F
                   POT1-F

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           DISPLAY WK-PGM-NAME " END"
           MOVE    WK-PIN1-CNT TO      WK-PIN1-CNT-E
           DISPLAY WK-PGM-NAME " PIN1 件数 = " WK-PIN1-CNT-E
                   " (" WK-PIN1-F-NAME ")"
           MOVE    WK-POT1-CNT TO      WK-POT1-CNT-E
           DISPLAY WK-PGM-NAME " POT1 件数 = " WK-POT1-CNT-E
                   " (" WK-POT1-F-NAME ")"

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
