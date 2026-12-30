      *    *** TEST150(TEST141) でhtml参照、TEST54.PIN2 データ作成
      *    *** 

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST151.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** 検索条件 UTF8 ファイル
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST54.PIN2 追加データ
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(10000).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03                  PIC  X(10000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST151 ".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST151.PIN1".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST151.POT1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-ITEM1        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.

           03  WK-TITLE        PIC  X(200) VALUE SPACE.
           03  WK-TITLE-LEN    BINARY-LONG SYNC VALUE ZERO.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  SW-AREA..
           03  SW-SEARCH       PIC  X(001) VALUE "N".

       01  INDEX-AREA,
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
      *    *** WRITE POT1
                   PERFORM S100-10     THRU    S100-EX

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

      *    *** CLOSE
           PERFORM S900-10     THRU    S900-EX
           .
       M100-EX.
           STOP    RUN.

      *    *** OPEN
       S010-10.

           DISPLAY WK-PGM-NAME " START"

           MOVE    WK-PGM-NAME TO      WDT-DATE-TIME-PGM
           MOVE    "S"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA

           OPEN    INPUT       PIN1-F
           OPEN    OUTPUT      POT1-F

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

      *    *** WRITE POT1
       S100-10.

           UNSTRING PIN1-REC
                DELIMITED BY ","
                INTO
      *    *** UTF8
                   WK-ITEM1 COUNT WK-ITEM1-LEN
           END-UNSTRING
           MOVE     WK-ITEM1   TO      WK-TITLE
           MOVE     WK-ITEM1-LEN TO    WK-TITLE-LEN

           MOVE     SPACE      TO      POT1-REC
           MOVE     1          TO      P

           MOVE     WK-ITEM1 (1:WK-ITEM1-LEN) TO
                    POT1-REC (P:WK-ITEM1-LEN)
           ADD      WK-ITEM1-LEN TO    P

      *    *** IMG 用に , ,で始める、
      *    *** 064=音韓、女性韓国アイドルグループ はIMG不要なので,で始めた
           MOVE     ", ,../YouTube" TO   POT1-REC (P:13)
           ADD      13         TO      P

      *    *** 声優
           MOVE     X"E5A3B0E584AA" TO POT1-REC (P:6)
           ADD      6          TO      P

           MOVE     "/index"   TO      POT1-REC (P:6)
           ADD      6          TO      P

           PERFORM VARYING I FROM 1 BY 1
                   UNTIL   I > WK-ITEM1-LEN
                   IF      WK-TITLE (I:1) = 
                           "\" OR "/" OR ":" OR "*" OR "?"
                        OR '"' OR "<" OR ">" OR "|"
                           MOVE    "_"         TO      WK-TITLE (I:1)
                   ELSE
                           CONTINUE
                   END-IF
           END-PERFORM

      *    *** TEST68 で作成したhtmlファイル名と合わせる

           MOVE     WK-TITLE (1:WK-TITLE-LEN) TO
                    POT1-REC (P:WK-TITLE-LEN)
           ADD      WK-TITLE-LEN TO    P

           MOVE     "youtube.html !" TO POT1-REC (P:14)
           ADD      14         TO      P

           MOVE     WK-ITEM1 (1:WK-ITEM1-LEN) TO
                    POT1-REC (P:WK-ITEM1-LEN)
           ADD      WK-ITEM1-LEN TO    P

           MOVE     " ,"       TO      POT1-REC (P:2)
           ADD      2          TO      P

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S100-EX.
           EXIT.

      *    *** CLOSE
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
