      *    *** YouTube TEST141 用 bat 作成
      *    *** 

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST150.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** 検索条件 UTF8 ファイル
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** bat作成
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(100).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03                  PIC  X(1000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST150".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST150.PIN1".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST150.POT1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-ITEM11       PIC  X(200) VALUE SPACE.
           03  WK-ITEM12       PIC  X(200) VALUE SPACE.

           03  WK-ITEM11-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM12-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-TITLE        PIC  X(200) VALUE SPACE.
           03  WK-TITLE-LEN    BINARY-LONG SYNC VALUE ZERO.

      *    *** 初期値 MODE=AA   (ANK=>ANK)
           03  WK-MODE         PIC  X(002) VALUE "AA".
      *    *** 初期値 HENKAN=US (UTF8=>SJIS)
           03  WK-HENKAN       PIC  X(006) VALUE "US".

      *    *** 変換前のデータの長さ
       01  WDE03-BUF1-LEN      BINARY-LONG SYNC VALUE ZERO.

      *    *** 16進数 変換後 が入っているデータ
      *    *** 富士通のNETCOBOLの資料によると、項目最大長は64770バイトである
       01  WDE03-BUF2.
      *    *** LLL...
           03  WDE03-BUF2-L-TBL.
             05  WDE03-BUF2-L  OCCURS 65536
                               PIC  X(001) VALUE SPACE.
      *    *** RRR...
           03  WDE03-BUF2-R-TBL.
             05  WDE03-BUF2-R  OCCURS 65536
                               PIC  X(001) VALUE SPACE.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

           COPY    CPDECODE05  REPLACING ==:##:== BY ==WDE05==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  J2              BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-SET          PIC  X(001) VALUE "N".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

                   IF      WK-PIN1-LEN NOT =   ZERO
      *    *** bat 作成
                         PERFORM S100-10     THRU    S100-EX
                   END-IF

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

      *    *** CLOSE POT1
           PERFORM S900-10     THRU    S900-EX
           .
       M100-EX.
           STOP    RUN.

      *    *** OPEN POT1
       S010-10.

           DISPLAY WK-PGM-NAME " START"

           MOVE    WK-PGM-NAME TO      WDT-DATE-TIME-PGM
           MOVE    "S"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA

           MOVE    "OPEN  "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       POT1-REC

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

      *    *** UTF8 で保存した検索条件
           READ    PIN1-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN1-CNT

                   UNSTRING PIN1-REC
                           DELIMITED BY ","
                           INTO
                           WK-TITLE    COUNT WK-TITLE-LEN
                   END-UNSTRING
           END-READ
           .
       S020-EX.
           EXIT.

      *    ***       *    *** bat 作成
       S100-10.

           MOVE    WK-TITLE-LEN TO     WDE03-BUF1-LEN
           CALL    "DECODE03"  USING   WK-TITLE
                                       WDE03-BUF1-LEN
                                       WDE03-BUF2

           MOVE    SPACE       TO      POT1-REC
           MOVE    ZERO        TO      J2

           MOVE 'TEST141 "https://www.youtube.com/results?search_query='
                               TO      POT1-REC
           MOVE    54          TO      J2

      *    *** このロジックTEST54 からコピー
           PERFORM VARYING J FROM 1 BY 1
                   UNTIL J > WK-TITLE-LEN

               EVALUATE TRUE
                   WHEN WK-TITLE (J:1) = SPACE
                       ADD     1           TO      J2
                       MOVE    "+"         TO      POT1-REC (J2:1)

      *    *** & はセットしない
                   WHEN WK-TITLE (J:1) = "&"
                       CONTINUE

                   WHEN WK-TITLE (J:1) = "#" OR "$" OR "%" OR "&" OR "'"
                       OR "=" OR "|" OR "^" OR "\" 
                 OR "@" OR "[" OR ";" OR ":" OR "]" OR "." OR "/" 
                       OR "`" OR "{" OR "+" OR "}" OR "?" 
                       OR '"' OR "<" OR ">"
                       ADD     1           TO      J2
                       MOVE    "%"         TO      POT1-REC (J2:1)
                       ADD     1           TO      J2
                       MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
                       ADD     1           TO      J2
                       MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)

      *    *** 1ﾊﾞｲﾄ記号、英字、数字、ｶﾀｶﾅ そのままセット
                   WHEN  ( WK-TITLE (J:1) >= "!" 
                       AND WK-TITLE (J:1) <= "~" )
                      OR ( WK-TITLE (J:1) >= "｡"
                       AND WK-TITLE (J:1) <= "ﾟ" )
                       ADD     1           TO      J2
                       MOVE    WK-TITLE (J:1) TO   POT1-REC (J2:1)

      *    *** 3文字一度に変換 UTF8 ３文字体系のみ対応
                   WHEN OTHER
                       ADD     1           TO      J2
                       MOVE    "%"         TO      POT1-REC (J2:1)
                       ADD     1           TO      J2
                       MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
                       ADD     1           TO      J2
                       MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)

                       ADD     1           TO      J
                       ADD     1           TO      J2
                       MOVE    "%"         TO      POT1-REC (J2:1)
                       ADD     1           TO      J2
                       MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
                       ADD     1           TO      J2
                       MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)

                       ADD     1           TO      J
                       ADD     1           TO      J2
                       MOVE    "%"         TO      POT1-REC (J2:1)
                       ADD     1           TO      J2
                       MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
                       ADD     1           TO      J2
                       MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)
               END-EVALUATE
 
               IF      J2          >       500
                       DISPLAY WK-PGM-NAME "WK-PIN1-CNT=" WK-PIN1-CNT
                               " WK-TITLE-LEN ERROR=" WK-TITLE-LEN
                               " J2=" J2
                       STOP    RUN
               ELSE
                       CONTINUE
               END-IF
           END-PERFORM

           ADD     1           TO      J2
           MOVE    '" "'       TO      POT1-REC (J2:3)
           ADD     3           TO      J2

      *    *** TEST150.PIN1 内容
      *    *** 犬\/;*?"<>|猫

      *    *** YuTube 検索した、html内容
      *    ***          https://www.youtube.com/results?search_query=%E7%8A%AC%5C%2F%3B*%3F%22%3C%3E%7C%E7%8C%AB

      *    *** TEST150.POT1 内容
      *    *** TEST141 "https://www.youtube.com/results?search_query=%E7%8A%AC%5C%2F%3B*%3F%22%3C%3E%7C%E7%8C%AB" "犬\/;*?"<>|猫"

      *    *** グループ名変更しない、TEST68 でhtmlファイル作成時、WIN11で
      *    *** ファイル名不可文字"_"に変更する

           MOVE    "CHANGE"    TO      WDE05-ID
           MOVE    WK-HENKAN   TO      WDE05-HENKAN
           MOVE    WK-MODE     TO      WDE05-MODE
           MOVE    WK-TITLE-LEN TO     WDE05-BUF1-LEN
           MOVE    100         TO      WDE05-BUF2-LEN
           MOVE    WK-PIN1-CNT TO      WDE05-BUF1-CNT
      *    *** ファイル名 ＵＴＦ８＝＞ＳＪＩＳに変換
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       WK-TITLE
                                       POT1-REC (J2:WDE05-BUF2-LEN)
           ADD     WDE05-BUF2-LEN TO   J2

           MOVE    '"'        TO      POT1-REC (J2:1)

      *    *** SJIS で出力
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S100-EX.
           EXIT.

      *    *** CLOSE
       S900-10.

           CLOSE   PIN1-F
                   POT1-F

           MOVE    "CLOSE "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       POT1-REC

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
