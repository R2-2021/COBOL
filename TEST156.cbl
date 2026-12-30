      *    *** TEST153 TEST155 で作成されたCSV入力し スマホ、タブレット用
      *    ***  IMAGE 作成
      *    *** スマホのA0ｉｓｓＡＶ　Ｘｘｘｘ.html で動画のサムネイル
      *    *** 表示されない時実行する
      *    *** 
      *    *** 隠しファイルDELは DEL /A:H 1031784-t.jpg
      *    *** 
      *    *** 私は叡智を極める修行中の身であるため普段から複数の
      *    *** 無料アダルトサイトで修行を重ねていますので、＜＝他からの流用
      *    *** アクセスしやすいように、htmlを作っています。
      *    *** このプログラムは、このような内容の為、
      *    *** １８禁（１８歳未満使用不可）です。
      *    *** 使用については、参照者のモラルに任せます。
      *    *** 
      *    *** TEST153 TEST155
      *    ***    ｜
      *    *** TEST156
      *    *** 
      *    *** ..COBOL\image 配下のxx.img をスマホに送り、
      *    *** ＹｏｕＴｕｂｅＡＸ\imageにCOPYする

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST156.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST153,TEST155 で作成された、CSV（画像url,画像.jpg,）
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(1000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST156 ".
           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST153.POT1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-CNT          BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-CNT-E        PIC --,---,---,--9 VALUE ZERO.

           03  WK-ITEM1        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM2        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM3        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM4        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM5        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM6        PIC  X(1000) VALUE SPACE.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM6-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM11-LEN   BINARY-LONG SYNC VALUE ZERO.
      *    *** 1.0 SEC = 1,000,000,000 NANO SEC
      *     03  WK-NANOSEC      PIC  9(011) VALUE 1000000000.
           03  WK-NANOSEC      PIC  9(011) VALUE 2000000000.

      *    *** 呼び出し用パラメータ ("url,xx.jpg")
           03  WK-CSV          PIC X(512) VALUE SPACE.
      *    *** エラーの時用
      *    *** https://d.surrit.com/XXXXX/cover-n.jpg,XXXXX.jpg,
           03  WK-CSV2         PIC X(512) VALUE SPACE.
      *    *** https://fourhoi.com/XXXXX-uncensored-leak/cover-n.jpg,XXXXX.jpg,
           03  WK-CSV3         PIC X(512) VALUE SPACE.

      *    *** OSコマンド組み立て用
       01  WK-CMD          PIC X(600).

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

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
                   IF      PIN1-REC (1:4) NOT = "url,"
      *    *** IMAGE 取得
                           PERFORM S100-10     THRU    S100-EX
                   END-IF

      *    *** 待ちタイマー
                   CALL "CBL_OC_NANOSLEEP" USING WK-NANOSEC
      *             CALL 'C$SLEEP' USING 1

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

           MOVE    "O"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       PIN1-REC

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

      *    *** IMAGE 取得
       S100-10.

           ADD     1           TO      WK-CNT
           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5
                                       WK-ITEM6
                                       WK-CSV
                                       WK-CSV2
                                       WK-CSV3

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN
                                       WK-ITEM6-LEN

           UNSTRING PIN1-REC
               DELIMITED BY '/' OR ","
               INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN
                   WK-ITEM6 COUNT WK-ITEM6-LEN

           MOVE    PIN1-REC    TO      WK-CSV
      *    *** 最後のカンマスペースにする
           MOVE    SPACE       TO      WK-CSV (WK-PIN1-LEN:1)

           STRING  'https://d.surrit.com/' DELIMITED BY SIZE
                   FUNCTION TRIM(WK-ITEM4) DELIMITED BY SIZE
                   '/cover-n.jpg,'         DELIMITED BY SIZE
                   FUNCTION TRIM(WK-ITEM6) DELIMITED BY SIZE
              INTO WK-CSV2

           STRING  'https://fourhoi.com/'  DELIMITED BY SIZE
                   FUNCTION TRIM(WK-ITEM4) DELIMITED BY SIZE
                   '-uncensored-leak/cover-n.jpg,'
                                           DELIMITED BY SIZE
                   FUNCTION TRIM(WK-ITEM6) DELIMITED BY SIZE
              INTO WK-CSV3

      *     DISPLAY WK-CSV  (1:100)
      *     DISPLAY WK-CSV2 (1:100)
      *     DISPLAY WK-CSV3 (1:100)

      *    *** Python実行
           PERFORM S102-10     THRU    S102-EX

           IF      RETURN-CODE =       ZERO
                   MOVE    WK-CNT      TO      WK-CNT-E
                   DISPLAY WK-PGM-NAME " " WK-CNT-E "件目 成功 " 
                          WK-ITEM6 (1:WK-ITEM6-LEN)
           ELSE

      *    *** 待ちタイマー
                   CALL "CBL_OC_NANOSLEEP" USING WK-NANOSEC

                   MOVE    WK-CSV2     TO      WK-CSV
      *    *** Python実行
                   PERFORM S102-10     THRU    S102-EX
                   IF      RETURN-CODE =       ZERO
                           MOVE    WK-CNT      TO      WK-CNT-E
                           DISPLAY WK-PGM-NAME " " WK-CNT-E 
                                   "件目 成功 " 
                                   WK-ITEM6 (1:WK-ITEM6-LEN)
                   ELSE

      *    *** 待ちタイマー
                           CALL "CBL_OC_NANOSLEEP" USING WK-NANOSEC
                           MOVE   WK-CSV3      TO      WK-CSV
      *    *** Python実行
                           PERFORM S102-10     THRU    S102-EX
                           IF      RETURN-CODE =       ZERO
                               MOVE    WK-CNT      TO      WK-CNT-E
                               DISPLAY WK-PGM-NAME " " WK-CNT-E 
                                       "件目 成功 " 
                                       WK-ITEM6 (1:WK-ITEM6-LEN)
                           ELSE
                               MOVE    WK-CNT      TO      WK-CNT-E
                               DISPLAY WK-PGM-NAME " " WK-CNT-E 
                                       "件目 失敗 " 
                                       WK-ITEM6 (1:WK-ITEM6-LEN)
                           END-IF
                   END-IF
           END-IF

           .
       S100-EX.

      *    *** Python実行
       S102-10.

           MOVE    SPACE       TO      WK-CMD
           STRING  'python get_img.py "'   DELIMITED BY SIZE
                   FUNCTION TRIM(WK-CSV)   DELIMITED BY SIZE
                   '"'                     DELIMITED BY SIZE
                   X"00"                   DELIMITED BY SIZE
              INTO WK-CMD

           CALL    "SYSTEM"    USING   WK-CMD RETURNING RETURN-CODE
           .
       S102-EX.

      *    *** CLOSE
       S900-10.
           
           CLOSE   PIN1-F

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       PIN1-REC

           DISPLAY WK-PGM-NAME " END"
           MOVE    WK-PIN1-CNT TO      WK-PIN1-CNT-E
           DISPLAY WK-PGM-NAME " PIN1 件数 = " WK-PIN1-CNT-E
                   " (" WK-PIN1-F-NAME ")"

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
