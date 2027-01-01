      *    *** MissAV用 女優リスト 動画ランク別一覧
      *    *** 
      *    *** 私は叡智を極める修行中の身であるため普段から複数の
      *    *** 無料アダルトサイトで修行を重ねていますので、＜＝他からの流用
      *    *** アクセスしやすいように、htmlを作っています。
      *    *** このプログラムは、このような内容の為、
      *    *** １８禁（１８歳未満使用不可）です。
      *    *** 使用については、参照者のモラルに任せます。
      *    *** 

      *    *** MISSAV => AVを見る => 女優リスト を開き、ページのソースを表示
      *    *** CTRL+A,CTRL+C でMissAV.女優リスト.htmlを作成かPython等で
      *    *** 複数ページを作成する、複数ページは追加で可。
      *    *** TEST139_ALL.POT1 をセットすることで、みんなのAV.COMの女優
      *    *** 情報を付加する。
      *    ***
      *    *** TEST10 PIN2　で1件目、MissAV.女優リスト.html を指定、又は
      *    *** TEST10 MissAV.女優リスト.html で実行
      *    ***    |
      *    *** TEST143
      *    ***    |
      *    *** TEST53 066
      *    ***    |
      *    *** TEST54
      *    *** 

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST143.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST10,POT1 データ
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST54,PIN2 データ
       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST139_ALL.POT1 データ
       SELECT PIN3-F           ASSIGN   WK-PIN3-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST143.POT1
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(10000).

       FD  PIN2-F
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03                  PIC  X(10000).

       FD  PIN3-F
           RECORD VARYING DEPENDING ON WK-PIN3-LEN.
       01  PIN3-REC.
           03                  PIC  X(2000).

       FD  POT1-F.
       01  POT1-REC.
           03                  PIC  X(1000).

       WORKING-STORAGE         SECTION.

       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST143 ".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST10.POT1".
           03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST54.PIN2".
           03  WK-PIN3-F-NAME  PIC  X(032) VALUE "TEST139_ALL.POT1".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST143.POT1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN2-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN3-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN3-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN3-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN3-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM1        PIC  X(200) VALUE SPACE.
           03  WK-ITEM2        PIC  X(200) VALUE SPACE.
           03  WK-ITEM3        PIC  X(200) VALUE SPACE.
           03  WK-ITEM4        PIC  X(200) VALUE SPACE.
           03  WK-ITEM5        PIC  X(200) VALUE SPACE.
           03  WK-ITEM6        PIC  X(200) VALUE SPACE.
           03  WK-ITEM01       PIC  X(200) VALUE SPACE.
           03  WK-ITEM02       PIC  X(200) VALUE SPACE.
           03  WK-ITEM03       PIC  X(200) VALUE SPACE.
           03  WK-ITEM04       PIC  X(200) VALUE SPACE.
           03  WK-ITEM05       PIC  X(200) VALUE SPACE.

           03  WK-HTTPS        PIC  X(100) VALUE SPACE.
           03  WK-IMG          PIC  X(100) VALUE SPACE.
           03  WK-VIDEO        PIC  X(100) VALUE SPACE.
           03  WK-DEBUT        PIC  X(100) VALUE SPACE.
           03  WK-TITLE2       PIC  X(100) VALUE SPACE.
           03  WK-NAME         PIC  X(100) VALUE SPACE.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM6-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM01-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM02-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM03-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM04-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM05-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-HTTPS-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-IMG-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-VIDEO-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-DEBUT-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE2-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-NAME-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-P-CNT        BINARY-LONG SYNC VALUE ZERO.
           03  WK-RANK         BINARY-LONG SYNC VALUE ZERO.
           03  WK-RANK-E       PIC  ZZZ9   VALUE ZERO.
           03  WK-RANK-A       BINARY-LONG SYNC VALUE ZERO.
           03  WK-RANK-S       BINARY-LONG SYNC VALUE ZERO.
           03  WK-RANK-REM     BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE2-LEN-MAX BINARY-LONG SYNC VALUE ZERO.
           03  WK-SITE-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-SITE         PIC  X(100) VALUE SPACE.
      *    *** % ＭｉｓｓＡＶ　女優リスト 動画ランク順,
           03  WK-HEAD.
             05                PIC  X(020) VALUE
                X"2520EFBCADEFBD89EFBD93EFBD93EFBCA1EFBCB6".
             05                PIC  X(020) VALUE
                X"E38080E5A5B3E584AAE383AAE382B9E3838820E5".
             05                PIC  X(018) VALUE
                X"8B95E794BBE383A9E383B3E382AFE9A0862C".
           03  WK-ARGUMENT-NUMBER BINARY-LONG SYNC VALUE ZERO.
           03  WK-ACCEPT1       PIC  X(100) VALUE SPACE.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L1              BINARY-LONG SYNC VALUE ZERO.
           03  P1              BINARY-LONG SYNC VALUE ZERO.
           03  R               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-END          PIC  X(001) VALUE "N".
           03  SW-H4           PIC  X(001) VALUE "N".
           03  SW-SEARCH       PIC  X(001) VALUE "N".

       01  TBL-AREA.
           03  TBL01-AREA      OCCURS 15000
                               ASCENDING  KEY IS TBL01-TITLE2
                               INDEXED BY TBL01-IDX.
             05  TBL01-TITLE2  PIC  X(100) VALUE HIGH-VALUE.
             05  TBL01-TITLE2-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-IMG     PIC  X(100) VALUE SPACE.
             05  TBL01-IMG-LEN BINARY-LONG SYNC VALUE ZERO.

       01  TBL-AREA2.
           03  TBL02-AREA      OCCURS 15000
                               ASCENDING  KEY IS TBL02-TITLE2
                               INDEXED BY TBL02-IDX.
             05  TBL02-TITLE2  PIC  X(100) VALUE HIGH-VALUE.
             05  TBL02-TITLE2-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL02-HTTPS   PIC  X(100) VALUE SPACE.
             05  TBL02-HTTPS-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL02-FURI    PIC  X(100) VALUE SPACE.
             05  TBL02-FURI-LEN BINARY-LONG SYNC VALUE ZERO.

       PROCEDURE               DIVISION.
       M100-10.

      *    *** START DISPLAY,OPEN
           PERFORM S010-10     THRU    S010-EX



      *    *** READ PIN2
           PERFORM S030-10     THRU    S030-EX

           PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE
                   IF      WK-PIN2-LEN =       ZERO
      *    *** ＊＊＊
                        OR PIN2-REC (1:9) =    X"EFBC8AEFBC8AEFBC8A"
                        OR PIN2-REC (1:1) =    SPACE
                        OR PIN2-REC (1:1) =    "*"
                        OR WK-SITE  (1:1) = SPACE
                        OR WK-SITE  (1:20) = "https://i.ytimg.com/"
                        OR WK-SITE  (1:14) = "https://x.com/"
                        OR WK-SITE  (1:26) = 
                           "https://www.instagram.com/"
                        OR WK-SITE  (1:24) = 
                           "https://www.youtube.com/"
                        OR WK-SITE  (1:10) = "../YouTube"
                           CONTINUE
                   ELSE
      *    *** PIN2 TBL SET
                         PERFORM S032-10     THRU    S032-EX
                   END-IF
      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX
           END-PERFORM

      *    *** TBL01 SORT
           SORT    TBL01-AREA
                   ASCENDING KEY TBL01-TITLE2



      *    *** READ PIN3
           PERFORM S040-10     THRU    S040-EX

           PERFORM UNTIL WK-PIN3-EOF = HIGH-VALUE
                   IF      WK-PIN3-LEN =       ZERO
      *    *** ジャパリ
                        OR PIN3-REC (1:12) = X"E382B8E383A3E38391E383AA"
                        OR PIN3-REC (1:1) =    "%"
                           CONTINUE
                   ELSE
      *    *** PIN3 TBL SET
                         PERFORM S042-10     THRU    S042-EX
                   END-IF
      *    *** READ PIN3
                   PERFORM S040-10     THRU    S040-EX
           END-PERFORM

      *    *** TBL02 SORT
           SORT    TBL02-AREA
                   ASCENDING KEY TBL02-TITLE2



      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

               MOVE    ZERO        TO      WK-P-CNT
               IF      PIN1-REC (1:09) = '<a href="'

                   MOVE    "N"         TO      SW-END
                   PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
                              OR SW-END = "Y"

                       EVALUATE TRUE
                           WHEN PIN1-REC (1:09) = '<a href="'
      *    *** HTTPS 抽出
                           PERFORM S100-10     THRU    S100-10

                           WHEN SW-H4 = "Y"
                               MOVE    "N"         TO      SW-H4
                               MOVE    PIN1-REC    TO      WK-NAME
                               MOVE    WK-PIN1-LEN TO      WK-NAME-LEN

                           WHEN PIN1-REC (1:6) = "</p>"
                               ADD     1           TO      WK-P-CNT
                               IF      WK-P-CNT    =       2
                                   MOVE    "Y"         TO      SW-END
                                   IF      WK-NAME (1:1) NOT = SPACE
                                       ADD     1           TO    WK-RANK
                                       DIVIDE WK-RANK BY 100 
                                             GIVING WK-RANK-S
                                             REMAINDER WK-RANK-A

                                       IF      WK-RANK-A = 1
      *    *** ジャパリ WRITE POT1
                                           PERFORM S130-10 THRU  S130-EX
                                       END-IF

      *    *** WRITE POT1
                                       PERFORM S120-10     THRU  S120-EX
                                   END-IF

                                   MOVE    SPACE       TO      WK-NAME
                                                               WK-IMG
                                                               WK-HTTPS
                                                               WK-VIDEO
                                                               WK-DEBUT

                                   MOVE    ZERO        TO   WK-NAME-LEN
                                                            WK-IMG-LEN
                                                            WK-HTTPS-LEN
                                                            WK-VIDEO-LEN
                                                            WK-DEBUT-LEN
                                   MOVE    "N"         TO      SW-H4

                               END-IF
      *                         EXIT    PERFORM

                           WHEN PIN1-REC (1:11) = "<img width="
                               CONTINUE

                           WHEN PIN1-REC (1:5) = "<img "
      *    *** IMG 抽出
                               PERFORM S110-10     THRU    S110-10

      *    ***  ビデオ
                           WHEN PIN1-REC (WK-PIN1-LEN - 9:10)
                              = X"20E38393E38387E382AA"
                                   MOVE    PIN1-REC    TO      WK-VIDEO
                                   MOVE    WK-PIN1-LEN TO   WK-VIDEO-LEN

      *    *** デビュー:
                           WHEN PIN1-REC (1:13)
                              = X"E38387E38393E383A5E383BC3A"
                                   MOVE    PIN1-REC    TO      WK-DEBUT
                                   MOVE    WK-PIN1-LEN TO   WK-DEBUT-LEN

                           WHEN PIN1-REC (1:4) = "<h4 "
                                   MOVE    "Y"         TO      SW-H4

                           WHEN PIN1-REC (1:5) = "<div "
                             OR PIN1-REC (1:6) = "</div>"
                             OR PIN1-REC (1:4) = "</a>"
                             OR WK-PIN1-LEN = ZERO
                               CONTINUE

      *    *** その他
                           WHEN OTHER
                               CONTINUE
                       END-EVALUATE

      *    *** READ PIN1
                       PERFORM S020-10     THRU    S020-EX

                   END-PERFORM
               END-IF

      *    *** READ PIN1
               PERFORM S020-10     THRU    S020-EX

           END-PERFORM

      *    *** CLOSE,END DISPLAY
           PERFORM S900-10     THRU    S900-EX
           .
       M100-EX.
           STOP    RUN.

      *    *** START DISPLAY,OPEN,READ PIN2
       S010-10.

           DISPLAY WK-PGM-NAME " START"

           MOVE    WK-PGM-NAME TO      WDT-DATE-TIME-PGM
           MOVE    "S"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA

           OPEN    INPUT       PIN1-F
                               PIN2-F
                               PIN3-F

           OPEN    OUTPUT      POT1-F

           MOVE    "O"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

      *    *** % ＭｉｓｓＡＶ　女優リスト ランク順,
           MOVE    WK-HEAD     TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           SET     TBL01-IDX   TO      1
           SET     TBL02-IDX   TO      1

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
                   IF      WK-PIN1-LEN >=       10000
                        DISPLAY WK-PGM-NAME " PIN1-F LEN OVER 10000 =< "
                                  WK-PIN1-LEN
                           STOP    RUN
                   END-IF
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** READ PIN2
       S030-10.

           MOVE    SPACE       TO      WK-TITLE2
                                       WK-SITE
           MOVE    ZERO        TO      WK-TITLE2-LEN
                                       WK-SITE-LEN

           READ    PIN2-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN2-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN2-CNT
                   MOVE    ",,,,,,,,,,,,,,,,,,,,,"
                                       TO  PIN2-REC (WK-PIN2-LEN + 1:21)
                   ADD     21          TO      WK-PIN2-LEN

      *    *** 256バイトまでしか入らない
                   UNSTRING PIN2-REC
                           DELIMITED BY ","
                           INTO
                           WK-TITLE2     COUNT WK-TITLE2-LEN
                           WK-SITE       COUNT WK-SITE-LEN
           END-READ
           .
       S030-EX.
           EXIT.

      *    *** PIN2 TBL SET
       S032-10.

           IF      TBL01-IDX   >       15000
                   DISPLAY WK-PGM-NAME
                           " TBL01-TBL OVER TBL01-IDX=" TBL01-IDX
                   STOP    RUN
           END-IF

           IF      WK-TITLE2-LEN >     100
                   DISPLAY WK-PGM-NAME
                           " PIN2 データレングスオーバー" 
                           " WK-PIN2-CNT=" WK-PIN2-CNT
                           " WK-TITLE2-LEN=" WK-TITLE2-LEN
                   STOP    RUN
           END-IF

           IF      WK-SITE-LEN >       100
                   DISPLAY WK-PGM-NAME
                           " PIN2 SITE レングスオーバー" 
                           " WK-PIN2-CNT=" WK-PIN2-CNT
                   DISPLAY WK-PGM-NAME
                           " WK-SITE-LEN=" WK-SITE-LEN
                   STOP    RUN
           END-IF

           MOVE    WK-TITLE2   TO      TBL01-TITLE2 (TBL01-IDX)

           IF      WK-TITLE2-LEN >     WK-TITLE2-LEN-MAX
                   MOVE    WK-TITLE2-LEN TO    WK-TITLE2-LEN-MAX
           END-IF

           IF      WK-SITE (WK-SITE-LEN - 4:5) = 
                   ".jpg "
                OR WK-SITE (WK-SITE-LEN  - 8:9) = ".jpg?new "
                OR WK-SITE (WK-SITE-LEN  - 10:11) = ".jpg?newav "
                OR WK-SITE (WK-SITE-LEN  - 9:10) = ".jpg?newav"
      *    *** XVI CHANNEL IMG 対応
                   INSPECT WK-SITE  REPLACING
                           ALL "==." BY "==,"
                   MOVE    WK-SITE  TO     TBL01-IMG      (TBL01-IDX)
                   MOVE   WK-SITE-LEN  TO  TBL01-IMG-LEN  (TBL01-IDX)
           ELSE
                   MOVE    SPACE TO    TBL01-IMG  (TBL01-IDX)
           END-IF

           SET     TBL01-IDX   UP  BY  1
           .
       S032-EX.
           EXIT.

      *    *** READ PIN3
       S040-10.

           MOVE    SPACE       TO      WK-ITEM01
                                       WK-ITEM02
                                       WK-ITEM03
                                       WK-ITEM04
                                       WK-ITEM05

           MOVE    ZERO        TO      WK-ITEM01-LEN
                                       WK-ITEM02-LEN
                                       WK-ITEM03-LEN
                                       WK-ITEM04-LEN
                                       WK-ITEM05-LEN

           READ    PIN3-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN3-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN3-CNT

                   UNSTRING PIN3-REC
                       DELIMITED BY ','
                       INTO
                       WK-ITEM01    COUNT WK-ITEM01-LEN
                       WK-ITEM02    COUNT WK-ITEM02-LEN
                       WK-ITEM03    COUNT WK-ITEM03-LEN
                       WK-ITEM04    COUNT WK-ITEM04-LEN
                       WK-ITEM05    COUNT WK-ITEM05-LEN
                   END-UNSTRING
           END-READ
           .
       S040-EX.
           EXIT.

      *    *** PIN2 TBL SET
       S042-10.

           IF      TBL02-IDX   >       15000
                   DISPLAY WK-PGM-NAME
                           " TBL02-TBL OVER TBL02-IDX=" TBL02-IDX
                   STOP    RUN
           END-IF

           IF      WK-ITEM01-LEN >     100
                OR WK-ITEM02-LEN >     100
                OR WK-ITEM05-LEN >     100
                   DISPLAY WK-PGM-NAME
                           " PIN3 データレングスオーバー" 
                           " WK-PIN3-CNT=" WK-PIN3-CNT
                           " WK-ITEM01-LEN=" WK-ITEM01-LEN
                           " WK-ITEM02-LEN=" WK-ITEM02-LEN
                           " WK-ITEM05-LEN=" WK-ITEM05-LEN
                   STOP    RUN
           END-IF

           MOVE    WK-ITEM01    TO     TBL02-TITLE2     (TBL02-IDX)
           MOVE    WK-ITEM01-LEN TO    TBL02-TITLE2-LEN (TBL02-IDX)
           MOVE    WK-ITEM02    TO     TBL02-HTTPS      (TBL02-IDX)
           MOVE    WK-ITEM02-LEN TO    TBL02-HTTPS-LEN  (TBL02-IDX)
           MOVE    WK-ITEM05    TO     TBL02-FURI       (TBL02-IDX)
           MOVE    WK-ITEM05-LEN TO    TBL02-FURI-LEN   (TBL02-IDX)

           SET     TBL02-IDX   UP  BY  1
           .
       S042-EX.
           EXIT.

      *    *** HTTPS 抽出
       S100-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5
                                       WK-ITEM6

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN
                                       WK-ITEM6-LEN

           UNSTRING PIN1-REC
                   DELIMITED BY '"'
                   INTO
                   WK-ITEM1    COUNT WK-ITEM1-LEN
                   WK-ITEM2    COUNT WK-ITEM2-LEN
                   WK-ITEM3    COUNT WK-ITEM3-LEN
                   WK-ITEM4    COUNT WK-ITEM4-LEN
                   WK-ITEM5    COUNT WK-ITEM5-LEN
                   WK-ITEM6    COUNT WK-ITEM6-LEN
           END-UNSTRING

           MOVE    WK-ITEM2    TO      WK-HTTPS
           MOVE    WK-ITEM2-LEN TO     WK-HTTPS-LEN
           .
       S100-EX.
           EXIT.

      *    *** IMG 抽出
       S110-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5
                                       WK-ITEM6

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN
                                       WK-ITEM6-LEN

           UNSTRING PIN1-REC
                   DELIMITED BY '"'
                   INTO
                   WK-ITEM1    COUNT WK-ITEM1-LEN
                   WK-ITEM2    COUNT WK-ITEM2-LEN
                   WK-ITEM3    COUNT WK-ITEM3-LEN
                   WK-ITEM4    COUNT WK-ITEM4-LEN
                   WK-ITEM5    COUNT WK-ITEM5-LEN
                   WK-ITEM6    COUNT WK-ITEM6-LEN
           END-UNSTRING

           MOVE    WK-ITEM2    TO      WK-IMG
           MOVE    WK-ITEM2-LEN TO     WK-IMG-LEN

      *     MOVE    WK-ITEM4    TO      WK-NAME
      *     MOVE    WK-ITEM4-LEN TO     WK-NAME-LEN
           .
       S110-EX.
           EXIT.

      *    *** WRITE POT1
       S120-10.

           SEARCH  ALL TBL01-AREA
               AT END
                   MOVE    "N"         TO      SW-SEARCH
                    CONTINUE

               WHEN TBL01-TITLE2 (TBL01-IDX) (1:WK-TITLE2-LEN-MAX)
                 =  WK-NAME (1:WK-TITLE2-LEN-MAX)
                   MOVE    "Y"         TO      SW-SEARCH
                   MOVE    TBL01-IMG (TBL01-IDX) TO WK-IMG
                   MOVE    TBL01-IMG-LEN (TBL01-IDX) TO WK-IMG-LEN
           END-SEARCH

           MOVE    SPACE       TO      POT1-REC
           MOVE    1           TO      P1

           MOVE    WK-NAME-LEN TO      L1
           MOVE    WK-NAME (1:L1) TO   POT1-REC (P1:L1)
           ADD     L1          TO      P1

           MOVE    ","         TO      POT1-REC (P1:1)
           ADD     1           TO      P1

           MOVE    WK-HTTPS-LEN TO     L1
           MOVE    WK-HTTPS (1:L1) TO  POT1-REC (P1:L1)
           ADD     L1          TO      P1

      *    *** フィルタ:単体作品、並び替え:総視聴回数にする
           MOVE    "?filters=individual&sort=views"
                               TO      POT1-REC (P1:30)
           ADD     30          TO      P1

           MOVE    " ,"        TO      POT1-REC (P1:2)
           ADD     2           TO      P1

           MOVE    WK-IMG-LEN  TO      L1
           MOVE    WK-IMG (1:L1) TO    POT1-REC (P1:L1)
           ADD     L1          TO      P1

           MOVE    " ,"        TO      POT1-REC (P1:2)
           ADD     2           TO      P1

           MOVE    WK-VIDEO-LEN TO     L1
           MOVE    WK-VIDEO (1:L1) TO  POT1-REC (P1:L1)
           ADD     L1          TO      P1

           MOVE    " ,"        TO      POT1-REC (P1:2)
           ADD     2           TO      P1

           MOVE    WK-DEBUT-LEN TO     L1
           MOVE    WK-DEBUT (1:L1) TO  POT1-REC (P1:L1)
           ADD     L1          TO      P1

           MOVE    " ,"        TO      POT1-REC (P1:2)
           ADD     2           TO      P1

      *     MOVE    WK-RANK-LEN TO      L1
           MOVE    WK-RANK     TO      WK-RANK-E
           MOVE    4           TO      L1
           MOVE    WK-RANK-E (1:L1) TO POT1-REC (P1:L1)
           ADD     L1          TO      P1

           MOVE    " ,"        TO      POT1-REC (P1:2)
           ADD     2           TO      P1

           SEARCH  ALL TBL02-AREA
               AT END
                   MOVE    "N"         TO      SW-SEARCH
                    CONTINUE

               WHEN TBL02-TITLE2 (TBL02-IDX) (1:WK-TITLE2-LEN-MAX)
                 =  WK-NAME (1:WK-TITLE2-LEN-MAX)
                   MOVE    "Y"         TO      SW-SEARCH
           END-SEARCH

           IF      SW-SEARCH   =      "Y"
                   MOVE    TBL02-HTTPS-LEN (TBL02-IDX) TO L1
                   MOVE    TBL02-HTTPS     (TBL02-IDX) (1:L1) TO
                           POT1-REC (P1:L1)
                   ADD     L1          TO      P1
           ELSE
                   CONTINUE
           END-IF

           MOVE    " ,"        TO      POT1-REC (P1:2)
           ADD     2           TO      P1

           IF      SW-SEARCH   =      "Y"
                   MOVE    TBL02-FURI-LEN (TBL02-IDX) TO L1
                   MOVE    TBL02-FURI     (TBL02-IDX) (1:L1) TO
                           POT1-REC (P1:L1)
                   ADD     L1          TO      P1
           ELSE
                   CONTINUE
           END-IF

           MOVE    " ,"        TO      POT1-REC (P1:2)
           ADD     2           TO      P1

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    SPACE       TO      WK-NAME
                                       WK-IMG
                                       WK-HTTPS
                                       WK-VIDEO
                                       WK-DEBUT

           MOVE    ZERO        TO      WK-NAME-LEN
                                       WK-IMG-LEN
                                       WK-HTTPS-LEN
                                       WK-VIDEO-LEN
                                       WK-DEBUT-LEN

           MOVE    "N"         TO      SW-H4
           .
       S120-EX.
           EXIT.

      *    *** ジャパリ WRITE POT1
       S130-10.

      *    *** ジャパリランク
           MOVE    X"E382B8E383A3E38391E383AAE383A9E383B3E382AF" TO
                   POT1-REC
           MOVE    WK-RANK     TO      WK-RANK-E
           MOVE    WK-RANK-E   TO      POT1-REC (23:4)

           MOVE    "-"         TO      POT1-REC (27:1)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S130-EX.
           EXIT.

      *    *** CLOSE,END DISPLAY
       S900-10.

           CLOSE   PIN1-F
                   PIN2-F
                   PIN3-F
                   POT1-F

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           DISPLAY WK-PGM-NAME " END"
           MOVE    WK-PIN1-CNT TO      WK-PIN1-CNT-E
           DISPLAY WK-PGM-NAME " PIN1 件数 = " WK-PIN1-CNT-E
                   " (" WK-PIN1-F-NAME ")"
           MOVE    WK-PIN2-CNT TO      WK-PIN2-CNT-E
           DISPLAY WK-PGM-NAME " PIN2 件数 = " WK-PIN2-CNT-E
                   " (" WK-PIN2-F-NAME ")"
           MOVE    WK-PIN3-CNT TO      WK-PIN3-CNT-E
           DISPLAY WK-PGM-NAME " PIN3 件数 = " WK-PIN3-CNT-E
                   " (" WK-PIN3-F-NAME ")"
           MOVE    WK-POT1-CNT TO      WK-POT1-CNT-E
           DISPLAY WK-PGM-NAME " POT1 件数 = " WK-POT1-CNT-E
                   " (" WK-POT1-F-NAME ")"

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
