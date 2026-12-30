      *    *** MissAV用 TEST103.ＭｉｓｓＡＶ　ＸＸＸＸ.PIN1
      *    *** MissAV で検索した時、ページ表示無しの時用
      *    *** 
      *    *** 私は叡智を極める修行中の身であるため普段から複数の
      *    *** 無料アダルトサイトで修行を重ねていますので、＜＝他からの流用
      *    *** アクセスしやすいように、htmlを作っています。
      *    *** このプログラムは、このような内容の為、
      *    *** １８禁（１８歳未満使用不可）です。
      *    *** 使用については、参照者のモラルに任せます。
      *    *** 
      *    *** TEST134 => TEST144 COPY して作成

      *    *** MissAV で検索した時、ページ表示無しの時、画面を
      *    *** CTRL+A => CTRL+C Googleスプレッドシートに貼り付け、htmlで
      *    *** ダウンロードして、解凍後、ファイル名下記にして実行
      *    *** MissAV.XXXX.html
      *    *** 
      *    *** 注意．右クリック：ページのソースの表示をコピーでは処理出来ない

      *    ***    
      *    *** TEST10 PIN2　で1件目、MissAV.XXXX.html を指定　又は
      *    *** TEST10  MissAV.XXXX.html
      *    ***    |
      *    *** TEST144 MissAV.XXXX.html
      *    ***    |
      *    *** TEST104 K00001
      *    *** TEST103.PRM1 にK00001 ＭｉｓｓＡＶ　XXXX を追加
      *    ***    |
      *    *** TEST53 032 02
      *    ***    |
      *    *** TEST54
      *    ***    |
      *    *** TEST53 32 05
      *    ***    |
      *    *** TEST54
      *    *** 

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST144.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST10,PIN2 データ
       SELECT PRM1-F           ASSIGN   WK-PRM1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST10,POT1 データ
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST103.ＭｉｓｓＡＶ　ＸＸＸＸ.PIN1
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PRM1-F
           RECORD VARYING DEPENDING ON WK-PRM1-LEN.
       01  PRM1-REC.
           03                  PIC  X(100).

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(20000).

       FD  POT1-F.
       01  POT1-REC.
           03                  PIC  X(1000).

       WORKING-STORAGE         SECTION.

       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST144 ".

           03  WK-PRM1-F-NAME  PIC  X(032) VALUE "TEST10.PIN2".
           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST10.POT1".
           03  WK-POT1-F-NAME  PIC  X(064) VALUE 
      *         "TEST103.ＭｉｓｓＡＶ　ＸＸＸＸ.PIN1".
               "TEST103.ＭｉｓｓＡＶ　".
           03  WK-PRM1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PRM1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PRM1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-PRM1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM1        PIC  X(500) VALUE SPACE
           03  WK-ITEM2        PIC  X(500) VALUE SPACE
           03  WK-ITEM3        PIC  X(500) VALUE SPACE
           03  WK-ITEM4        PIC  X(500) VALUE SPACE
           03  WK-ITEM5        PIC  X(500) VALUE SPACE

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-1      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-2      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-3      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-4      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-5      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-6      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-7      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-8      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-9      BINARY-LONG SYNC VALUE ZERO.

           03  WK-ARGUMENT-NUMBER BINARY-LONG SYNC VALUE ZERO.
           03  WK-ACCEPT1       PIC  X(100) VALUE SPACE.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  K1              BINARY-LONG SYNC VALUE ZERO.
           03  K1-MAX          BINARY-LONG SYNC VALUE ZERO.
           03  L1              BINARY-LONG SYNC VALUE ZERO.
           03  L2              BINARY-LONG SYNC VALUE ZERO.
           03  P1              BINARY-LONG SYNC VALUE ZERO.
           03  P2              BINARY-LONG SYNC VALUE ZERO.
           03  P3              BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-JYOGAI       PIC  X(001) VALUE "N".
           03  SW-TARGET       PIC  X(001) VALUE "N".

       01  TBL-AREA.
           03  TBL01-AREA      OCCURS 2000
                               ASCENDING  KEY IS TBL01-TITLE
                               DESCENDING KEY IS TBL01-UNCEN.
             05  TBL01-TITLE   PIC  X(1000) VALUE HIGH-VALUE.
             05  TBL01-TITLE-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-HTTPS   PIC  X(500) VALUE SPACE.
             05  TBL01-HTTPS-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-UNCEN   PIC  X(001) VALUE SPACE.
             05  TBL01-SEQ     PIC  9(005) VALUE ZERO.

       PROCEDURE               DIVISION.
       M100-10.

      *    *** START DISPLAY,OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

                   IF      PIN1-REC (1:25) = '<a target="_blank" href="'
      *    *** PIN1-REC 除外かチェック
                           PERFORM S130-10     THRU    S130-EX
                           IF      SW-JYOGAI   =       "Y"
                                   CONTINUE
                           ELSE
                                   MOVE    "Y"         TO      SW-TARGET
      *    *** HTTPS 抽出
                                   PERFORM S100-10     THRU    S100-EX
                           END-IF
                   ELSE

                           IF      SW-TARGET   =       "Y"
                               MOVE    "N"         TO      SW-TARGET
      *    *** PIN1-REC 除外かチェック２
                               PERFORM S140-10     THRU    S140-EX
                               IF      SW-JYOGAI   =       "Y"
      *    *** 除外分
      *    *** テーブルセット １つ前にする
                                       ADD     -1          TO    K1
                                       MOVE    K1          TO    K1-MAX
                               ELSE
      *    *** タイトル 抽出
                                       PERFORM S110-10     THRU  S110-EX
                               END-IF
                           ELSE
      *    *** その他は読み飛ばし
                               CONTINUE
                           END-IF
                   END-IF

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

      *    *** WRITE POT1
           PERFORM S120-10     THRU    S120-EX

      *    *** CLOSE,END DISPLAY
           PERFORM S900-10     THRU    S900-EX
           .
       M100-EX.
           STOP    RUN.

      *    *** START DISPLAY,OPEN,READ PRM1
       S010-10.

           DISPLAY WK-PGM-NAME " START"

           MOVE    WK-PGM-NAME TO      WDT-DATE-TIME-PGM
           MOVE    "S"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA

           ACCEPT  WK-ARGUMENT-NUMBER FROM ARGUMENT-NUMBER

           EVALUATE WK-ARGUMENT-NUMBER
               WHEN 0
                   CONTINUE
               WHEN 1
                   ACCEPT  WK-ACCEPT1 FROM ARGUMENT-VALUE
                   DISPLAY WK-PGM-NAME " WK-ACCEPT1=" WK-ACCEPT1
               WHEN OTHER
                   DISPLAY WK-PGM-NAME " WK-ARGUMENT-NUMBER ERROR="
                           WK-ARGUMENT-NUMBER
                   DISPLAY WK-PGM-NAME 
                           " ARGUMENT-VALUE 指定無しか１個指定"
                           " TEST144 MissAV.XXXX.html <=例"
                   STOP    RUN
           END-EVALUATE

           OPEN    INPUT       PRM1-F
                               PIN1-F

           IF      WK-ARGUMENT-NUMBER = 1
                   MOVE    22          TO      P1
      *    *** 女優名等セット
                   PERFORM VARYING J FROM 8 BY 1
                           UNTIL WK-ACCEPT1 (J:1) = "."
                           ADD      1          TO       P1
                           MOVE     WK-ACCEPT1 (J:1) TO 
                                    WK-POT1-F-NAME (P1:1)
                   END-PERFORM
                   ADD     1           TO      P1
                   IF      P1          >       60
                           DISPLAY WK-PGM-NAME " WK-POT1-F-NAME"
                                   " OVER > 64"
                           STOP    RUN
                   END-IF
                   MOVE     ".PIN1"    TO       WK-POT1-F-NAME (P1:5)
           ELSE
             READ    PRM1-F
               AT END
                   MOVE    HIGH-VALUE  TO      WK-PRM1-EOF
               NOT AT END
                   ADD     1           TO      WK-PRM1-CNT
                   MOVE    22          TO      P1
      *    *** 女優名等セット
                   PERFORM VARYING J FROM 8 BY 1
                           UNTIL PRM1-REC (J:1) = "."
                           ADD      1          TO       P1
                           MOVE     PRM1-REC (J:1) TO 
                                    WK-POT1-F-NAME (P1:1)
                   END-PERFORM
                   ADD     1           TO      P1
                   IF      P1          >       60
                           DISPLAY WK-PGM-NAME " WK-POT1-F-NAME"
                                   " OVER > 64"
                           STOP    RUN
                   END-IF
                   MOVE     ".PIN1"    TO       WK-POT1-F-NAME (P1:5)
             END-READ
           END-IF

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
                   IF      WK-PIN1-LEN >=       20000
                        DISPLAY WK-PGM-NAME " WK-PIN1-CNT=" WK-PIN1-CNT
                                  " PIN1-F LEN OVER 20000 =< "
                                  WK-PIN1-LEN
                           STOP    RUN
                   END-IF
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** HTTPS 抽出
       S100-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN

           UNSTRING PIN1-REC
                   DELIMITED BY '"' OR '#'
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN
           END-UNSTRING

           ADD     1           TO      K1
           MOVE    K1          TO      TBL01-SEQ   (K1)

           IF      K1          >       2000
                   DISPLAY WK-PGM-NAME " TBL01 OVER > 2000"
                   DISPLAY " WK-PIN1-CNT=" WK-PIN1-CNT
                   DISPLAY " K1=" K1
                   STOP    RUN
           END-IF

           IF      WK-ITEM4-LEN >      500
                   DISPLAY WK-PGM-NAME " TBL01-HTTPS-LEN"
                          " OVER > 500"
                   DISPLAY " WK-PIN1-CNT=" WK-PIN1-CNT
                   DISPLAY " PIN1-REC=" PIN1-REC (1:200)
                   STOP    RUN
           END-IF

           MOVE    WK-ITEM4    TO      TBL01-HTTPS     (K1)
           MOVE    WK-ITEM4-LEN TO     TBL01-HTTPS-LEN (K1)

           IF      WK-ITEM4 (WK-ITEM4-LEN - 14:15) =  "uncensored-leak"
                   MOVE    "Y"         TO      TBL01-UNCEN (K1)
           END-IF

           MOVE    K1          TO      K1-MAX
           .
       S100-EX.
           EXIT.

      *    *** タイトル 抽出
       S110-10.

           IF      WK-PIN1-LEN >       1000
                   DISPLAY WK-PGM-NAME " TBL01-TITLE-LEN"
                           " OVER > 1000"
                   STOP    RUN
           END-IF

           MOVE    PIN1-REC    TO      TBL01-TITLE     (K1)
           INSPECT TBL01-TITLE (K1)
                   REPLACING ALL "," BY "."
           MOVE    WK-PIN1-LEN TO      TBL01-TITLE-LEN (K1)
           .
       S110-EX.
           EXIT.

      *    *** WRITE POT1
       S120-10.

           SORT    TBL01-AREA
                   ASCENDING  KEY TBL01-TITLE
                   DESCENDING KEY TBL01-UNCEN

           PERFORM VARYING K1 FROM 1 BY 1
                   UNTIL K1 > K1-MAX

                   MOVE    SPACE       TO      POT1-REC
                   MOVE    1           TO      P3

                   MOVE    TBL01-TITLE-LEN (K1) TO L2
                   MOVE    TBL01-TITLE (K1) (1:L2) TO POT1-REC (P3:L2)
                   ADD     L2          TO      P3

                   MOVE    ","         TO      POT1-REC (P3:1)
                   ADD     1           TO      P3

                   MOVE    TBL01-HTTPS-LEN (K1) TO L2
                   MOVE    TBL01-HTTPS (K1) (1:L2) TO POT1-REC (P3:L2)
                   ADD     L2          TO      P3

                   MOVE    ","         TO      POT1-REC (P3:1)
                   ADD     1           TO      P3

                   MOVE    TBL01-UNCEN (K1) TO POT1-REC (P3:1)
                   ADD     1           TO      P3

                   MOVE    ","         TO      POT1-REC (P3:1)
                   ADD     1           TO      P3

      *             MOVE    TBL01-SEQ (K1) TO   POT1-REC (P3:5)
      *    *** ページ無時は順位ＺＥＲＯにする、TEST54で非表示になる
                   MOVE    ZERO        TO      POT1-REC (P3:5)
                   ADD     5           TO      P3

                   MOVE    ","         TO      POT1-REC (P3:1)
                   ADD     1           TO      P3

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-PERFORM
           .
       S120-EX.
           EXIT.

      *    *** PIN1-REC 除外かチェック
       S130-10.

           MOVE    ZERO        TO      WK-COUNT-1
                                       WK-COUNT-2
                                       WK-COUNT-3
                                       WK-COUNT-4
                                       WK-COUNT-5
                                       WK-COUNT-6
                                       WK-COUNT-7
                                       WK-COUNT-8
                                       WK-COUNT-9

           INSPECT PIN1-REC TALLYING
                   WK-COUNT-1 FOR ALL "actresses"
                   WK-COUNT-2 FOR ALL "search"
                   WK-COUNT-3 FOR ALL "makers"
                   WK-COUNT-4 FOR ALL "series"
                   WK-COUNT-5 FOR ALL "genres"
                   WK-COUNT-6 FOR ALL "tags"
                   WK-COUNT-7 FOR ALL "labels"
                   WK-COUNT-8 FOR ALL "actors"
                   WK-COUNT-9 FOR ALL "directors"

           MOVE    "N"         TO      SW-JYOGAI
           IF      WK-COUNT-1 NOT = ZERO
                OR WK-COUNT-2 NOT = ZERO
                OR WK-COUNT-3 NOT = ZERO
                OR WK-COUNT-4 NOT = ZERO
                OR WK-COUNT-5 NOT = ZERO
                OR WK-COUNT-6 NOT = ZERO
                OR WK-COUNT-7 NOT = ZERO
                OR WK-COUNT-8 NOT = ZERO
                OR WK-COUNT-9 NOT = ZERO
                   MOVE    "Y"         TO      SW-JYOGAI
           ELSE

             IF    PIN1-REC (26:28) =
                   'https://missav.ai/ja/search/'
               OR
                   PIN1-REC (26:24) =
                   'https://ja.myavlive.com/'
               OR
                   PIN1-REC (26:19) =
                   'https://missav.ai/"'
               OR
                   PIN1-REC (26:21) =
                   'https://missav.ai/ja"'
               OR
                   PIN1-REC (26:24) =
                   'https://go.myavlive.com/'
               OR
                   PIN1-REC (26:21) =
                   'https://missav.ai/dm"'
               OR
                   PIN1-REC (26:28) =
                   'https://missav.ai/ja/contact'
               OR
                   PIN1-REC (26:27) =
                   'https://missav.ai/ja/genres'
               OR
                   PIN1-REC (26:27) =
                   'https://missav.ai/ja/makers'
               OR
                   PIN1-REC (26:27) =
                   'https://missav.ai/ja/upload'
               OR
                   PIN1-REC (26:30) =
                   'https://missav.ai/ja/actresses'
               OR
                   PIN1-REC (26:24) =
                   'https://missav.ai/ja/ads'
               OR
                   PIN1-REC (26:28) =
                   'https://missav.ai/ja/release'
               OR
                   PIN1-REC (26:24) =
                   'https://missav.ai/ja/new'
               OR
                   PIN1-REC (26:24) =
                   'https://theporndude.com/'
               OR
                   PIN1-REC (26:26) =
                   'https://missav.ai/ja/site/'
               OR
                   PIN1-REC (26:26) =
                   'https://missav.ai/ja/terms'
               OR
                   PIN1-REC (26:22) =
                   'https://jerkdolls.com/'
               OR
                   PIN1-REC (26:24) =
                   'https://go.mayzaent.com/'
               OR
                   PIN1-REC (WK-PIN1-LEN - 2:3) = '#">'
      *         OR
      *             PIN1-REC (26:43) =
      *             'https://missav.ai/dm26/ja/fc2-ppv-2550569#"'
      *         OR
      *             PIN1-REC (26:43) =
      *             'https://missav.ai/dm26/ja/fc2-ppv-2517346#"'
               OR
                   PIN1-REC (26:15) =
                   'https://bit.ly/'
               OR
                   PIN1-REC (26:36) =
                   'https://missav.ai/ja/uncensored-leak'
               OR
                   PIN1-REC (26:38) =
                   'https://missav.ai/ja/english-subtitle'
               OR
                   PIN1-REC (26:30) =
                   'https://missav.ai/dm8/ja/tags/'
               OR
                   PIN1-REC (26:32) =
                   'https://missav.ai/dm240/ja/tags/'
               OR
                   PIN1-REC (26:30) =
                   'https://missav.ai/dm4/ja/tags/'
               OR
                   PIN1-REC (26:31) =
                   'https://missav.ai/dm13/ja/tags/'
               OR
                   PIN1-REC (26:26) =
                   'https://missav.ai/ja/tags/'
               OR
                   PIN1-REC (26:32) =
                   'https://missav.ai/dm159/ja/tags/'
               OR
                   PIN1-REC (26:31) =
                   'https://missav.ai/dm75/ja/tags/'
               OR
                   PIN1-REC (26:31) =
                   'https://missav.ai/dm31/ja/tags/'
               OR
                   PIN1-REC (26:30) =
                   'https://missav.ai/dm1/ja/tags/'
               OR
                   PIN1-REC (26:27) =
                   'https://go.greentrafsa.com/'

                   MOVE    "Y"         TO      SW-JYOGAI
           ELSE
                   CONTINUE
           END-IF
           .
       S130-EX.
           EXIT.

      *    *** PIN1-REC 除外かチェック２
       S140-10.

           MOVE    "N"         TO      SW-JYOGAI

      *    *** 無修正
           IF      PIN1-REC (1:09) = 
                   X"E784A1E4BFAEE6ADA3"
      *    *** 英語字幕
                OR PIN1-REC (1:12) = 
                   X"E88BB1E8AA9EE5AD97E5B995"
      *    *** 時刻？
                OR ( PIN1-REC (1:1) = ":"
                OR PIN1-REC (2:1) = ":"
                OR PIN1-REC (3:1) = ":" 
                OR WK-PIN1-LEN = 1 )
      *    *** かわいい
                OR PIN1-REC (1:12) = X"E3818BE3828FE38184E38184"
      *    *** オリジナル
                OR PIN1-REC (1:15) = X"E382AAE383AAE382B8E3838AE383AB"
      *    *** スレンダー
                OR PIN1-REC (1:15) = X"E382B9E383ACE383B3E38380E383BC"
      *    *** ダウンロード
                OR PIN1-REC (1:18) = 
                   X"E38380E382A6E383B3E383ADE383BCE38389"
      *    *** 可愛い
                OR PIN1-REC (1:09) = X"E58FAFE6849BE38184"
      *    *** 巨乳
                OR PIN1-REC (1:06) = X"E5B7A8E4B9B3"
      *    *** 美脚
                OR PIN1-REC (1:06) = X"E7BE8EE8849A"
      *    *** 顔射
                OR PIN1-REC (1:06) = X"E9A194E5B084"
      *    *** ロリ
                OR PIN1-REC (1:06) = X"E383ADE383AA"

                   MOVE    "Y"         TO      SW-JYOGAI
           ELSE
                   CONTINUE
           END-IF
           .
       S140-EX.
           EXIT.


      *    *** CLOSE,END DISPLAY
       S900-10.

           CLOSE   PRM1-F
                   PIN1-F
                   POT1-F

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           DISPLAY WK-PGM-NAME " END"
           MOVE    WK-PRM1-CNT TO      WK-PRM1-CNT-E
           DISPLAY WK-PGM-NAME " PRM1 件数 = " WK-PRM1-CNT-E
                   " (" WK-PRM1-F-NAME ")"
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
