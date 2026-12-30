      *    *** TEST74 スマホ、タブレット用 IMAGE 作成
      *    *** スマホのA0ｓｓＡＶ.html で動画のサムネイル表示されない時
      *    *** 実行する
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
      *    *** PIN2 は、スマホのYouTubeＡＸ\image をPC にダウンロードし
      *    *** DIR イメージを格納しておく
      *    *** PIN2 に存在するファイルは出力しない
      *    *** 
      *    *** TEST10 #bookmarks.html.xvi
      *    ***    ｜
      *    *** TEST74
      *    ***    ｜
      *    *** TEST53 050
      *    ***    ｜
      *    *** TEST54 S  => indexＳssAV.html でスマホ、タブレット用
      *    ***    ｜
      *    *** TEST155
      *    ***    ｜
      *    *** python download.py
      *    *** 
      *    *** ..COBOL\image 配下のxx.img をスマホに送り、
      *    *** ＹｏｕＴｕｂｅＡＸ\imageにCOPYする

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST155.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** MissAV html作成時のTEST74.POT1 を入力
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** スマホ、タブレットのimageに登録されたXX.jpgをパソコンに送り
      *    *** dir *.jpg のディレクトリを格納しておく
      *    *** C:\Users\koko\OneDrive\ドキュメント\COBOL\image\送信済\image7
      *    *** C:\Users\koko\ドキュメントL\COBOL\image\送信済\image70 に変更
      *    *** 格納してから、スマホ、タブレットに送信に変更、
       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** 白咲碧,https://fourhoi.com/actress/1025054-t.jpg ,...
      *    *** https://fourhoi.com/actress/ のみを抽出し、女優名をサーチし
      *    *** PIN2になければ、1025054-t.jpg を出力する

       SELECT PIN3-F           ASSIGN   WK-PIN3-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** スマホ、タブレットに未登録のXX,jpg 抽出用、Python 入力CSV作成
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** サムネイル未登録の女優名等登録
       SELECT POT2-F           ASSIGN   WK-POT2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** COPY コマンド 1
       SELECT POT3-F           ASSIGN   WK-POT3-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** COPY コマンド 2
       SELECT POT4-F           ASSIGN   WK-POT4-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(1000).

       FD  PIN2-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03                  PIC  X(200).

       FD  PIN3-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN3-LEN.
       01  PIN3-REC.
           03                  PIC  X(1000).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03                  PIC  X(1000).

       FD  POT2-F
           LABEL RECORDS ARE STANDARD.
       01  POT2-REC.
           03                  PIC  X(100).

       FD  POT3-F
           LABEL RECORDS ARE STANDARD.
       01  POT3-REC.
           03                  PIC  X(100).

       FD  POT4-F
           LABEL RECORDS ARE STANDARD.
       01  POT4-REC.
           03                  PIC  X(100).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST155 ".
           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST74.POT1".
           03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST155.PIN2".
           03  WK-PIN3-F-NAME  PIC  X(032) VALUE "TEST54.PIN2".
      *     03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST155.POT1".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST153.POT1".
           03  WK-POT2-F-NAME  PIC  X(032) VALUE "TEST155.POT2".
           03  WK-POT3-F-NAME  PIC  X(032) VALUE "TEST155.POT3".
           03  WK-POT4-F-NAME  PIC  X(032) VALUE "TEST155.POT4".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN2-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN3-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN3-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN3-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT3-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT4-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN3-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT3-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT4-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-ITEM1        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM2        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM3        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM4        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM5        PIC  X(1000) VALUE SPACE.
           03  WK-IMG          PIC  X(100) VALUE SPACE.
           03  WK-NAME         PIC  X(100) VALUE SPACE.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM11-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM11       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM21       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM31       PIC  X(1000) VALUE SPACE.

           03  WK-COUNT-1      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-2      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-3      BINARY-LONG SYNC VALUE ZERO.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  INDEX-AREA,
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I1              BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  J1              BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-END          PIC  X(001) VALUE "N".

       01  TABLE-AREA1,
           03  TBL01-AREA      OCCURS 10000
                               INDEXED BY TBL01-IDX
                               ASCENDING  KEY IS TBL01-IMG.
             05  TBL01-IMG     PIC  X(100) VALUE HIGH-VALUE.

       01  TABLE-AREA2,
           03  TBL02-AREA      OCCURS 10000
                               INDEXED BY TBL02-IDX
                               ASCENDING  KEY IS TBL02-NAME.
             05  TBL02-NAME    PIC  X(100) VALUE HIGH-VALUE.
             05  TBL02-HTTPS   PIC  X(100) VALUE HIGH-VALUE.
             05  TBL02-HTTPS-LEN BINARY-LONG SYNC VALUE ZERO.

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN2
           PERFORM S030-10     THRU    S030-EX

           PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE
                   IF      PIN2-REC (1:4) IS   NUMERIC
                     AND   PIN2-REC (WK-PIN2-LEN - 3:4) = ".jpg"

      *    *** TBL01 SET
                           PERFORM S032-10     THRU    S032-EX
                   END-IF

      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX
           END-PERFORM

           SORT    TBL01-AREA
                   ASCENDING  KEY TBL01-IMG



      *    *** READ PIN3
           PERFORM S040-10     THRU    S040-EX

           PERFORM UNTIL WK-PIN3-EOF = HIGH-VALUE
                   IF      WK-ITEM2 (1:23) =
                           "https://pics.dmm.co.jp/"
                        OR WK-ITEM2 (1:27) =
                           "https://www.minnano-av.com/"
                        OR WK-ITEM2 (1:28) =
                           "https://fourhoi.com/actress/"
                        OR WK-ITEM2 (1:29) =
                           "https://d.surrit.com/actress/"
      *    *** TBL02 SET
                           PERFORM S042-10     THRU    S042-EX
                   ELSE
                           CONTINUE
                   END-IF

      *    *** READ PIN3
                   PERFORM S040-10     THRU    S040-EX
           END-PERFORM

           SORT    TBL02-AREA
                   ASCENDING  KEY TBL02-NAME

      *    *** PIN3 CLOSE,OPEN
           PERFORM S012-10     THRU    S012-EX



      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
      *    *** ジャパリMissAV　女優名あ
                   OR ( PIN1-REC (1:17) =
                           X"E382B8E383A3E38391E383AA4D69737341"
                    AND PIN1-REC (18:16) =
                           X"56E38080E5A5B3E584AAE5908DE38182" )

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
      *    *** ジャパリMissAV　可愛い・Ｍ
                   IF      PIN1-REC (01:18) =
                           X"E382B8E383A3E38391E383AA4D6973734156"
                       AND PIN1-REC (19:18) =
                           X"E38080E58FAFE6849BE38184E383BBEFBCAD"
                           MOVE    "Y"         TO      SW-END
                           DISPLAY WK-PIN1-CNT " " SW-END
                   END-IF
                   IF      PIN1-REC (1:1) =    "%"
                        OR PIN1-REC (1:12) = 
      *    *** ジャパリ
                           X"E382B8E383A3E38391E383AA"
                        OR PIN1-REC (WK-PIN1-LEN - 4 :5) =   ",OF ,"
      *    *** 女優リスト ランク順
                        OR PIN1-REC (1:28) =
             X"E5A5B3E584AAE383AAE382B9E3838820E383A9E383B3E382AFE9A086"
                           CONTINUE
                   ELSE
      *    *** https://fourhoi.com/XXX.jpg 作成
      *    *** TEST74.POT1 分　動画分
                           PERFORM S100-10     THRU    S100-EX
                   END-IF

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM



      *    *** READ PIN3
      *     PERFORM S040-10     THRU    S040-EX

      *     PERFORM UNTIL WK-PIN3-EOF = HIGH-VALUE
      *             IF      WK-ITEM2 (1:28)
      *                   = "https://fourhoi.com/actress/"
      *                  OR WK-ITEM2 (1:29)
      *                   = "https://d.surrit.com/actress/"
      *    *** https://fourhoi.com/actress/XXX.jpg 作成
      *    *** TEST54.PIN2 分　女優分
      *                     PERFORM S110-10     THRU    S110-EX
      *             ELSE
      *                     CONTINUE
      *             END-IF

      *    *** READ PIN3
      *             PERFORM S040-10     THRU    S040-EX
      *     END-PERFORM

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
                               PIN2-F
                               PIN3-F
                   OUTPUT      POT1-F
                               POT2-F
                               POT3-F
                               POT4-F

           MOVE    "O"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

      *    *** 1件目ヘッダー
           MOVE    "url,filename," TO  POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *****     CALL "COBDUMP" USING  WK-DATA
           .
       S010-EX.
           EXIT.

      *    *** PIN3 CLOSE,OPEN
       S012-10.

           CLOSE   PIN3-F
           OPEN    INPUT       PIN3-F
           MOVE    LOW-VALUE   TO      WK-PIN3-EOF
           .
       S012-EX.
           EXIT.

      *    *** READ PIN1
       S020-10.

           READ    PIN1-F
               AT END
                   MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT AT END
                   ADD     1           TO      WK-PIN1-CNT
                   MOVE    ",,,"       TO      PIN1-REC 
                                               (WK-PIN1-LEN + 1:3)
                   ADD     3           TO      WK-PIN1-LEN
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** READ PIN2
       S030-10.

           READ    PIN2-F
               AT END
                   MOVE    HIGH-VALUE  TO      WK-PIN2-EOF
               NOT AT END
                   ADD     1           TO      WK-PIN2-CNT
           END-READ
           .
       S030-EX.
           EXIT.

      *    *** TBL01 SET
       S032-10.

           ADD     1           TO      I1
           IF      I1          >       10000
                   DISPLAY WK-PGM-NAME " TBL01 OVER I1=" I1
                   STOP    RUN
           END-IF

           MOVE    PIN2-REC (37:100) TO TBL01-IMG (I1)
           .
       S032-EX.
           EXIT.

      *    *** READ PIN3
       S040-10.

           READ    PIN3-F
               AT END
                   MOVE    HIGH-VALUE  TO      WK-PIN3-EOF
               NOT AT END
                   ADD     1           TO      WK-PIN3-CNT
                   MOVE    ",,,"       TO      PIN3-REC 
                                               (WK-PIN3-LEN + 1:3)
                   ADD     3           TO      WK-PIN3-LEN

                   MOVE    SPACE       TO      WK-ITEM1
                                               WK-ITEM2
                                               WK-ITEM3

                   MOVE    ZERO        TO      WK-ITEM1-LEN
                                               WK-ITEM2-LEN
                                               WK-ITEM3-LEN
                   UNSTRING PIN3-REC
                       DELIMITED BY " ," OR ","
                       INTO
                           WK-ITEM1 COUNT WK-ITEM1-LEN
                           WK-ITEM2 COUNT WK-ITEM2-LEN
                           WK-ITEM3 COUNT WK-ITEM3-LEN
                   END-UNSTRING
           END-READ
           .
       S040-EX.
           EXIT.

      *    *** TBL02 SET
       S042-10.

           ADD     1           TO      J1
           IF      J1          >       10000
                   DISPLAY WK-PGM-NAME " TBL02 OVER J1=" J1
                   STOP    RUN
           END-IF

           IF      WK-ITEM2 (1:28) =   "https://fourhoi.com/actress/"
                OR WK-ITEM2 (1:29) =   "https://d.surrit.com/actress/"

      *             MOVE    WK-ITEM1    TO      WK-ITEM11
      *             MOVE    WK-ITEM2    TO      WK-ITEM21
      *             MOVE    SPACE       TO      WK-ITEM1
      *                                         WK-ITEM2
      *                                         WK-ITEM3
      *                                         WK-ITEM4
      *                                         WK-ITEM5

      *             MOVE    ZERO        TO      WK-ITEM1-LEN
      *                                         WK-ITEM2-LEN
      *                                         WK-ITEM3-LEN
      *                                         WK-ITEM4-LEN
      *                                         WK-ITEM5-LEN
      *             UNSTRING WK-ITEM21
      *                     DELIMITED BY '/' OR " "
      *                     INTO
      *                     WK-ITEM1 COUNT WK-ITEM1-LEN
      *                     WK-ITEM2 COUNT WK-ITEM2-LEN
      *                     WK-ITEM3 COUNT WK-ITEM3-LEN
      *                     WK-ITEM4 COUNT WK-ITEM4-LEN
      *                     WK-ITEM5 COUNT WK-ITEM5-LEN
      *    *** https://fourhoi.com/actress/1029374-t.jpg
      *    *** 1029374-t.jpg をセット
      *             MOVE    WK-ITEM11   TO      TBL02-NAME (J1)
      *             MOVE    WK-ITEM5    TO      TBL02-IMG  (J1)
                   MOVE    WK-ITEM1    TO      TBL02-NAME  (J1)
                   MOVE    WK-ITEM2    TO      TBL02-HTTPS (J1)
                   MOVE    WK-ITEM2-LEN TO     TBL02-HTTPS-LEN (J1)

           ELSE
      *    *** 女優名セット
                   MOVE    WK-ITEM1    TO      TBL02-NAME (J1)
           END-IF
           .
       S042-EX.
           EXIT.

      *    *** https://fourhoi.com/XXX.jpg 作成
      *    *** TEST74.POT1 分　動画分
       S100-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
           UNSTRING PIN1-REC
               DELIMITED BY " ," OR ","
               INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
           END-UNSTRING
           MOVE    WK-ITEM1    TO      WK-ITEM11
           MOVE    WK-ITEM1-LEN TO     WK-ITEM11-LEN

           MOVE    ZERO        TO      WK-COUNT-1
                                       WK-COUNT-2
                                       WK-COUNT-3
           INSPECT WK-ITEM2 TALLYING
                   WK-COUNT-1 FOR ALL "actresses"
                   WK-COUNT-2 FOR ALL "search"
                   WK-COUNT-3 FOR ALL "actors"

           MOVE    WK-ITEM3    TO      POT1-REC
           COMPUTE P = WK-ITEM3-LEN + 1
           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    WK-ITEM3    TO      WK-ITEM31
           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5
                                       WK-IMG

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN

           IF      WK-ITEM31 (1:1) =   SPACE

               IF      WK-COUNT-1  =       ZERO
                   AND WK-COUNT-2  =       ZERO
                   AND WK-COUNT-3  =       ZERO
                       CONTINUE
               ELSE
                   MOVE    WK-ITEM11   TO      WK-NAME
                   MOVE    ".jpg"      TO      WK-NAME 
                                               (WK-ITEM11-LEN + 1:4)
                   MOVE    WK-NAME     TO      WK-IMG

      *    ***
                   IF      SW-END      =       "N"
                       SEARCH ALL TBL01-AREA
                           AT  END
      *    *** スマホに無いIMGを出力
      *    *** 名前のみで比較するため、.jpg <= SPACE
                               MOVE    SPACE       TO      WK-NAME 
                                                   (WK-ITEM11-LEN + 1:4)
      *    *** actresses,search,actors チェック
                               PERFORM S102-10     THRU    S102-EX

                           WHEN TBL01-IMG (TBL01-IDX) = WK-NAME
      *                         MOVE    "XCOPY "    TO      POT4-REC
      *                         MOVE    WK-NAME  (1:WK-ITEM11-LEN + 4) TO
      *                                 POT4-REC (7:WK-ITEM11-LEN + 4)
      *                         COMPUTE P = 7 + WK-ITEM11-LEN + 4
      *                         MOVE    " image7\ /H /Y" TO 
      *                                 POT4-REC (P:14)
      *                         WRITE   POT4-REC
      *                         ADD     1           TO      WK-POT4-CNT
                               CONTINUE
                       END-SEARCH
                   END-IF
               END-IF
           ELSE
                   UNSTRING WK-ITEM31
                       DELIMITED BY '/' OR "-uncensored-leak"
                                        OR "-chinese-subtitle"
                                        OR "-english-subtitle"
                       INTO
                           WK-ITEM1 COUNT WK-ITEM1-LEN
                           WK-ITEM2 COUNT WK-ITEM2-LEN
                           WK-ITEM3 COUNT WK-ITEM3-LEN
                           WK-ITEM4 COUNT WK-ITEM4-LEN
                           WK-ITEM5 COUNT WK-ITEM5-LEN

      *    *** uncensored-leak を取ってセット
                   MOVE    WK-ITEM4    TO      POT1-REC (P:WK-ITEM4-LEN)
                                               WK-IMG (1:WK-ITEM4-LEN)
                   COMPUTE P = P + WK-ITEM4-LEN
                   MOVE    ".jpg,"     TO      POT1-REC (P:5)
                                             WK-IMG (WK-ITEM4-LEN + 1:4)
                   ADD     5           TO      P

                   SEARCH ALL TBL01-AREA
                       AT  END
      *    *** スマホに無いIMGを出力
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT

                           MOVE    "XCOPY "    TO      POT3-REC
                           MOVE    WK-IMG (1:WK-ITEM4-LEN + 4) TO
                                   POT3-REC (7:WK-ITEM4-LEN + 4)
                           COMPUTE P = 7 + WK-ITEM4-LEN + 4
                           MOVE    " image7\ /H /Y" TO POT3-REC (P:14)
                           WRITE   POT3-REC
                           ADD     1           TO      WK-POT3-CNT

      *    *** TBL01 = TEST155.PIN2 (スマホ登録済.jpg ディレクトリ)
                       WHEN TBL01-IMG (TBL01-IDX) = WK-IMG
      *                     MOVE    "XCOPY "    TO      POT3-REC
      *                     MOVE    WK-IMG (1:WK-ITEM4-LEN + 4) TO
      *                             POT3-REC (7:WK-ITEM4-LEN + 4)
      *                     COMPUTE P = 7 + WK-ITEM4-LEN + 4
      *                     MOVE    " image7\ /H /Y" TO POT3-REC (P:14)
      *                     WRITE   POT3-REC
      *                     ADD     1           TO      WK-POT3-CNT
                           CONTINUE
                   END-SEARCH
           END-IF
           .
       S100-EX.

      *    *** actresses,search,actors チェック
       S102-10.

      *    ***
           SEARCH ALL TBL02-AREA
               AT  END
      *    *** スマホに無いIMGを出力
                   MOVE    WK-NAME     TO      POT2-REC
                   WRITE   POT2-REC
                   ADD     1           TO      WK-POT2-CNT

                   MOVE    "XCOPY "    TO      POT4-REC
                   MOVE    WK-IMG   (1:WK-ITEM11-LEN + 4) TO
                           POT4-REC (7:WK-ITEM11-LEN + 4)
                   COMPUTE P = 7 + WK-ITEM11-LEN + 4
                   MOVE    " image7\ /H /Y" TO POT4-REC (P:14)
                   WRITE   POT4-REC
                   ADD     1           TO      WK-POT4-CNT

      *    *** TBL02 = TEST54.PIN2 
               WHEN TBL02-NAME (TBL02-IDX) = WK-NAME
                   IF      TBL02-HTTPS (TBL02-IDX) (1:28)
                         = "https://fourhoi.com/actress/"
                        OR TBL02-HTTPS (TBL02-IDX) (1:29)
                         = "https://d.surrit.com/actress/"
      *    *** https://fourhoi.com/ チェック
                           PERFORM S104-10     THRU    S104-EX
                   ELSE
      *    *** Minnano-AV,DMM 作成不要
      *                     MOVE    "XCOPY "    TO      POT4-REC
      *                     MOVE    WK-IMG   (1:WK-ITEM11-LEN + 4) TO
      *                             POT4-REC (7:WK-ITEM11-LEN + 4)
      *                     COMPUTE P = 7 + WK-ITEM11-LEN + 4
      *                     MOVE    " image7\ /H /Y" TO POT4-REC (P:14)
      *                     WRITE   POT4-REC
      *                     ADD     1           TO      WK-POT4-CNT
                           CONTINUE
                   END-IF
           END-SEARCH
           .
       S102-EX.

      *    *** https://fourhoi.com/ チェック
       S104-10.

           MOVE    TBL02-HTTPS (TBL02-IDX) TO POT1-REC
           COMPUTE P = TBL02-HTTPS-LEN (TBL02-IDX) + 1
           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    TBL02-HTTPS (TBL02-IDX) TO WK-ITEM31
           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5
                                       WK-IMG

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN
           UNSTRING WK-ITEM31
               DELIMITED BY '/' OR " "
               INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN

           MOVE    WK-ITEM5    TO      POT1-REC (P:WK-ITEM5-LEN)
                                       WK-IMG (1:WK-ITEM5-LEN)

           SEARCH ALL TBL01-AREA
               AT  END
      *    *** スマホに無いIMGを出力
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   MOVE    "XCOPY "    TO      POT4-REC
                   MOVE    WK-IMG   (1:WK-ITEM5-LEN) TO
                           POT4-REC (7:WK-ITEM5-LEN)
                   COMPUTE P = 7 + WK-ITEM5-LEN
                   MOVE    " image7\ /H /Y" TO POT4-REC (P:14)
                   WRITE   POT4-REC
                   ADD     1           TO      WK-POT4-CNT

               WHEN TBL01-IMG (TBL01-IDX) = WK-IMG

      *             MOVE    "XCOPY "    TO      POT4-REC
      *             MOVE    WK-IMG   (1:WK-ITEM5-LEN) TO
      *                     POT4-REC (7:WK-ITEM5-LEN)
      *             COMPUTE P = 7 + WK-ITEM5-LEN
      *             MOVE    " image7\ /H /Y" TO POT4-REC (P:14)
      *             WRITE   POT4-REC
      *             ADD     1           TO      WK-POT4-CNT
                   CONTINUE
           END-SEARCH
           .
       S104-EX.

      *    *** S110-10 は現在未使用
      *    *** 
      *    *** https://fourhoi.com/actress/XXX.jpg 作成
      *    *** TEST54.PIN2 分　女優分
       S110-10.

           MOVE    WK-ITEM2    TO      POT1-REC
           COMPUTE P = WK-ITEM2-LEN + 1
           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    WK-ITEM2    TO      WK-ITEM21
           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5
                                       WK-IMG

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN

           IF      WK-ITEM21 (1:1) NOT = SPACE

                   UNSTRING WK-ITEM21
                           DELIMITED BY '/' OR " "
                           INTO
                           WK-ITEM1 COUNT WK-ITEM1-LEN
                           WK-ITEM2 COUNT WK-ITEM2-LEN
                           WK-ITEM3 COUNT WK-ITEM3-LEN
                           WK-ITEM4 COUNT WK-ITEM4-LEN
                           WK-ITEM5 COUNT WK-ITEM5-LEN

                   MOVE    WK-ITEM5    TO      POT1-REC (P:WK-ITEM5-LEN)
                                               WK-IMG (1:WK-ITEM5-LEN)
                   COMPUTE P = P + WK-ITEM5-LEN
      *             MOVE    ".jpg,"     TO      POT1-REC (P:5)
      *                                       WK-IMG (WK-ITEM5-LEN + 1:4)
      *             ADD     5           TO      P

                   SEARCH ALL TBL01-AREA
                       AT  END
      *    *** スマホに無いIMGを出力
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                       WHEN TBL01-IMG (TBL01-IDX) = WK-IMG
                           CONTINUE
                   END-SEARCH
           END-IF
           .
       S110-EX.

      *    *** CLOSE
       S900-10.
           
           CLOSE   PIN1-F
                   PIN2-F
                   PIN3-F
                   POT1-F
                   POT2-F
                   POT3-F
                   POT4-F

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
           MOVE    WK-POT2-CNT TO      WK-POT2-CNT-E
           DISPLAY WK-PGM-NAME " POT2 件数 = " WK-POT2-CNT-E
                   " (" WK-POT2-F-NAME ")"
           MOVE    WK-POT3-CNT TO      WK-POT3-CNT-E
           DISPLAY WK-PGM-NAME " POT3 件数 = " WK-POT3-CNT-E
                   " (" WK-POT3-F-NAME ")"
           MOVE    WK-POT4-CNT TO      WK-POT4-CNT-E
           DISPLAY WK-PGM-NAME " POT4 件数 = " WK-POT4-CNT-E
                   " (" WK-POT4-F-NAME ")"

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
