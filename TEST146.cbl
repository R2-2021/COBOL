      *    *** みんなのAV.com 検索 女優データ追加
      *    *** TEST139.PIN2 女優（別名）
      *    *** 
      *    *** 私は叡智を極める修行中の身であるため普段から複数の
      *    *** 無料アダルトサイトで修行を重ねていますので、＜＝他からの流用
      *    *** アクセスしやすいように、htmlを作っています。
      *    *** このプログラムは、このような内容の為、
      *    *** １８禁（１８歳未満使用不可）です。
      *    *** 使用については、参照者のモラルに任せます。
      *    *** 
      *    *** 
      *    *** みんなのAV.com のAV女優リストで、
      *    *** 特定の女優のページ表示、複数女優を登録しても可
      *    *** 右クリックでページのソースを表示し、
      *    *** CTRL+A CTRL+C でファイル TEST146.html を作成
      *    *** または、Pythonで該当ページのhtmlを取得してファイル作成する
      *    *** 作成した、TEST146.POT1 内容を確認して、デビュー年月、
      *    *** ふりがな無しは追加、
      *    *** 女優名不要は削除して、TEST139.PIN2 に追加する
      *    *** 
      *    *** TEST10  (PIN2 1件目にファイル名 minnano-av.XXXX.html 
      *    ***          または、下記のようなアギューメントで指定)
      *    ***   ↓
      *    ***   ↓      TEST10 TEST146.html
      *    ***   ↓        ↓
      *    ***   ↓      TEST146 (追加分、おもに別名分)
      *    ***   ↓        ↓
      *    ***   ↓        ↓
      *    ***   ↓     <---
      *    *** TEST139
      *    ***   ↓
      *    ***   ↓ --->   TEST146
      *    ***   ↓           ↓       TEST103.ＭｉｓｓａｖA.PIN2 にふりがな
      *    ***   ↓        TEST145 A   付かない時、TEST146 で女優情報追加しを再実行する
      *    ***   ↓           ↓
      *    ***   ↓        TEST104 A00000
      *    ***   ↓           ↓
      *    ***   ↓           ↓
      *    ***   ↓           ↓
      *    *** TEST53 065  TEST53 32 02
      *    ***   ↓           ↓
      *    *** TEST54      TEST54
      *    ***                ↓
      *    ***             TEST53 032 05
      *    ***                ↓
      *    ***             TEST54

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST146.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST10.POT1 HTML 解析データ
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** html データ
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03  FILLER          PIC  X(1000).

       FD  POT1-F.
       01  POT1-REC.
           03  FILLER          PIC  X(1000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST146 ".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST10.POT1".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST146.POT1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

      *    *** 女優情報
           03  WK-NAME         PIC  X(100) VALUE SPACE.
           03  WK-ALTERNATENAME
                               PIC  X(100) VALUE SPACE.
           03  WK-URL          PIC  X(100) VALUE SPACE.
           03  WK-IMAGE        PIC  X(100) VALUE SPACE.

           03  WK-ITEM1        PIC  X(500) VALUE SPACE.
           03  WK-ITEM2        PIC  X(500) VALUE SPACE.
           03  WK-ITEM3        PIC  X(500) VALUE SPACE.
           03  WK-ITEM4        PIC  X(500) VALUE SPACE.
           03  WK-ITEM5        PIC  X(500) VALUE SPACE.

           03  WK-CONTEXT-CNT  BINARY-LONG SYNC VALUE ZERO.
           03  WK-BIRTHDATE-CNT
                               BINARY-LONG SYNC VALUE ZERO.
           03  WK-BETUMEI2-CNT BINARY-LONG SYNC VALUE ZERO.
           03  WK-NEN2-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-NAME-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-ALTERNATENAME-LEN 
                               BINARY-LONG SYNC VALUE ZERO.
           03  WK-URL-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-IMAGE-LEN    BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.

           03  WK-NAME2-CNT    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ALTERNATENAME2-CNT 
                               BINARY-LONG SYNC VALUE ZERO.
           03  WK-URL2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-IMAGE2-CNT   BINARY-LONG SYNC VALUE ZERO.
           03  WK-DEBUT2-CNT   BINARY-LONG SYNC VALUE ZERO.

           03  WK-Y            PIC  X(001) VALUE SPACE.
           03  WK-M            PIC  X(001) VALUE SPACE.
           03  WK-DEBUT.
             05  WK-DEBUT-YYYY PIC  X(004) VALUE SPACE.
      *    *** 年
             05                PIC  X(003) VALUE X"E5B9B4".
             05  WK-DEBUT-MM   PIC  X(002) VALUE SPACE.
      *    *** 月デビュー
             05                PIC  X(015) VALUE
                 X"E69C88E38387E38393E383A5E383BC".
      *    *** 今日のピックアップ作品
           03  WK-PICUP.
             05                PIC  X(016) VALUE
                 X"E4BB8AE697A5E381AEE38394E38383E3"
             05                PIC  X(017) VALUE
                 X"82AFE382A2E38383E38397E4BD9CE59381".
           03  WK-BETUMEI-CNT  BINARY-LONG SYNC VALUE ZERO.
           03  WK-BETUMEI-TBL  OCCURS 20.
             05  WK-BETUMEI    PIC  X(100) VALUE SPACE.
             05  WK-BETUMEI-LEN BINARY-LONG SYNC VALUE ZERO.
             05  WK-ALTMEI     PIC  X(100) VALUE SPACE.
             05  WK-ALTMEI-LEN BINARY-LONG SYNC VALUE ZERO.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.
           03  P1              BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-CONTEXT      PIC  X(001) VALUE "N".
           03  SW-SHUTUEN      PIC  X(001) VALUE "N".
           03  SW-BETUMEI      PIC  X(001) VALUE "N".
           03  SW-DEBUT        PIC  X(001) VALUE "N".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

      *    *** 今日のピックアップ作品
                   IF      PIN1-REC (1:33) = WK-PICUP

      *    *** WRITE POT1
                           PERFORM S110-10     THRU    S110-EX

                           PERFORM VARYING I FROM 1 BY 1
                                   UNTIL I > WK-BETUMEI-CNT
                                   MOVE    WK-BETUMEI (I) TO   WK-NAME
                                   MOVE    WK-BETUMEI-LEN (I) TO 
                                           WK-NAME-LEN
                                   MOVE    WK-ALTMEI (I) TO
                                           WK-ALTERNATENAME
                                   MOVE    WK-ALTMEI-LEN (I) TO
                                           WK-ALTERNATENAME-LEN
      *    *** WRITE POT1
                                   PERFORM S110-10     THRU    S110-EX
                           END-PERFORM
      *    *** 項目　クリアー
                           PERFORM S130-10     THRU    S130-EX
                   END-IF

      *    *** PIN1 CHECK
                   PERFORM S100-10     THRU    S100-EX

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX

           END-PERFORM

      *    *** CLOSE
           PERFORM S900-10     THRU    S900-EX
           .
       M100-EX.
           STOP    RUN.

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
               AT  END
                  MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT  AT  END
                   ADD     1          TO      WK-PIN1-CNT
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** PIN1 CHECK
       S100-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5

           MOVE    ZERO        TO      WK-NAME2-CNT
                                       WK-ALTERNATENAME2-CNT
                                       WK-URL2-CNT
                                       WK-IMAGE2-CNT
                                       WK-DEBUT2-CNT
                                       WK-NEN2-CNT
                                       WK-BETUMEI2-CNT

                                       WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN

                                       WK-CONTEXT-CNT
                                       WK-BIRTHDATE-CNT

           INSPECT PIN1-REC TALLYING
                   WK-CONTEXT-CNT FOR ALL '"@context":'

           IF      WK-CONTEXT-CNT NOT = ZERO
                   MOVE    "Y"         TO      SW-CONTEXT
           END-IF

           INSPECT PIN1-REC TALLYING
                   WK-BIRTHDATE-CNT FOR ALL '"birthDate":'

           IF      WK-BIRTHDATE-CNT NOT = ZERO
                   MOVE    "N"         TO      SW-CONTEXT
           END-IF

           INSPECT PIN1-REC TALLYING
                   WK-NAME2-CNT FOR ALL '"name":'

           INSPECT PIN1-REC TALLYING
                   WK-ALTERNATENAME2-CNT FOR ALL '"alternateName":'

           INSPECT PIN1-REC TALLYING
                   WK-URL2-CNT FOR ALL '"url":'

           INSPECT PIN1-REC TALLYING
                   WK-IMAGE2-CNT FOR ALL '"image":'

      *    *** デビュー
           INSPECT PIN1-REC TALLYING
                   WK-DEBUT2-CNT FOR ALL X'E38387E38393E383A5E383BC'

           IF      WK-DEBUT2-CNT NOT = ZERO

      *    *** 年
                   INSPECT PIN1-REC TALLYING
                           WK-NEN2-CNT FOR ALL X'E5B9B4'
           END-IF

      *    *** AV出演期間
           IF      PIN1-REC (1:14) = X"4156E587BAE6BC94E69C9FE99693"
                   MOVE    "Y"         TO      SW-SHUTUEN
           END-IF

      *    *** 別名
           IF      PIN1-REC (1:6) =    X"E588A5E5908D"
               AND WK-PIN1-LEN =       6
                   MOVE    "Y"         TO      SW-BETUMEI
           END-IF

      *    *** デビュー作品
           IF      PIN1-REC (1:18) =
                   X"E38387E38393E383A5E383BCE4BD9CE59381"
                   MOVE    "Y"         TO      SW-DEBUT
           END-IF



           EVALUATE TRUE

               WHEN SW-CONTEXT = "Y"

                   EVALUATE TRUE
                       WHEN WK-NAME2-CNT NOT = ZERO
                           UNSTRING PIN1-REC
                               DELIMITED BY '"'
                               INTO
                               WK-ITEM1 COUNT WK-ITEM1-LEN
                               WK-ITEM2 COUNT WK-ITEM2-LEN
                               WK-ITEM3 COUNT WK-ITEM3-LEN
                               WK-ITEM4 COUNT WK-ITEM4-LEN
                               WK-ITEM5 COUNT WK-ITEM5-LEN
                           MOVE    WK-ITEM4    TO      WK-NAME
                           MOVE    WK-ITEM4-LEN TO     WK-NAME-LEN

                       WHEN WK-ALTERNATENAME2-CNT NOT = ZERO
                           UNSTRING PIN1-REC
                               DELIMITED BY '"'
                               INTO
                               WK-ITEM1 COUNT WK-ITEM1-LEN
                               WK-ITEM2 COUNT WK-ITEM2-LEN
                               WK-ITEM3 COUNT WK-ITEM3-LEN
                               WK-ITEM4 COUNT WK-ITEM4-LEN
                               WK-ITEM5 COUNT WK-ITEM5-LEN
                           MOVE    WK-ITEM4    TO      WK-ALTERNATENAME
                           MOVE    WK-ITEM4-LEN TO  WK-ALTERNATENAME-LEN

                       WHEN WK-URL2-CNT NOT = ZERO
                           UNSTRING PIN1-REC
                               DELIMITED BY '"'
                               INTO
                               WK-ITEM1 COUNT WK-ITEM1-LEN
                               WK-ITEM2 COUNT WK-ITEM2-LEN
                               WK-ITEM3 COUNT WK-ITEM3-LEN
                               WK-ITEM4 COUNT WK-ITEM4-LEN
                               WK-ITEM5 COUNT WK-ITEM5-LEN
                           MOVE    WK-ITEM4    TO      WK-URL
                           MOVE    WK-ITEM4-LEN TO     WK-URL-LEN

                       WHEN WK-IMAGE2-CNT NOT = ZERO
                           UNSTRING PIN1-REC
                               DELIMITED BY '"'
                               INTO
                               WK-ITEM1 COUNT WK-ITEM1-LEN
                               WK-ITEM2 COUNT WK-ITEM2-LEN
                               WK-ITEM3 COUNT WK-ITEM3-LEN
                               WK-ITEM4 COUNT WK-ITEM4-LEN
                               WK-ITEM5 COUNT WK-ITEM5-LEN
                           MOVE    WK-ITEM4    TO      WK-IMAGE
                           MOVE    WK-ITEM4-LEN TO     WK-IMAGE-LEN

                   END-EVALUATE

      *    *** デビュー作品
               WHEN SW-DEBUT = "Y"

                   EVALUATE TRUE
      *    *** デビュー作品
                       WHEN PIN1-REC (1:18) =
                            X"E38387E38393E383A5E383BCE4BD9CE59381"
                           CONTINUE

                       WHEN PIN1-REC (1:7) = "</span>"
                           CONTINUE

                       WHEN PIN1-REC (1:3) = "<p>"
                           CONTINUE

                       WHEN OTHER
                           MOVE    "N"         TO      SW-DEBUT
      *    *** 年、月編集
                           IF      WK-DEBUT-YYYY =     SPACE
                                   PERFORM S120-10     THRU    S120-EX
                           END-IF
                   END-EVALUATE

      *    *** デビュー年有り
               WHEN WK-DEBUT2-CNT NOT = ZERO
                AND WK-NEN2-CNT NOT = ZERO
                   IF      WK-DEBUT-YYYY =     SPACE
      *    *** 年、月編集
                           PERFORM S120-10     THRU    S120-EX
                   END-IF

      *    *** AV出演期間
               WHEN SW-SHUTUEN = "Y"

                   EVALUATE TRUE
      *    *** AV出演期間
                       WHEN PIN1-REC (1:14) =
                            X"4156E587BAE6BC94E69C9FE99693"
                           CONTINUE

                       WHEN PIN1-REC (1:7) = "</span>"
                           CONTINUE

                       WHEN PIN1-REC (1:3) = "<p>"
                           CONTINUE

                       WHEN OTHER
      *    *** 年しか入っていないので、未使用とする
      *                     MOVE    PIN1-REC    TO      WK-DEBUTX
                           MOVE    "N"         TO      SW-SHUTUEN
                   END-EVALUATE

      *    *** 別名
               WHEN SW-BETUMEI = "Y"

                   EVALUATE TRUE
      *    *** 別名
                       WHEN PIN1-REC (1:6) =    X"E588A5E5908D"
                        AND WK-PIN1-LEN =       6
                           CONTINUE
                       WHEN PIN1-REC (1:7) = "</span>"
                           CONTINUE

                       WHEN PIN1-REC (1:3) = "<p>"
                           CONTINUE
      *    *** 生年月日
                       WHEN PIN1-REC (1:12) =
                            X"E7949FE5B9B4E69C88E697A5"
                           CONTINUE
                       WHEN OTHER
                           MOVE    "N"         TO      SW-BETUMEI
                           UNSTRING PIN1-REC
      *    ***  （
                               DELIMITED BY X"20EFBC88" OR " "
                               INTO
                               WK-ITEM1 COUNT WK-ITEM1-LEN
                               WK-ITEM2 COUNT WK-ITEM2-LEN
                               WK-ITEM3 COUNT WK-ITEM3-LEN
                               WK-ITEM4 COUNT WK-ITEM4-LEN
                               WK-ITEM5 COUNT WK-ITEM5-LEN
                           ADD     1           TO      WK-BETUMEI-CNT
                           MOVE    WK-ITEM1    TO
                                   WK-BETUMEI (WK-BETUMEI-CNT)
                           MOVE    WK-ITEM1-LEN TO
                                   WK-BETUMEI-LEN (WK-BETUMEI-CNT)
                           MOVE    WK-ITEM2    TO
                                   WK-ALTMEI (WK-BETUMEI-CNT)
                           MOVE    WK-ITEM2-LEN TO
                                   WK-ALTMEI-LEN (WK-BETUMEI-CNT)

      *                     DISPLAY "BETUMEI-CNT=" WK-BETUMEI-CNT
      *                             " " WK-BETUMEI (WK-BETUMEI-CNT) 
      *                             " " WK-BETUMEI-LEN (WK-BETUMEI-CNT)
                   END-EVALUATE
           END-EVALUATE

           .
       S100-EX.
           EXIT.

      *    *** WRITE POT1
       S110-10.

           MOVE    SPACE       TO      POT1-REC
           MOVE    1           TO      P

           MOVE    WK-NAME-LEN TO      L
           MOVE    WK-NAME (1:L) TO    POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    WK-URL-LEN  TO      L
           MOVE    WK-URL (1:L) TO     POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "?"         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    WK-NAME-LEN TO      L
           MOVE    WK-NAME (1:L) TO    POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    " ,"        TO      POT1-REC (P:2)
           ADD     2           TO      P

           MOVE    WK-IMAGE-LEN TO     L
           MOVE    WK-IMAGE (1:L) TO   POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    " ,"        TO      POT1-REC (P:2)
           ADD     2           TO      P

           IF      WK-DEBUT-YYYY =     SPACE
      *    *** （データなし）
                   MOVE    X"EFBC88E38387E383BCE382BFE381AAE38197EFBC89"
                                       TO      POT1-REC (P:21)
                   ADD     21          TO      P
           ELSE
                   MOVE    WK-DEBUT (1:L) TO   POT1-REC (P:24)
                   ADD     24          TO      P
           END-IF

           MOVE    " ,"        TO      POT1-REC (P:2)
           ADD     2           TO      P

           MOVE    WK-ALTERNATENAME-LEN TO L
           MOVE    WK-ALTERNATENAME (1:L) TO POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           .
       S110-EX.
           EXIT.

      *    *** 年、月編集
       S120-10.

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

      *    *** 年、月
               DELIMITED BY X"E5B9B4" OR X"E69C88"
               INTO
                    WK-ITEM1 COUNT WK-ITEM1-LEN
                    WK-ITEM2 COUNT WK-ITEM2-LEN
                    WK-ITEM3 COUNT WK-ITEM3-LEN
                    WK-ITEM4 COUNT WK-ITEM4-LEN
                    WK-ITEM5 COUNT WK-ITEM5-LEN

           IF      WK-ITEM1 (WK-ITEM1-LEN:1) IS NUMERIC
               IF  WK-ITEM1-LEN >= 4
                   MOVE     WK-ITEM1 (WK-ITEM1-LEN - 3:4) TO 
                            WK-DEBUT-YYYY
               ELSE
                   CONTINUE
               END-IF
           ELSE
               IF       WK-ITEM1-LEN >=     12
                   COMPUTE P = WK-ITEM1-LEN - 11
                   MOVE    ZERO        TO      P1
                   PERFORM VARYING J FROM P BY 3
                           UNTIL J > WK-ITEM1-LEN
                           EVALUATE TRUE
      *    *** ０
                               WHEN WK-ITEM1 (J:3)= X"EFBC90"
                                   MOVE     "0"        TO      WK-Y
      *    *** １
                               WHEN WK-ITEM1 (J:3)= X"EFBC91"
                                   MOVE     "1"        TO      WK-Y
      *    *** ２
                               WHEN WK-ITEM1 (J:3)= X"EFBC92"
                                   MOVE     "2"        TO      WK-Y
      *    *** ３
                               WHEN WK-ITEM1 (J:3)= X"EFBC93"
                                   MOVE     "3"        TO      WK-Y
      *    *** ４
                               WHEN WK-ITEM1 (J:3)= X"EFBC94"
                                   MOVE     "4"        TO      WK-Y
      *    *** ５
                               WHEN WK-ITEM1 (J:3)= X"EFBC95"
                                   MOVE     "5"        TO      WK-Y
      *    *** ６
                               WHEN WK-ITEM1 (J:3)= X"EFBC96"
                                   MOVE     "6"        TO      WK-Y
      *    *** ７
                               WHEN WK-ITEM1 (J:3)= X"EFBC97"
                                   MOVE     "7"        TO      WK-Y
      *    *** ８
                               WHEN WK-ITEM1 (J:3)= X"EFBC98"
                                   MOVE     "8"        TO      WK-Y
      *    *** ９
                               WHEN WK-ITEM1 (J:3)= X"EFBC99"
                                   MOVE     "9"        TO      WK-Y
                           END-EVALUATE
                           ADD     1           TO      P1
                           MOVE    WK-Y        TO 
                                   WK-DEBUT-YYYY (P1:1)
                   END-PERFORM
               ELSE
                   CONTINUE
               END-IF
           END-IF

           IF      WK-ITEM2 (WK-ITEM2-LEN:1) IS NUMERIC
               IF  WK-ITEM2-LEN = 1 OR 2
                   IF       WK-ITEM2-LEN = 1
                       MOVE    "0"     TO      WK-DEBUT-MM (1:1)
                       MOVE    WK-ITEM2 (1:1) TO WK-DEBUT-MM (2:1)
                   ELSE
                       MOVE    WK-ITEM2       TO      WK-DEBUT-MM
                   END-IF
               ELSE
                   CONTINUE
               END-IF
           ELSE
               IF      WK-ITEM2-LEN =     3 OR 6
                   IF      WK-ITEM2-LEN =     3
                           COMPUTE P = WK-ITEM2-LEN - 2
                           MOVE    ZERO       TO 
                                   WK-DEBUT-MM (1:1)
                           MOVE    1          TO      P1
                   ELSE
                           COMPUTE P = WK-ITEM2-LEN - 5
                           MOVE    ZERO        TO     P1
                   END-IF
                   PERFORM VARYING J FROM P BY 3
                           UNTIL J > WK-ITEM2-LEN
                           EVALUATE TRUE
      *    *** ０
                               WHEN WK-ITEM2 (J:3)= X"EFBC90"
                                   MOVE     "0"        TO      WK-M
      *    *** １
                               WHEN WK-ITEM2 (J:3)= X"EFBC91"
                                   MOVE     "1"        TO      WK-M
      *    *** ２
                               WHEN WK-ITEM2 (J:3)= X"EFBC92"
                                   MOVE     "2"        TO      WK-M
      *    *** ３
                               WHEN WK-ITEM2 (J:3)= X"EFBC93"
                                   MOVE     "3"        TO      WK-M
      *    *** ４
                               WHEN WK-ITEM2 (J:3)= X"EFBC94"
                                   MOVE     "4"        TO      WK-M
      *    *** ５
                               WHEN WK-ITEM2 (J:3)= X"EFBC95"
                                   MOVE     "5"        TO      WK-M
      *    *** ６
                               WHEN WK-ITEM2 (J:3)= X"EFBC96"
                                   MOVE     "6"        TO      WK-M
      *    *** ７
                               WHEN WK-ITEM2 (J:3)= X"EFBC97"
                                   MOVE     "7"        TO      WK-M
      *    *** ８
                               WHEN WK-ITEM2 (J:3)= X"EFBC98"
                                   MOVE     "8"        TO      WK-M
      *    *** ９
                               WHEN WK-ITEM2 (J:3)= X"EFBC99"
                                   MOVE     "9"        TO      WK-M
                           END-EVALUATE
                           ADD     1           TO      P1
                           MOVE    WK-M        TO 
                                   WK-DEBUT-MM (P1:1)
                   END-PERFORM
               ELSE
                   CONTINUE
               END-IF
           END-IF
           .
       S120-EX.
           EXIT.

      *    ***　項目クリアー
       S130-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5

                                       WK-NAME
                                       WK-ALTERNATENAME
                                       WK-URL
                                       WK-IMAGE

                                       WK-DEBUT-YYYY
                                       WK-DEBUT-MM

           MOVE    ZERO        TO      WK-NAME-LEN
                                       WK-ALTERNATENAME-LEN
                                       WK-URL-LEN
                                       WK-IMAGE-LEN
                                       
                                       WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN

                                       WK-NAME2-CNT
                                       WK-ALTERNATENAME2-CNT
                                       WK-URL2-CNT
                                       WK-IMAGE2-CNT
                                       WK-DEBUT2-CNT

                                       WK-CONTEXT-CNT
                                       WK-BIRTHDATE-CNT
                                       WK-BETUMEI2-CNT
                                       WK-NEN2-CNT

           MOVE    "N"         TO      SW-CONTEXT
                                       SW-SHUTUEN
                                       SW-BETUMEI
                                       SW-DEBUT

           MOVE    ZERO        TO      WK-BETUMEI-CNT
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > 20
                   MOVE    SPACE       TO      WK-BETUMEI (I)
                                               WK-ALTMEI  (I) 
                   MOVE    ZERO         TO     WK-BETUMEI-LEN (I)
                                               WK-ALTMEI-LEN (I)
           END-PERFORM
           .
       S130-EX.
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
