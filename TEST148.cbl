      *    *** TEST148 用 PIN3 追加 データ作成
      *    *** 不要なスペースカットして項目取り出し
      *    *** 
      *    *** 私は叡智を極める修行中の身であるため普段から複数の
      *    *** 無料アダルトサイトで修行を重ねていますので、＜＝他からの流用
      *    *** アクセスしやすいように、htmlを作っています。
      *    *** このプログラムは、このような内容の為、
      *    *** １８禁（１８歳未満使用不可）です。
      *    *** 使用については、参照者のモラルに任せます。
      *    *** 
      *    *** TEST145 作成したhtmlの見出しで、あいうえお順でブレイク
      *    *** していない、TEST149.PIN3 のデータ、女優名を作成する
      *    *** TEST139_ALL.POT1 にひらがながあればセットする、
      *    *** 通常ひらがなは手動で入力し、TEST149.PIN3 に追加する
      *    *** 
      *    *** 
      *    *** TEST10  (PIN2 1件目にファイル名 minnano-av.XXXX.html 
      *    ***          または、下記のようなアギューメントで指定)
      *    ***   ↓
      *    ***   ↓      TEST10 minnano-av.XXXX.html
      *    ***   ↓        ↓
      *    ***   ↓      TEST146 (追加分、おもに別名分)
      *    ***   ↓        ↓
      *    ***   ↓        ↓
      *    ***   ↓     <---
      *    *** TEST139 --> TEST148
      *    ***   ↓           ↓
      *    ***   ↓ --->   TEST149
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
      *    ***             TEST53 32 05
      *    ***                ↓
      *    ***             TEST54
      *    ***
      *    *** A:女優、G:ジャンル、K;検索、L:レーベル、M:メーカー、
      *    *** S:シリーズ、T:ｔａｇ、Y:ページ無し
      *    ***
      *    *** TEST149 A
      *    ***   ↓
      *    *** TEST104 A00000
      *    ***   ↓
      *    *** TEST53 032 02
      *    ***   ↓
      *    *** TEST54
      *    ***   ↓
      *    *** TEST53 032 05
      *    ***   ↓
      *    *** TEST54

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST148.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** 
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(10000).

       FD  PIN2-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03                  PIC  X(10000).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03                  PIC  X(10000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST148 ".

      *    *** TEST139.POT1 は毎回処理の度に変更になるので、
      *    *** 「ＡＬＬ」の時だけCOPYしてある
      *    *** TEST139.POT1 => TEST139_ALL.POT1
           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST139_ALL.POT1".
           03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST148.PIN2".

           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST148.POT1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN2-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-ITEM1        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM2        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM3        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM4        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM5        PIC  X(1000) VALUE SPACE.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.

           03  WK-POT1-REC     PIC  X(1000) VALUE SPACE.


           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

           COPY    CPDECODE05  REPLACING ==:##:== BY ==WDE05==.

       01  PIC-XX.
           05                  PIC X VALUE LOW-VALUE.
           05  PIC-X           PIC X VALUE LOW-VALUE.
       01  PIC-Halfword        REDEFINES PIC-XX PIC 9(4) COMP-X.

       01  SW-AREA..
           05  SW-SEARCH       PIC  X(001) VALUE "N".
           05  SW-SET          PIC  X(001) VALUE "N".
           05  SW-END          PIC  X(001) VALUE "N".

       01  INDEX-AREA,
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I-MAX           BINARY-LONG SYNC VALUE ZERO.
           03  I1              BINARY-LONG SYNC VALUE ZERO.
           03  I1-MAX          BINARY-LONG SYNC VALUE ZERO.
           03  I2              BINARY-LONG SYNC VALUE ZERO.
           03  I3              BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  J-MAX           BINARY-LONG SYNC VALUE ZERO.
           03  J2              BINARY-LONG SYNC VALUE ZERO.
           03  J3              BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.

       01  TABLE-AREA,
           03  TBL01-AREA      OCCURS 10000
                               ASCENDING KEY TBL01-NAME
                               INDEXED BY TBL01-IDX.
             05  TBL01-NAME    PIC  X(100) VALUE HIGH-VALUE.
             05  TBL01-HIRA    PIC  X(100) VALUE SPACE.
             05  TBL01-NAME-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-HIRA-LEN BINARY-LONG SYNC VALUE ZERO.


       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
                      OR SW-END = "Y"
                   IF      PIN1-REC (1:1) = "%"
      *    *** ジャパリ
                        OR PIN1-REC (1:12) = X"E382B8E383A3E38391E383AA"
      *    *** ジャパリ
                           IF      PIN1-REC (1:12) =
                                   X"E382B8E383A3E38391E383AA"
      *    *** 年
                               AND PIN1-REC (17:3) = X"E5B9B4"
                                   MOVE    "Y"         TO      SW-END

                           ELSE
                                   CONTINUE
                           END-IF
                   ELSE

      *    *** TBL01 SET
                           PERFORM S022-10     THRU    S022-EX
                   END-IF

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

           SORT    TBL01-AREA
                   ASCENDING KEY TBL01-NAME

      *    *** READ PIN2
           PERFORM S030-10     THRU    S030-EX

           PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE

      *    *** TEST149.PIN3 再作成
                   PERFORM S100-10     THRU    S100-EX

      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX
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
                               PIN2-F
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

      *    *** TBL01 SET
       S022-10.

           UNSTRING PIN1-REC
               DELIMITED BY ","
               INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN
           END-UNSTRING
           ADD     1           TO      I 
           IF      I           >       10000 
                   DISPLAY WK-PGM-NAME " TBL01 OVER"
                   STOP    RUN
           END-IF

           MOVE WK-ITEM1     TO TBL01-NAME (I)
           MOVE WK-ITEM1-LEN TO TBL01-NAME-LEN (I)
           MOVE WK-ITEM5     TO TBL01-HIRA (I)
           MOVE WK-ITEM5-LEN TO TBL01-HIRA-LEN (I)
           .
       S022-EX.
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

       S100-10.

           MOVE    ZERO        TO      P
           MOVE    SPACE       TO      WK-POT1-REC
           IF      PIN2-REC (WK-PIN2-LEN - 2:3) = ", ,"
                   WRITE   POT1-REC    FROM    PIN2-REC
                   ADD     1           TO      WK-POT1-CNT
           ELSE
               PERFORM VARYING I2 FROM 1 BY 1
                   UNTIL I2 > WK-PIN2-LEN
                   IF      PIN2-REC (I2:1) = SPACE
                           IF      WK-POT1-REC (1:1) NOT = SPACE
      *    *** ひらがなセット
                               PERFORM S110-10     THRU    S110-EX
                               WRITE   POT1-REC    FROM    WK-POT1-REC
                               ADD     1           TO      WK-POT1-CNT
                               MOVE    SPACE       TO      WK-POT1-REC
                               MOVE    ZERO        TO      P
                           END-IF

                           PERFORM VARYING I3 FROM I2 BY 1
                                   UNTIL PIN2-REC (I3:1) NOT = SPACE
                                   CONTINUE
                           END-PERFORM
                           ADD     1           TO     P
                           MOVE    PIN2-REC (I3:1) TO  WK-POT1-REC (P:1)
                           MOVE    I3          TO     I2
                   ELSE
                           ADD     1           TO     P
                           MOVE    PIN2-REC (I2:1) TO  WK-POT1-REC (P:1)
                   END-IF
      *             DISPLAY WK-PIN2-CNT " " WK-PIN2-LEN
      *                     " I2=" I2 " I3=" I3 " P= P"
               END-PERFORM
           END-IF

           IF      WK-POT1-REC (1:1) NOT = SPACE
      *    *** ひらがなセット
                   PERFORM S110-10     THRU    S110-EX
                   WRITE   POT1-REC    FROM    WK-POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF
           .
       S100-EX.
           EXIT.

      *    *** ひらがなセット
       S110-10.

           SEARCH ALL TBL01-AREA
               AT  END
                   ADD     1           TO      P
                   MOVE    ", ,"       TO      WK-POT1-REC (P:3)

               WHEN TBL01-NAME(TBL01-IDX) = WK-POT1-REC
                   ADD     1           TO      P
                   MOVE    ","         TO      WK-POT1-REC (P:1)
                   ADD     1           TO      P
                   MOVE    TBL01-HIRA (TBL01-IDX) TO 
                           WK-POT1-REC (P:TBL01-HIRA-LEN (TBL01-IDX))
                   ADD     TBL01-HIRA-LEN (TBL01-IDX) TO P
                   MOVE    ","         TO      WK-POT1-REC (P:1)
           END-SEARCH
           .
       S110-EX.
           EXIT.

      *    *** CLOSE
       S900-10.
           
           CLOSE   PIN1-F
                   PIN2-F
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
           MOVE    WK-POT1-CNT TO      WK-POT1-CNT-E
           DISPLAY WK-PGM-NAME " POT1 件数 = " WK-POT1-CNT-E
                   " (" WK-POT1-F-NAME ")"

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
