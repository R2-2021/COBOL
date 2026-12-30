      *    *** MissAV 無修正のみ抽出のTEST103.ＭｉｓｓａｖA.PIN2 作成
      *    *** 
      *    *** 私は叡智を極める修行中の身であるため普段から複数の
      *    *** 無料アダルトサイトで修行を重ねていますので、＜＝他からの流用
      *    *** アクセスしやすいように、htmlを作っています。
      *    *** このプログラムは、このような内容の為、
      *    *** １８禁（１８歳未満使用不可）です。
      *    *** 使用については、参照者のモラルに任せます。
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
       PROGRAM-ID.             TEST149.

       ENVIRONMENT             DIVISION.
       Configuration section.
       repository.
           function all intrinsic.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST54.PIN2
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** 女優データ
       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** ふりがな追加データ
       SELECT PIN3-F           ASSIGN   WK-PIN3-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(1000).

       FD  PIN2-F
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03                  PIC  X(1000).

       FD  PIN3-F
           RECORD VARYING DEPENDING ON WK-PIN3-LEN.
       01  PIN3-REC.
           03                  PIC  X(100).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03                  PIC  X(1000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST149".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST54.PIN2".

      *    *** TEST139.POT1 は毎回処理の度に変更になるので、
      *    *** 「ＡＬＬ」の時だけCOPYしてある
      *    *** TEST139.POT1 => TEST139_ALL.POT1
           03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST139_ALL.POT1".
           03  WK-PIN3-F-NAME  PIC  X(032) VALUE "TEST149.PIN3".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE 
               "TEST103.ＭｉｓｓａｖA.PIN2".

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

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN3-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-ITEM11       PIC  X(200) VALUE SPACE.
           03  WK-ITEM12       PIC  X(200) VALUE SPACE.

           03  WK-ITEM21       PIC  X(200) VALUE SPACE.
           03  WK-ITEM22       PIC  X(200) VALUE SPACE.
           03  WK-ITEM23       PIC  X(200) VALUE SPACE.
           03  WK-ITEM24       PIC  X(200) VALUE SPACE.
           03  WK-ITEM25       PIC  X(200) VALUE SPACE.

           03  WK-ITEM31       PIC  X(200) VALUE SPACE.
           03  WK-ITEM32       PIC  X(200) VALUE SPACE.

           03  WK-ITEM11-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM12-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM21-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM22-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM23-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM24-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM25-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM31-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM31-LEN-MAX BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM32-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-OKEY         PIC  X(100) VALUE LOW-VALUE.
           03  WK-NKEY         PIC  X(100) VALUE LOW-VALUE.

           03  WK-HEX.
             05  FILLER        PIC  X(001) VALUE LOW-VALUE.
             05  WK-HEX2.
               07              PIC  X(001) VALUE LOW-VALUE.
               07  WK-HEX3     PIC  X(002) VALUE LOW-VALUE.
           03  WK-HEX-SU       REDEFINES WK-HEX
                               PIC  9(009) COMP-X.

           03  WK-NAME-TBL     OCCURS 10.
             05  WK-NAME-TBL-U PIC  X(100) VALUE SPACE.
      *       05  WK-NAME-TBL-U-DELI BINARY-LONG SYNC VALUE ZERO.
             05  WK-NAME-TBL-U-DELI PIC S9(009) VALUE ZERO.
             05  WK-NAME-TBL-U-LEN  BINARY-LONG SYNC VALUE ZERO.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I-MAX           BINARY-LONG SYNC VALUE ZERO.
           03  I2              BINARY-LONG SYNC VALUE ZERO.
           03  I3              BINARY-LONG SYNC VALUE ZERO.
           03  I4              BINARY-LONG SYNC VALUE ZERO.
           03  I4-MAX          BINARY-LONG SYNC VALUE ZERO.
           03  I5              BINARY-LONG SYNC VALUE ZERO.
           03  I5-MAX          BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.

       01  TBL-AREA1.
           03  TBL01-AREA      OCCURS 20000
                               ASCENDING KEY TBL01-HIRAGANA
                               ASCENDING KEY TBL01-NAME
                               INDEXED BY TBL01-IDX.
             05  TBL01-NAME    PIC  X(100) VALUE HIGH-VALUE.
             05  TBL01-NAME-LEN
                               BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-HIRAGANA PIC X(100) VALUE HIGH-VALUE.
             05  TBL01-HIRAGANA-LEN
                               BINARY-LONG SYNC VALUE ZERO.

       01  TBL-AREA2.
           03  TBL02-AREA      OCCURS 100
                               ASCENDING KEY TBL02-NAME
                               INDEXED BY TBL02-IDX.
             05  TBL02-NAME    PIC  X(100) VALUE HIGH-VALUE.
             05  TBL02-NAME-LEN
                               BINARY-LONG SYNC VALUE ZERO.
             05  TBL02-HIRAGANA PIC X(100) VALUE HIGH-VALUE.
             05  TBL02-HIRAGANA-LEN
                               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-SET          PIC  X(001) VALUE "N".
           03  SW-END          PIC  X(001) VALUE "N".
           03  SW-PIN2         PIC  X(001) VALUE "N".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

           MOVE    "Y"         TO      SW-PIN2
      *    *** READ PIN2
           PERFORM S030-10     THRU    S030-EX

           PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE
                      OR SW-END = "Y"
                   IF      PIN2-REC (1:1) = "%"
      *    *** ジャパリ
                        OR PIN2-REC (1:12) = X"E382B8E383A3E38391E383AA"
      *    *** ジャパリ
                           IF      PIN2-REC (1:12) =
                                   X"E382B8E383A3E38391E383AA"
      *    *** 年
                               AND PIN2-REC (17:3) = X"E5B9B4"
                                   MOVE    "Y"         TO      SW-END

                           ELSE
                                   CONTINUE
                           END-IF
                   ELSE

      *    *** WK-ITEM21 OR WK-ITEM22 分解
                           PERFORM S022-10     THRU    S022-EX
      *    *** TBL01 SET
                           PERFORM S034-10     THRU    S034-EX
                   END-IF

      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX
           END-PERFORM

      *    *** READ PIN3
           PERFORM S040-10     THRU    S040-EX

           PERFORM UNTIL WK-PIN3-EOF = HIGH-VALUE
      *    *** TBL02 SET
                   PERFORM S042-10     THRU    S042-EX

      *    *** READ PIN3
                   PERFORM S040-10     THRU    S040-EX
           END-PERFORM

           SORT    TBL01-AREA
                   ASCENDING KEY TBL01-NAME

           SORT    TBL02-AREA
                   ASCENDING KEY TBL02-NAME

           MOVE    "N"         TO      SW-PIN2
      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
                   IF      WK-ITEM12 (1:27) =
                           "https://www.minnano-av.com/"
                        OR WK-ITEM12 (1:20) = "https://fourhoi.com/"

      *    *** WK-ITEM21 OR WK-ITEM22 分解
                           PERFORM S022-10     THRU    S022-EX
      *    *** TBL01 SET
                           PERFORM S024-10     THRU    S024-EX
                   END-IF

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

           SORT    TBL01-AREA
                   ASCENDING KEY TBL01-HIRAGANA
                   ASCENDING KEY TBL01-NAME

           MOVE    TBL01-NAME (1) TO   WK-NKEY
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL   I > I-MAX
                   MOVE    TBL01-NAME (I) TO   WK-NKEY
                   IF      WK-OKEY     NOT =   WK-NKEY

      *    *** WRITE POT1 1
                           PERFORM S110-10     THRU    S110-EX
                   END-IF
                   MOVE    WK-NKEY     TO      WK-OKEY
           END-PERFORM

      *    *** WRITE POT1 2
           PERFORM S120-10     THRU    S120-EX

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

           OPEN    INPUT       PIN1-F
                               PIN2-F
                               PIN3-F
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
                   ADD     1           TO      WK-PIN1-CNT
                   MOVE    ",,,"       TO   PIN1-REC (WK-PIN1-LEN + 1:3)

                   MOVE    SPACE       TO      WK-ITEM11
                                               WK-ITEM12
                   MOVE    ZERO        TO      WK-ITEM11-LEN
                                               WK-ITEM12-LEN
                   UNSTRING PIN1-REC
                           DELIMITED BY ","
                           INTO
                           WK-ITEM11      COUNT WK-ITEM11-LEN
                           WK-ITEM12      COUNT WK-ITEM12-LEN
      *    *** 別人混入（分離中）:名前 シフトする
                   IF      WK-ITEM11 (1:27) =
               X"E588A5E4BABAE6B7B7E585A5EFBC88E58886E99BA2E4B8ADEFBC89"
                       MOVE    WK-ITEM11 (28:WK-ITEM11-LEN - 27) TO
                               WK-ITEM11 ( 1:WK-ITEM11-LEN - 27)
                   END-IF
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** WK-ITEM11 OR WK-ITEM21 分解
       S022-10.

           PERFORM VARYING I5 FROM 1 BY 1
                   UNTIL I5 > 10
                   MOVE    SPACE       TO      WK-NAME-TBL-U (I5)
                   MOVE    ZERO        TO      WK-NAME-TBL-U-DELI (I5)
                                               WK-NAME-TBL-U-LEN  (I5)
           END-PERFORM

           IF      SW-PIN2     =       "Y"
               UNSTRING WK-ITEM21 (1:WK-ITEM21-LEN)
                   DELIMITED BY "(" OR ")" OR SPACE
      *    *** 年】
                       OR X"E5B9B4E38091"
      *    *** 年）
                       OR X"E5B9B4EFBC89"
      *    *** 【
                       OR X"E38090"
      *    *** 】
                       OR X"E38091"
      *    *** （
                       OR X"EFBC88"
      *    *** ）
                       OR X"EFBC89"
      *    *** 、
                       OR X"E38081"
      *    *** ＿
                       OR X"EFBCBF"

                   INTO
                   WK-NAME-TBL-U (01) DELIMITER WK-NAME-TBL-U-DELI (01)
                                      COUNT     WK-NAME-TBL-U-LEN  (01)
                   WK-NAME-TBL-U (02) DELIMITER WK-NAME-TBL-U-DELI (02)
                                      COUNT     WK-NAME-TBL-U-LEN  (02)
                   WK-NAME-TBL-U (03) DELIMITER WK-NAME-TBL-U-DELI (03)
                                      COUNT     WK-NAME-TBL-U-LEN  (03)
                   WK-NAME-TBL-U (04) DELIMITER WK-NAME-TBL-U-DELI (04)
                                      COUNT     WK-NAME-TBL-U-LEN  (04)
                   WK-NAME-TBL-U (05) DELIMITER WK-NAME-TBL-U-DELI (05)
                                      COUNT     WK-NAME-TBL-U-LEN  (05)
                   WK-NAME-TBL-U (06) DELIMITER WK-NAME-TBL-U-DELI (06)
                                      COUNT     WK-NAME-TBL-U-LEN  (06)
                   WK-NAME-TBL-U (07) DELIMITER WK-NAME-TBL-U-DELI (07)
                                      COUNT     WK-NAME-TBL-U-LEN  (07)
                   WK-NAME-TBL-U (08) DELIMITER WK-NAME-TBL-U-DELI (08)
                                      COUNT     WK-NAME-TBL-U-LEN  (08)
                   WK-NAME-TBL-U (09) DELIMITER WK-NAME-TBL-U-DELI (09)
                                      COUNT     WK-NAME-TBL-U-LEN  (09)
                   WK-NAME-TBL-U (10) DELIMITER WK-NAME-TBL-U-DELI (10)
                                      COUNT     WK-NAME-TBL-U-LEN  (10)
               END-UNSTRING
           ELSE
               UNSTRING WK-ITEM11 (1:WK-ITEM11-LEN)
                   DELIMITED BY "(" OR ")" OR SPACE
      *    *** 年】
                       OR X"E5B9B4E38091"
      *    *** 年）
                       OR X"E5B9B4EFBC89"
      *    *** 【
                       OR X"E38090"
      *    *** 】
                       OR X"E38091"
      *    *** （
                       OR X"EFBC88"
      *    *** ）
                       OR X"EFBC89"
      *    *** 、
                       OR X"E38081"
      *    *** ＿
                       OR X"EFBCBF"

                   INTO
                   WK-NAME-TBL-U (01) DELIMITER WK-NAME-TBL-U-DELI (01)
                                      COUNT     WK-NAME-TBL-U-LEN  (01)
                   WK-NAME-TBL-U (02) DELIMITER WK-NAME-TBL-U-DELI (02)
                                      COUNT     WK-NAME-TBL-U-LEN  (02)
                   WK-NAME-TBL-U (03) DELIMITER WK-NAME-TBL-U-DELI (03)
                                      COUNT     WK-NAME-TBL-U-LEN  (03)
                   WK-NAME-TBL-U (04) DELIMITER WK-NAME-TBL-U-DELI (04)
                                      COUNT     WK-NAME-TBL-U-LEN  (04)
                   WK-NAME-TBL-U (05) DELIMITER WK-NAME-TBL-U-DELI (05)
                                      COUNT     WK-NAME-TBL-U-LEN  (05)
                   WK-NAME-TBL-U (06) DELIMITER WK-NAME-TBL-U-DELI (06)
                                      COUNT     WK-NAME-TBL-U-LEN  (06)
                   WK-NAME-TBL-U (07) DELIMITER WK-NAME-TBL-U-DELI (07)
                                      COUNT     WK-NAME-TBL-U-LEN  (07)
                   WK-NAME-TBL-U (08) DELIMITER WK-NAME-TBL-U-DELI (08)
                                      COUNT     WK-NAME-TBL-U-LEN  (08)
                   WK-NAME-TBL-U (09) DELIMITER WK-NAME-TBL-U-DELI (09)
                                      COUNT     WK-NAME-TBL-U-LEN  (09)
                   WK-NAME-TBL-U (10) DELIMITER WK-NAME-TBL-U-DELI (10)
                                      COUNT     WK-NAME-TBL-U-LEN  (10)
               END-UNSTRING
           END-IF

           MOVE    ZERO        TO      I5-MAX
           PERFORM VARYING I5 FROM 1 BY 1
                   UNTIL I5 > 10
                      OR WK-NAME-TBL-U (I5) = SPACE
               ADD     1           TO      I5-MAX
               IF      WK-NAME-TBL-U (I5) (1:03) = "FC2"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:11) = "PrimeAgency"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:06) = "E-BODY"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:07) = "HimeMix"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:09) = "tenshigao"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:07) = "Playboy"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:04) IS NUMERIC
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:02) IS NUMERIC
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:03) = "SOD"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:05) = "Fitch"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:10) = "GirlsDelta"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:06) = "kawaii"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:09) = "JETSTREAM"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:08) = "T-POWERS"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:02) = "S1"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:06) = "Moodyz"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:04) = "DAS!"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:10) = "DMSnight24"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:03) = "GAS"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:06) = "MUTEKI"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:03) = "MGS"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:06) = "FALENO"
      *    *** 
                OR WK-NAME-TBL-U (I5) (1:05) = "HEYZO"

      *    *** 着エロ
                OR WK-NAME-TBL-U (I5) (1:09) = X"E79D80E382A8E383AD"
      *    *** しろハメ
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E38197E3828DE3838FE383A1"
      *    *** シロウトTV
                OR WK-NAME-TBL-U (I5) (1:14) =
                   X"E382B7E383ADE382A6E383885456"
      *    *** 天然むすめ
                OR WK-NAME-TBL-U (I5) (1:15) =
                   X"E5A4A9E784B6E38280E38199E38281"
      *    *** カリビアンコムプレミアム
                OR ( WK-NAME-TBL-U (I5) (01:36) =
                   X"E382ABE383AAE38393E382A2E383B3E382B3"
                 AND WK-NAME-TBL-U (I5) (37:36) =
                   X"E383A0E38397E383ACE3839FE382A2E383A0" )
      *    *** パコパコマ
                OR WK-NAME-TBL-U (I5) (1:15) =
                   X"E38391E382B3E38391E382B3E3839E"
      *    *** パコパコママ
                OR WK-NAME-TBL-U (I5) (1:18) =
                   X"E38391E382B3E38391E382B3E3839EE3839E"
      *    *** エッチな4610
                OR WK-NAME-TBL-U (I5) (1:16) =
                   X"E382A8E38383E38381E381AA34363130"
      *    *** クリスタル
                OR WK-NAME-TBL-U (I5) (1:16) =
                   X"E382AFE383AAE382B9E382BFE383AB"
      *    *** ロシアハーフ
                OR WK-NAME-TBL-U (I5) (1:18) =
                   X"E383ADE382B7E382A2E3838FE383BCE38395"
      *    *** 人妻斬り
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E4BABAE5A6BBE696ACE3828A"
      *    *** 事業家
                OR WK-NAME-TBL-U (I5) (1:09) =
                   X"E4BA8BE6A5ADE5AEB6"
      *    *** ガチん娘
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E382ACE38381E38293E5A898"
      *    *** 仮
                OR ( WK-NAME-TBL-U (I5) (1:03) = X"E4BBAE"
                 AND WK-NAME-TBL-U-LEN (I5)    = 3 )
      *    *** AIAV女優
                OR WK-NAME-TBL-U (I5) (1:10) = X"41494156E5A5B3E584AA"
      *    *** メス豚
                OR WK-NAME-TBL-U (I5) (1:09) = X"E383A1E382B9E8B19A"
      *    *** ロリ
                OR WK-NAME-TBL-U (I5) (1:06) = X"E383ADE383AA"
      *    *** 年デビュー
                OR WK-NAME-TBL-U (I5) (5:15) =
                   X"E5B9B4E38387E38393E383A5E383BC"
      *    *** 同人モデル
                OR WK-NAME-TBL-U (I5) (1:15) =
                   X"E5908CE4BABAE383A2E38387E383AB"
      *    *** kira☆kira
                OR WK-NAME-TBL-U (I5) (1:11) = X"6B697261E298866B697261"
      *    *** 東京熱
                OR WK-NAME-TBL-U (I5) (1:09) = X"E69DB1E4BAACE786B1"
      *    *** マドンナ
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E3839EE38389E383B3E3838A"
      *    *** カリビアンコム
                OR WK-NAME-TBL-U (I5) (1:21) =
                   X"E382ABE383AAE38393E382A2E383B3E382B3E383A0"
      *    *** 同人AVモデル
                OR WK-NAME-TBL-U (I5) (1:17) =
                   X"E5908CE4BABA4156E383A2E38387E383AB"
      *    *** しろうとchannel
                OR WK-NAME-TBL-U (I5) (1:19) =
                   X"E38197E3828DE38186E381A86368616E6E656C"
      *    *** 1000人斬り
                OR WK-NAME-TBL-U (I5) (1:13) =
                   X"31303030E4BABAE696ACE3828A"
      *    *** 熟女
                OR WK-NAME-TBL-U (I5) (1:09) = X"E7869FE5A5B3"
      *    *** 人妻DX
                OR WK-NAME-TBL-U (I5) (1:08) = X"E4BABAE5A6BB4458"
      *    *** イメージ
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E382A4E383A1E383BCE382B8"
      *    *** グラドル
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E382B0E383A9E38389E383AB"
      *    *** S級素人
                OR WK-NAME-TBL-U (I5) (1:10) = X"53E7B49AE7B4A0E4BABA"
      *    *** アイポケ
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E382A2E382A4E3839DE382B1"
      *    *** アイデアポケット
                OR WK-NAME-TBL-U (I5) (1:24) =
                   X"E382A2E382A4E38387E382A2E3839DE382B1E38383E38388"
      *    *** プレステージ
                OR WK-NAME-TBL-U (I5) (1:18) =
                   X"E38397E383ACE382B9E38386E383BCE382B8"
      *    *** ルーマニア
                OR WK-NAME-TBL-U (I5) (1:15) =
                   X"E383ABE383BCE3839EE3838BE382A2"
      *    *** ナンパJAPAN
                OR WK-NAME-TBL-U (I5) (1:14) =
                   X"E3838AE383B3E383914A4150414E"
      *    *** 混在
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E6B7B7E59CA8"
      *    *** マゾマスク
                OR WK-NAME-TBL-U (I5) (1:15) =
                   X"E3839EE382BEE3839EE382B9E382AF"
      *    *** 女優
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E5A5B3E584AA"
      *    *** 宇宙少女
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E5AE87E5AE99E5B091E5A5B3"
      *    *** 重複
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E9878DE8A487"
      *    *** 登録重複
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E799BBE98CB2E9878DE8A487"
      *    *** 舞ワイフ
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E8889EE383AFE382A4E38395"
      *    *** 素人
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E7B4A0E4BABA"
      *    *** 白人
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E799BDE4BABA"
      *    *** 無垢
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E784A1E59EA2"
      *    *** 炉利系
                OR WK-NAME-TBL-U (I5) (1:09) =
                   X"E78289E588A9E7B3BB"
      *    *** 微乳少女
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E5BEAEE4B9B3E5B091E5A5B3"
      *    *** 引退
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E5BC95E98080"
      *    *** ムラムラってくる素人
                OR WK-NAME-TBL-U (I5) (1:30) =
         X"E383A0E383A9E383A0E383A9E381A3E381A6E3818FE3828BE7B4A0E4BABA"
      *    *** マインズ
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E3839EE382A4E383B3E382BA"
      *    *** ガールールプロ
                OR WK-NAME-TBL-U (I5) (1:21) =
                   X"E382ACE383BCE383ABE383BCE383ABE38397E383AD"
      *    *** エッチな0930
                OR WK-NAME-TBL-U (I5) (1:16) =
                   X"E382A8E38383E38381E381AA30393330"
      *    *** ももプリッ
                OR WK-NAME-TBL-U (I5) (1:15) =
                   X"E38282E38282E38397E383AAE38383"
      *    *** 故人
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E69585E4BABA"
      *    *** アキバ系
                OR WK-NAME-TBL-U (I5) (1:12) =
                   X"E382A2E382ADE38390E7B3BB"
      *    *** 昭和
                OR WK-NAME-TBL-U (I5) (1:06) =
                   X"E698ADE5928C"

                   MOVE    SPACE       TO      WK-NAME-TBL-U (I5)
                   MOVE    ZERO        TO      WK-NAME-TBL-U-DELI (I5)
                                               WK-NAME-TBL-U-LEN  (I5)
               ELSE
                   CONTINUE
               END-IF
           END-PERFORM
           .
       S022-EX.
           EXIT.

      *    *** TBL01 SET
       S024-10.

           PERFORM VARYING I5 FROM 1 BY 1
                   UNTIL I5 > I5-MAX
                      OR I5 > 10
               IF      WK-NAME-TBL-U-LEN (I5) NOT = ZERO
                   ADD     1           TO      I
                   IF      I           >       20000
                           DISPLAY WK-PGM-NAME " TBL01 OVER MAX=20000"
                                   " I=" I
                           STOP    RUN
                   END-IF

                   MOVE    WK-NAME-TBL-U     (I5) TO
                           TBL01-NAME     (I)
                           WK-ITEM11
                   MOVE    WK-NAME-TBL-U-LEN (I5) TO
                           TBL01-NAME-LEN (I)
                           WK-ITEM11-LEN

      *    *** ひらがなセット１
                   PERFORM S100-10     THRU    S100-EX
      *    *** ひらがなセット２
                   IF      TBL01-HIRAGANA (I) (1:1) = X"FF" OR SPACE
                           PERFORM S102-10     THRU    S102-EX
                   END-IF
      *    *** ひらがなセット３
                   IF      TBL01-HIRAGANA (I) (1:1) = X"FF" OR SPACE
                           PERFORM S104-10     THRU    S104-EX
                   END-IF
               END-IF
           END-PERFORM
           MOVE    I           TO      I-MAX
           .
       S024-EX.
           EXIT.

      *    *** READ PIN2
       S030-10.

           READ    PIN2-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN2-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN2-CNT
                   MOVE    ",,,,,,"    TO   PIN2-REC (WK-PIN2-LEN + 1:6)


                   MOVE    SPACE       TO      WK-ITEM21
                                               WK-ITEM22
                                               WK-ITEM23
                                               WK-ITEM24
                                               WK-ITEM25
                   MOVE    ZERO        TO      WK-ITEM21-LEN
                                               WK-ITEM22-LEN
                                               WK-ITEM23-LEN
                                               WK-ITEM24-LEN
                                               WK-ITEM25-LEN
                   UNSTRING PIN2-REC
                           DELIMITED BY ","
                           INTO
                           WK-ITEM21      COUNT WK-ITEM21-LEN
                           WK-ITEM22      COUNT WK-ITEM22-LEN
                           WK-ITEM23      COUNT WK-ITEM23-LEN
                           WK-ITEM24      COUNT WK-ITEM24-LEN
                           WK-ITEM25      COUNT WK-ITEM25-LEN
      *    *** 別人混入（分離中）:名前 シフトする
                   IF      WK-ITEM21 (1:27) =
               X"E588A5E4BABAE6B7B7E585A5EFBC88E58886E99BA2E4B8ADEFBC89"
                       MOVE    WK-ITEM21 (28:WK-ITEM21-LEN - 27) TO
                               WK-ITEM21 ( 1:WK-ITEM21-LEN - 27)
                   END-IF
           END-READ
           .
       S030-EX.
           EXIT.

      *    *** TBL01 SET
       S034-10.

           PERFORM VARYING I5 FROM 1 BY 1
                   UNTIL I5 > I5-MAX
                      OR I5 > 10
               IF      WK-NAME-TBL-U-LEN (I5) NOT = ZERO
                   ADD     1           TO      I
                   IF      I           >       20000
                           DISPLAY WK-PGM-NAME " TBL01 OVER MAX=20000"
                                   " I=" I
                           STOP    RUN
                   END-IF

                   MOVE    WK-NAME-TBL-U (I5) TO
                           TBL01-NAME     (I)
                   MOVE    WK-NAME-TBL-U-LEN (I5) TO
                           TBL01-NAME-LEN (I)

      *    *** ひらがなは１件目セットされたデータにだけセット
                   IF      I5          =       1
                           MOVE    WK-ITEM25     TO
                                   TBL01-HIRAGANA     (I)
                           MOVE    WK-ITEM25-LEN TO
                                   TBL01-HIRAGANA-LEN (I)
                   END-IF
               END-IF
           END-PERFORM
           MOVE    I           TO      I-MAX
           .
       S034-EX.
           EXIT.

      *    *** READ PIN3
       S040-10.

           READ    PIN3-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN3-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN3-CNT

                   MOVE    SPACE       TO      WK-ITEM31
                                               WK-ITEM32
                   MOVE    ZERO        TO      WK-ITEM31-LEN
                                               WK-ITEM32-LEN
                   UNSTRING PIN3-REC
                           DELIMITED BY ","
                           INTO
                           WK-ITEM31      COUNT WK-ITEM31-LEN
                           WK-ITEM32      COUNT WK-ITEM32-LEN
           END-READ
           .
       S040-EX.
           EXIT.

      *    *** TBL02 SET
       S042-10.

           ADD     1           TO      I4
           IF      I4          >       100
                   DISPLAY WK-PGM-NAME " TBL02 OVER MAX=100 I4=" I4
                   STOP    RUN
           END-IF

           MOVE    WK-ITEM31     TO    TBL02-NAME     (I4)
           MOVE    WK-ITEM31-LEN TO    TBL02-NAME-LEN (I4)
           MOVE    WK-ITEM32     TO    TBL02-HIRAGANA     (I4)
           MOVE    WK-ITEM32-LEN TO    TBL02-HIRAGANA-LEN (I4)
           MOVE    I4            TO    I4-MAX
           IF      WK-ITEM31-LEN >     WK-ITEM31-LEN-MAX
                   MOVE    WK-ITEM31-LEN TO    WK-ITEM31-LEN-MAX
           END-IF
           .
       S042-EX.
           EXIT.

      *    *** ひらがなセット１ TEST54.PIN2 分にセット
       S100-10.

           MOVE    "N"         TO      SW-SET
           PERFORM VARYING I2 FROM 1 BY 1
                   UNTIL I2 > I-MAX

                   IF      TBL01-NAME-LEN (I2) > TBL01-NAME-LEN (I)
                           MOVE    TBL01-NAME-LEN (I2) TO L
                   ELSE
                           MOVE    TBL01-NAME-LEN (I)  TO L
                   END-IF

                   IF      TBL01-NAME (I2) (1:L) = TBL01-NAME (I) (1:L)
                     AND ( TBL01-HIRAGANA (I2) (1:1) NOT = SPACE
                       AND TBL01-HIRAGANA (I2) (1:1) NOT = X"FF" )
                     AND   TBL01-HIRAGANA  (I) (1:1) = X"FF"
                           MOVE    TBL01-HIRAGANA (I2) TO
                                   TBL01-HIRAGANA (I)
                           MOVE    TBL01-HIRAGANA-LEN (I2) TO
                                   TBL01-HIRAGANA-LEN (I)
                   END-IF
           END-PERFORM
           .
       S100-EX.
           EXIT.

      *    *** ひらがなセット２ TEST54.PIN2 分にセット
       S102-10.

           MOVE    "N"         TO      SW-SET
           PERFORM VARYING I3 FROM 1 BY 3
                   UNTIL I3 > TBL01-NAME-LEN (I)
                      OR SW-SET = "Y"

      *    *** ひらがなは、そのままセット
      *    *** ぁ
                   EVALUATE TRUE
                       WHEN TBL01-NAME (I) (I3:3) >= X"E38181"
      *    *** 小さい、け
                        AND TBL01-NAME (I) (I3:3) <= X"E38296"
                           MOVE    TBL01-NAME (I) (I3:3) TO 
                                   TBL01-HIRAGANA (I) (I3:3)
                           ADD     3           TO
                                   TBL01-HIRAGANA-LEN (I)

      *    *** カタカナは、変換してセット
      *    *** ァ
                       WHEN TBL01-NAME (I) (I3:3) >= X"E382A1"
      *    *** ｹ
                        AND TBL01-NAME (I) (I3:3) <= X"E383B6"
      *    *** TEST62 のロジック使う
                           MOVE    TBL01-NAME (I) (I3:3) TO   WK-HEX2
                           IF    ( TBL01-NAME (I) (I3:3) >= X"E38380"
                            AND <= X"E3839F" )
                                   COMPUTE WK-HEX-SU = WK-HEX-SU - 480
                           ELSE
                                   COMPUTE WK-HEX-SU = WK-HEX-SU - 288
                           END-IF

                           MOVE    WK-HEX2 TO 
                                   TBL01-HIRAGANA (I) (I3:3)
                           ADD     3           TO
                                   TBL01-HIRAGANA-LEN (I)

                       WHEN OTHER
                           MOVE    "Y"         TO      SW-SET
                   END-EVALUATE
           END-PERFORM
           .
       S102-EX.
           EXIT.

      *    *** ひらがなセット3 TEST54.PIN2 分にセット
       S104-10.

           SEARCH ALL TBL02-AREA
               AT  END
                   CONTINUE
               WHEN TBL02-NAME(TBL02-IDX) (1:WK-ITEM31-LEN-MAX)
                  = TBL01-NAME (I) (1:WK-ITEM31-LEN-MAX)
                   MOVE    TBL02-HIRAGANA     (TBL02-IDX) TO 
                           TBL01-HIRAGANA     (I)
                   MOVE    TBL02-HIRAGANA-LEN (TBL02-IDX) TO 
                           TBL01-HIRAGANA-LEN (I)
           END-SEARCH
           .
       S104-EX.
           EXIT.

      *    *** WRITE POT1 1
       S110-10.

           MOVE    SPACE       TO      POT1-REC
           MOVE    1           TO      P
           MOVE    TBL01-NAME-LEN (I) TO L
           MOVE    TBL01-NAME (I) (1:L) TO  POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    TBL01-NAME (I) (1:L) TO  POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    ",0,"       TO      POT1-REC (P:3)
           ADD     3           TO      P

           IF      TBL01-HIRAGANA-LEN (I) = ZERO
                   MOVE     SPACE      TO     POT1-REC (P:1)
                   ADD      1          TO     P
           ELSE
                   MOVE    TBL01-HIRAGANA-LEN (I) TO L
                   MOVE    TBL01-HIRAGANA (I) (1:L) TO  POT1-REC (P:L)
                   ADD     L           TO      P
           END-IF

           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S110-EX.
           EXIT.

      *    *** WRITE POT1 2
       S120-10.

      *    *** 無修正,無修正,0,
           MOVE    X"E784A1E4BFAEE6ADA32CE784A1E4BFAEE6ADA32C302C2C" TO
                   POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** ,その他,0,,
           MOVE    X"2CE3819DE381AEE4BB962C302C2C" TO
                   POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S120-EX.
           EXIT.

      *    *** CLOSE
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
