      *    *** 通常メインプログラムは-xでコンパイルする XXXX.exeが実行される
      *    *** サブルーチンは-mでコンパイルする XXXX.dllが実行される
      *    *** cobc test01 cbl 大文字でも、小文字でもコンパイル可能
      *    *** -x は小文字でないとだめ
      *    *** cobc -x test01.cbl
      *    *** TEST01
      *    *** 
      *    *** メインプログラムもサブルーチンも-mでコンパイルして、
      *    *** XXXX.dll が作成され、cobcrun で実行出来る
      *    *** cobc test01 cbl cobcrun 大文字でも、小文字でもコンパイル
      *    *** 実行可能
      *    *** -m は小文字でないとだめ
      *    *** cobc -m test01.cbl
      *    *** TEST01 はPROGRAM-IDで指定した文字と同じでないと実行しない
      *    *** 大文字、小文字識別している
      *    *** cobcrun TEST01

      *    *** READ / WRITE TEST

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST01.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
      *    *** PACKED-DECIMAL の時、この指定が必要、
      *    *** X"10",X"0D"があると行末までカット、文字が削除される
      *    *** BINARY SEQUENTIAL WRITE, BINARY SEQUENTIAL READ でも問題なし 

      *    ORGANIZATION IS RECORD BINARY SEQUENTIAL. 
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT PIN3-F           ASSIGN   WK-PIN3-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
      *     ORGANIZATION IS RECORD BINARY SEQUENTIAL. 
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT POT2-F           ASSIGN   WK-POT2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(10000).
      * 01  PIN1-REC.
      *     03  PIN1-ID         PIC  9(009).
      *     03  PIN1-NAME       PIC  X(030).
      *     03  PIN1-AGE        PIC  9(003).
      *     03  PIN1-SEARCH     PIC  9(003).
      *     03  PIN1-INT64-VAL  PIC S9(018).
      *     03  PIN1-DBL-VAL    PIC S9(009)V999.
      *     03  PIN1-INT64-VAL  PIC S9(018) USAGE COMP-5. *> ★COMP-5を追加
      *     03  PIN1-DBL-VAL    USAGE COMP-2.             *> ★COMP-2に変更
      *     03  PIN1-0D0A       PIC  X(002).

       FD  PIN2-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03                  PIC  X(10000).

       FD  PIN3-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN3-LEN.
       01  PIN3-REC.
           03                  PIC  X(10000).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03  POT1-I1         OCCURS 10000
                               PIC  X(001).

       FD  POT2-F
           LABEL RECORDS ARE STANDARD.
       01  POT2-REC.
           03                  PIC  X(10000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST01  ".
           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST01.PIN1".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE
      *         "TEST01X.PIN1".
      *         "TEST71.POT1".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE
      *         "kanji/TEST46_UTF8.POT1".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE
      *         "KANJI1.txt".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE
      *         "TEST01.HIRA.PIN1".
      *         "TEST103.ＭｉｓｓａｖA.PIN2".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE "COBSAM06.POT1".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST54.PIN2".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST01Y.PIN1".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE "SQLTE001.POT1".
      *     03  WK-PIN1-F-NAME  PIC  X(064) VALUE  "TEST01.PIN1"
      *         "MissAV.双葉良香_dasd-423.html".
      *     03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST01.KATA.PIN2".
      *     03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST149.PIN3".
      *     03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST75.POT1".
           03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST01.PIN2".
      *     03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST01.PIN2.SORT".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE "KANJI1.txt".
      *     03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST75.POT1".
      *     03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST71X.POT2".
      *     03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST01.PIN2".
           03  WK-PIN3-F-NAME  PIC  X(032) VALUE "TEST01.PIN3".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST01.POT1".
           03  WK-POT2-F-NAME  PIC  X(032) VALUE "TEST01.POT2".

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

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN3-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT2-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-ITEM1X       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM1X-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM1        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM2        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM3        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM4        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM5        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM6        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM7        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM8        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM9        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM10       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM11       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM12       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM13       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM14       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM15       PIC  X(1000) VALUE SPACE.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM6-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM7-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM8-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM9-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM10-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM11-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM12-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM13-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM14-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM15-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM21       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM22       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM31       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM51       PIC  X(1000) VALUE SPACE.

           03  WK-ITEM21-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM22-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM51-LEN   BINARY-LONG SYNC VALUE ZERO.

           03  WK-IMG          PIC  X(1000) VALUE SPACE.
           03  WK-IMG-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-NAME         PIC  X(1000) VALUE SPACE.
           03  WK-NAME-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-I1           PIC  X(100) VALUE SPACE.
           03  WK-I2           PIC  X(100) VALUE SPACE.
           03  WK-I3           PIC  X(100) VALUE SPACE.
           03  WK-I4           PIC  X(100) VALUE SPACE.
           03  WK-I5           PIC  X(100) VALUE SPACE.
           03  WK-I6           PIC  X(100) VALUE SPACE.
           03  WK-I7           PIC  X(100) VALUE SPACE.
           03  WK-I8           PIC  X(100) VALUE SPACE.
           03  WK-I9           PIC  X(100) VALUE SPACE.
           03  WK-I10          PIC  X(100) VALUE SPACE.
           03  WK-I11          PIC  X(100) VALUE SPACE.
           03  WK-I12          PIC  X(100) VALUE SPACE.
           03  WK-I13          PIC  X(100) VALUE SPACE.
           03  WK-I1-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I2-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I3-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I4-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I5-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I6-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I7-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I8-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I9-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-I10-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-I11-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-I12-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-I13-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-HIT          BINARY-LONG SYNC VALUE ZERO.
           03  WK-KANMA        BINARY-LONG SYNC VALUE ZERO.
           03  WK-CNT          PIC ----9 VALUE ZERO.
           03  WK-POT1-REC     PIC  X(1000) VALUE SPACE.
           03  WK-PACK         PIC S9(009) PACKED-DECIMAL VALUE 1.
           03  WK-BINARY-LONG  BINARY-LONG SYNC VALUE 2.
           03  WK-DISPLAY1     PIC  X(008) VALUE X"E28093E28690".
           03  WK-DISPLAY2     PIC  X(100) VALUE SPACE.
           03  WK-DISP.
             05  WK-DISP-KANA  PIC  X(003) VALUE SPACE.
             05                PIC  X(001) VALUE SPACE.
             05  WK-DISP-HIRA  PIC  X(003) VALUE SPACE.
             05  WK-DISP-SA    PIC  ZZ,ZZ9 VALUE SPACE.

           03  WK-TITLE        PIC  X(200) VALUE SPACE.
           03  WK-TITLE-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-SU           PIC  9(005) VALUE ZERO.

      *    *** ＡＢＣ
           03  WK-DISPLAY3.
      *       05     PIC X(004) VALUE "ABCD".
              05     PIC X(201) VALUE
                ALL "A石|原|夏|織".
      *          ALL X"E38080EFBCA2EFBCA3".

           03  WK-DISPLAY3-41.
             05     PIC X(041) VALUE
               ALL "石原夏織".
      *         ALL X"212223EFBCA1EFBCA2EFBCA3".

           03  WK-DISPLAY3-43.
             05     PIC X(043) VALUE
               ALL "石原夏織".
      *         ALL X"212223EFBCA1EFBCA2EFBCA3".

           03  WK-DISPLAY4.
      *       05                PIC  X(005) VALUE "ABCDE".
             05                PIC  X(005) VALUE "ABCDE".
             05                PIC  X(200) VALUE ALL "≠ａ＝ＢＣ".
      *    *** ＡＢＣ
           03  WK-DISPLAY3U.
      *       05     PIC X(004) VALUE "ABCD".
              05     PIC X(201) VALUE
      *          ALL "A石原夏織".
                ALL X"E38080EFBCA2EFBCA3".

           03  WK-DISPLAY3U-41.
             05     PIC X(041) VALUE
      *         ALL "石原夏織".
               ALL X"212223EFBCA1EFBCA2EFBCA3".

           03  WK-DISPLAY3U-43.
             05     PIC X(043) VALUE
      *         ALL "石原夏織".
               ALL X"212223EFBCA1EFBCA2EFBCA3".

           03  WK-DISPLAY4.
      *       05                PIC  X(005) VALUE "ABCDE".
             05                PIC  X(005) VALUE "ABCDE".
             05                PIC  X(200) VALUE ALL "≠ａ＝ＢＣ".

           03  WK-SEIYU.
               05  PIC  X(023) VALUE 
                   "C:/Users/koko/OneDrive/".
               05  PIC  X(035) VALUE 
                   "ドキュメント/html/YouTube声優/image".

           03  WK-F-NAME.
             05         PIC X(028) VALUE '" ""C:\Users\koko\OneDrive\"'.
             05                PIC X(012) VALUE "ドキュメント".
             05                PIC X(013) VALUE "\HTML\YouTube".
             05  WK-F-NAME22 PIC X(004) VALUE "ＡＸ".
             05                PIC X(001) VALUE "\".
             05  WK-F-NAME21 PIC X(200) VALUE
                 'indexＭｉｓｓＡＶ　女優 05.html"'.
      * パスにスペースがあっても安全に起動するコマンドの組み立て方
      * STRING 
      * 'start "" "file:///C:/Users/User Name/Desktop/test.html"'
      * DELIMITED BY SIZE 
      * INTO CMD-STRING
      * END-STRING.
      * 
      * CALL 
           03  WK-LNK.
             05                PIC  X(035) VALUE
                 "C:\Users\koko\OneDrive\ドキュメント".
             05                PIC  X(033) VALUE
                 "\html\YouTube汎用\YouTubeＡＸ.lnk".
      *    *** 初期値 MODE=AA   (ANK=>ANK)
           03  WK-MODE         PIC  X(002) VALUE "AA".
      *    *** 初期値 HENKAN=US (UTF8=>SJIS)
           03  WK-HENKAN       PIC  X(006) VALUE "US".
           03  WK-PIN2-REC     PIC  X(1000) VALUE SPACE.

           03  WK-HEX1.
             05  FILLER        PIC  X(001) VALUE LOW-VALUE.
             05  WK-HEX12.
               07              PIC  X(001) VALUE LOW-VALUE.
               07              PIC  X(002) VALUE LOW-VALUE.
           03  WK-HEX1-SU      REDEFINES WK-HEX1
                               PIC  9(009) COMP-X.

           03  WK-HEX2.
             05  FILLER        PIC  X(001) VALUE LOW-VALUE.
             05  WK-HEX22.
               07              PIC  X(001) VALUE LOW-VALUE.
               07              PIC  X(002) VALUE LOW-VALUE.
           03  WK-HEX2-SU      REDEFINES WK-HEX2
                               PIC  9(009) COMP-X.

           03  WK-HEX3.
             05  FILLER        PIC  X(001) VALUE LOW-VALUE.
             05  WK-HEX32.
               07              PIC  X(001) VALUE LOW-VALUE.
               07              PIC  X(002) VALUE LOW-VALUE.
           03  WK-HEX3-SU      REDEFINES WK-HEX3
                               PIC  9(009) COMP-X.

           03  WK-UTF8-1.
             05  FILLER        PIC  X(009) VALUE 
                 "%E7%9F%B3".
           03  WK-UTF8-2.
             05  FILLER        PIC  X(003) VALUE LOW-VALUE.

           03  WK-BUF1-L       USAGE BINARY-LONG VALUE 9.
           03  WK-BUF2-L       USAGE BINARY-LONG VALUE 3.

           03  WK-UTF8-3.
             05  FILLER        PIC  X(009) VALUE SPACE.

      *    *** COBOL言語が得意とする計算処理を体験してみよう！ ｜ 基礎ガイド
       01  SAMPLE-DATA.
           03  SUM-A           PIC  9(3)V9(3) VALUE 130.123.
           03  SUM-B           PIC  V9(5)     VALUE 0.11356.
           03  SUM-C           PIC  9(2)      VALUE 10.
           03  SUM-DATA        PIC  9(3)V9(5) VALUE 111.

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
           03  P1              BINARY-LONG SYNC VALUE ZERO.

       01  SAVE-AREA,
           03  SV-I            BINARY-LONG SYNC VALUE ZERO.

       01  TABLE-AREA,
           03  TBL01-AREA      OCCURS 200.
             05  TBL01-ITEM1   PIC  X(100) VALUE SPACE.
             05  TBL01-WRITE   BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-REC     PIC  X(100) VALUE SPACE.

           03  TBL02-AREA      OCCURS 15000.
             05  TBL02-ITEM1   PIC  X(100) VALUE SPACE.
             05  TBL02-ITEM1-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL02-IMG     PIC  X(100) VALUE SPACE.
             05  TBL02-IMG-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL02-SET     PIC  X(001) VALUE SPACE.

           03  TBL03-AREA      OCCURS 100.
             05  TBL03-ITEM1   PIC  X(011) VALUE SPACE.
             05  TBL03-SET     BINARY-LONG SYNC VALUE ZERO.

           03  TBL04-AREA      OCCURS 10000.
             05  TBL04-SJIS    PIC  X(004) VALUE SPACE.
             05  TBL04-UTF8    PIC  X(006) VALUE SPACE.
             05  TBL04-UTF8-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL04-IMG     PIC  X(003) VALUE SPACE.
             05  TBL04-SET     BINARY-LONG SYNC VALUE ZERO.

           03  TBL05-AREA      OCCURS 65536.
             05  TBL05-UTF8    PIC  X(006) VALUE SPACE.
             05  TBL05-IMG     PIC  X(003) VALUE SPACE.

      *     03  TBL06-AREA      OCCURS 83.
           03  TBL06-AREA      OCCURS 86.
             05  TBL06-HIRA    PIC  X(006) VALUE SPACE.
             05  TBL06-KATA    PIC  X(006) VALUE SPACE.
             05  TBL06-SA-SU   PIC  9(006) VALUE ZERO.

       01  TABLE-AREA7,
           03  TBL07-AREA      OCCURS 10000
                               ASCENDING KEY TBL07-NAME
                               INDEXED BY TBL07-IDX.
             05  TBL07-NAME    PIC  X(100) VALUE HIGH-VALUE.
             05  TBL07-HIRA    PIC  X(100) VALUE SPACE.
             05  TBL07-NAME-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL07-HIRA-LEN BINARY-LONG SYNC VALUE ZERO.

       01  TABLE-AREA8,
           03  TBL08-AREA      OCCURS 1000.
             05  TBL08-ITEM1   PIC  X(200) VALUE HIGH-VALUE.
             05  TBL08-ITEM1-LEN BINARY-LONG SYNC VALUE ZERO.

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

      *    *** READ PIN2
           PERFORM S030-10     THRU    S030-EX

           PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE

      *    *** TBL08 SET
                   PERFORM S036-10     THRU    S036-EX
      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX
           END-PERFORM

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

      *    *** TBL05 SET
      *             PERFORM S022-10     THRU    S022-EX

      *    *** WRITE POT1
      *             PERFORM S220-10     THRU    S220-EX
      *    *** WRITE POT1
      *             PERFORM S250-10     THRU    S250-EX

      *    *** WRITE POT1
      *             PERFORM S230-10     THRU    S230-EX
      *              MOVE   PIN1-REC (37:50) TO POT1-REC
      *              MOVE   ","         TO  POT1-REC (WK-PIN1-LEN - 35:1)
      *              WRITE  POT1-REC
      *              ADD    1           TO      WK-POT1-CNT
      *             DISPLAY PIN1-ID
      *             DISPLAY PIN1-INT64-VAL
      *             DISPLAY PIN1-DBL-VAL
      *             IF      PIN1-REC (22:6) >= "E38181"
      *                 AND PIN1-REC (22:6) <= "E383B6"

      *    *** PIN1 DUMP
      *                     PERFORM S270-10     THRU    S270-EX
      *             END-IF
      *    *** TBL01 SET PIN1
      *             PERFORM S280-10     THRU    S280-EX

      *    *** EST103.ＭｉｓｓａｖA.PIN2 調査
      *             PERFORM S290-10     THRU    S290-EX
      *    *** WK-ITEM22 取得
      *             PERFORM S021-10     THRU    S021-EX
      *    *** TEST150.PIN1 => POT1-REC => TEST54.PIN2 へ追加
      *             PERFORM S023-10     THRU    S023-EX
      *    *** DEL 作成
      *             PERFORM S320-10     THRU    S320-EX

      *    *** TEST68 タイトル抽出
      *             PERFORM S330-10     THRU    S330-EX

      *    *** TEST69.POT3 ITEM5 抽出
      *             PERFORM S340-10     THRU    S340-EX

      *    *** DIR youtube.上原歩夢.html => 上原歩夢, 抽出
      *              PERFORM S360-10     THRU    S360-EX

      *         PERFORM VARYING J FROM 1 BY 1
      *             UNTIL J > WK-PIN1-LEN
      *             IF      PIN1-REC (J:1) =    '<'
      *                     IF      PIN1-REC (J:11) =    '<a x-text="'
      *                          OR PIN1-REC (J:9) =     '}" href="'

      *                             DISPLAY WK-PIN1-CNT
      *                             MOVE    "Y"         TO      SW-SEARCH
      *    *** TEST147 DATA CHECK
      *                             PERFORM S370-10     THRU    S370-EX
      *                     END-IF
      *             END-IF
      *         END-PERFORM

      *    *** https://fourhoi.com/XXX.jpg 作成
      *    *** TEST54.PIN2 分 女優分
      *             PERFORM S380-10     THRU    S380-EX

      *    *** https://fourhoi.com/XXX.jpg 作成
      *    *** TEST74.POT1 分　動画分
      *             PERFORM S390-10     THRU    S390-EX

      *    *** ファイル名一括変更
      *    ***
      *             PERFORM S400-10     THRU    S400-EX

      *    *** TAB 区切り抽出
      *    ***
      *             PERFORM S420-10     THRU    S420-EX
      *    ***
      *    *** 美韓IMG 
      *             PERFORM S430-10     THRU    S430-EX
      *    *** NEC LAVIE EXCEL html 抽出データ作成 
      *             PERFORM S440-10     THRU    S440-EX
      *             PERFORM S450-10     THRU    S450-EX
      *             PERFORM S460-10     THRU    S460-EX
      *    *** TEST54.PIN2 更新
                   PERFORM S470-10     THRU    S470-EX

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX

      *    *** READ PIN2
      *             PERFORM S035-10     THRU    S035-EX
           END-PERFORM

      *     SORT    TBL07-AREA
      *             ASCENDING KEY TBL07-NAME

      *     PERFORM VARYING I FROM 1 BY 1
      *             UNTIL I > I-MAX

      *     MOVE    "X"         TO      WFD-ID
      *     MOVE    "UTF8"      TO      WFD-KANJI
      *     MOVE    "A"         TO      WFD-TYPE
      *     CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                           TBL07-NAME (I) (1:TBL07-NAME-LEN (I))
      *     END-PERFORM

      *    *** READ PIN2
      *     PERFORM S030-10     THRU    S030-EX
      *     MOVE    ZERO        TO      I

      *     PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE

      *    *** TBL01 SET
      *             PERFORM S032-10     THRU    S032-EX

      *    *** TBL04 SET
      *             PERFORM S033-10     THRU    S033-EX

      *    *** TBL01 SET PIN2
      *             PERFORM S282-10     THRU    S282-EX

      *    *** TEST149.PIN3 再作成
      *             PERFORM S300-10     THRU    S300-EX

      *    *** READ PIN2
      *             PERFORM S030-10     THRU    S030-EX
      *     END-PERFORM

      *    *** READ PIN3
      *     PERFORM S040-10     THRU    S040-EX

      *     PERFORM UNTIL WK-PIN3-EOF = HIGH-VALUE

      *    *** ジャパリ
      *             IF      PIN3-REC (1:12) = X"E382B8E383A3E38391E383AA"
      *                  OR PIN3-REC (1:01) = "%"
      *                     CONTINUE
      *             ELSE
      *    *** TBL02 SET
      *                   PERFORM S042-10     THRU    S042-EX
      *             END-IF

      *    *** READ PIN3
      *             PERFORM S040-10     THRU    S040-EX
      *     END-PERFORM

      *    *** READ PIN1
      *     PERFORM S020-10     THRU    S020-EX

      *     PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

      *    *** WRITE POT1
      *             PERFORM S110-10     THRU    S110-EX

      *    *** WRITE POT1
      *             PERFORM S120-10     THRU    S120-EX

      *    *** WRITE POT1
      *             PERFORM S130-10     THRU    S130-EX

      *    *** WRITE POT1
      *             PERFORM S140-10     THRU    S140-EX

      *    *** WRITE POT1
      *             PERFORM S160-10     THRU    S160-EX

      *    *** WRITE POT1
      *             PERFORM S200-10     THRU    S200-EX

      *    *** READ PIN1
      *             PERFORM S020-10     THRU    S020-EX
      *     END-PERFORM

      *    *** WRITE IMG 追加分
      *     PERFORM S150-10     THRU    S150-EX

      *    *** 0-255 WRITE POT1
      *     PERFORM S100-10     THRU    S100-EX

      *    *** DISPLAY CHECK
      *     PERFORM S170-10     THRU    S170-EX

      *    *** DISPLAY CHECK SJIS FILEDUMP
      *     PERFORM S180-10     THRU    S180-EX

      *    *** DISPLAY CHECK UTF8 FILEDUMP
      *     PERFORM S181-10     THRU    S181-EX

      *    *** DISPLAY CHECK SJIS COBDUMP
      *     PERFORM S182-10     THRU    S182-EX

      *    *** DISPLAY CHECK
      *     PERFORM S190-10     THRU    S190-EX

      *    *** DISPLAY CHECK
      *     PERFORM S210-10     THRU    S210-EX

      *    *** CALL "SYSTEM"
      *     PERFORM S240-10     THRU    S240-EX

      *     CALL "SYSTEM"        USING   WK-F-NAME
      *     CALL "SYSTEM"        USING   WK-LNK

      *    *** カタカナ＝＞ひらがな変換チェック
      *     PERFORM S260-10     THRU    S260-EX

      *    *** カタカナ＝＞ひらがな変換チェック
      *     PERFORM S284-10     THRU    S284-EX

      *    *** SJIS チェック
      *     PERFORM S350-10     THRU    S350-EX

      *    *** COBOL言語が得意とする計算処理を体験してみよう！ ｜ 基礎ガイド
      *    *** チェック

      *     PERFORM S410-10     THRU    S410-EX

      *    *** 修正後 TEST53_girl_kr2.PIN1 => TEST01-POT2 =>
      *    *** TEST53_girl_kr3.PIN1
           PERFORM S471-10     THRU    S471-EX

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

           MOVE    "OPEN  "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       POT1-REC

           OPEN    INPUT       PIN1-F
                               PIN2-F
                               PIN3-F
           OPEN    OUTPUT      POT1-F
                               POT2-F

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
      *             INSPECT PIN1-REC REPLACING ALL 
      *                     X'09' BY SPACE

      *             MOVE    "P"         TO      WFD-ID
      *             MOVE    WK-PIN1-CNT TO      WFD-SEQ
      *             CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                         PIN1-REC (1:100)
      *       IF      PIN1-REC (1:10) = "<a target="
      *             MOVE WK-ITEM1 TO POT1-REC
      *             MOVE ","      TO POT1-REC (WK-ITEM1-LEN + 1:1)
      *             WRITE    POT1-REC
      *             ADD 1 TO WK-POT1-CNT
      *       ELSE
      *             WRITE    POT1-REC FROM PIN1-REC
      *             ADD 1 TO WK-POT1-CNT
      *       END-IF
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** WK-ITEM22 取得
       S021-10.

                    UNSTRING PIN1-REC
                        DELIMITED BY ","
                        INTO
                            WK-ITEM1 COUNT WK-ITEM1-LEN
                            WK-ITEM2 COUNT WK-ITEM2-LEN
                            WK-ITEM3 COUNT WK-ITEM3-LEN
                            WK-ITEM4 COUNT WK-ITEM4-LEN
                    END-UNSTRING

               UNSTRING WK-ITEM1 (1:WK-ITEM1-LEN)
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
                            WK-ITEM21 COUNT WK-ITEM21-LEN
                            WK-ITEM22 COUNT WK-ITEM22-LEN
                    END-UNSTRING
                    ADD 1 TO I 
                    IF I > 10000 
                       DISPLAY WK-PGM-NAME " TBL07 OVER"
                       STOP RUN
                    END-IF
                    MOVE WK-ITEM22     TO TBL07-NAME (I)
                    MOVE WK-ITEM22-LEN TO TBL07-NAME-LEN (I)
                    MOVE I TO I-MAX
           .
       S021-EX.
           EXIT.

      *    *** TBL01 SET
       S022-10.

           ADD     1           TO      I1
           IF      I1          >       65536
                   DISPLAY WK-PGM-NAME " TBL05 OVER I1=" I1
                   STOP    RUN
           END-IF

           MOVE    PIN1-REC (1:6) TO   TBL05-UTF8 (I1)
           MOVE    PIN1-REC (7:3) TO   TBL05-IMG  (I1)
           MOVE    I1          TO      I1-MAX
           .
       S022-EX.
           EXIT.

      *    *** WK-ITEM22 取得
       S023-10.

           UNSTRING PIN1-REC
                DELIMITED BY ","
                INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
           END-UNSTRING
           MOVE     WK-ITEM1   TO      WK-TITLE
           MOVE     WK-ITEM1-LEN TO    WK-TITLE-LEN

           MOVE     SPACE      TO      POT1-REC
           MOVE     1          TO      P

           MOVE     WK-ITEM1 (1:WK-ITEM1-LEN) TO
                    POT1-REC (P:WK-ITEM1-LEN)
           ADD      WK-ITEM1-LEN TO    P

           MOVE     ",../YouTube" TO   POT1-REC (P:11)
           ADD      11         TO      P

      *    *** 声優
           MOVE     X"E5A3B0E584AA" TO POT1-REC (P:6)
           ADD      6          TO      P

           MOVE     "/index"   TO      POT1-REC (P:6)
           ADD      6          TO      P

           INSPECT WK-TITLE
                   REPLACING
                   ALL " " BY "_"
                   ALL "*" BY "_"
                   ALL ":" BY "_"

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
       S023-EX.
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

      *    *** READ PIN2
       S031-10.

           READ    PIN2-F
               AT END
                   MOVE    HIGH-VALUE  TO      WK-PIN2-EOF
               NOT AT END
                   MOVE    PIN2-REC    TO   WK-PIN2-REC
                   MOVE    ","         TO   
                           WK-PIN2-REC (WK-PIN2-LEN + 1:1)

                   INSPECT WK-PIN2-REC REPLACING ALL 
                           X'09' BY ","
                   MOVE    SPACE       TO      WK-I1
                                               WK-I2
                                               WK-I3
                                               WK-I4
                                               WK-I5
                                               WK-I6
                                               WK-I7
                                               WK-I8
                                               WK-I9
                   MOVE    ZERO        TO      WK-I1-LEN
                                               WK-I2-LEN
                                               WK-I3-LEN
                                               WK-I4-LEN
                                               WK-I5-LEN
                                               WK-I6-LEN
                                               WK-I7-LEN
                                               WK-I8-LEN
                                               WK-I9-LEN

                    UNSTRING WK-PIN2-REC
                        DELIMITED BY ","
                        INTO
                            WK-I1 COUNT WK-I1-LEN
                            WK-I2 COUNT WK-I2-LEN
                            WK-I3 COUNT WK-I3-LEN
                            WK-I4 COUNT WK-I4-LEN
                            WK-I5 COUNT WK-I5-LEN
                            WK-I6 COUNT WK-I6-LEN
                            WK-I7 COUNT WK-I7-LEN
                            WK-I8 COUNT WK-I8-LEN
                            WK-I9 COUNT WK-I9-LEN
                    END-UNSTRING

                   ADD     1           TO      WK-PIN2-CNT
           END-READ
           .
       S031-EX.
           EXIT.

      *    *** TBL01 SET
       S032-10.

           ADD     1           TO      I
           IF      I           >       100
                   DISPLAY WK-PGM-NAME " TBL03 OVER I=" I
                   STOP    RUN
           END-IF

           MOVE    PIN2-REC    TO      TBL03-ITEM1 (I)
           MOVE    I           TO      I-MAX
           .
       S032-EX.
           EXIT.

      *    *** TBL04 SET
       S033-10.

           ADD     1           TO      I
           IF      I           >       10000
                   DISPLAY WK-PGM-NAME " TBL04 OVER I=" I
                   STOP    RUN
           END-IF

           MOVE    WK-I4       TO      TBL04-SJIS (I)
           MOVE    WK-I6       TO      TBL04-UTF8 (I)
           MOVE    WK-I8       TO      TBL04-IMG  (I)
           MOVE    I           TO      I-MAX

      *    *** EFBFBD:?
           IF      WK-I8 (1:3) =       X"EFBFBD"
                OR WK-I6       NOT =   SPACE
                   WRITE   POT1-REC    FROM    PIN2-REC
                   ADD     1           TO      WK-POT1-CNT
           ELSE
      *    *** 追加
                   PERFORM S034-10     THRU    S034-EX
           END-IF
           .
       S033-EX.
           EXIT.

       S034-10.

           MOVE    "N"         TO      SW-SET
           PERFORM VARYING I1 FROM 1 BY 1
                   UNTIL I1 > I1-MAX
                   IF      WK-I8 (1:3)    =        TBL05-IMG (I1)
                           MOVE    TBL05-UTF8 (I1) TO  WK-I6
                           MOVE    6           TO      WK-I6-LEN
                           MOVE    "Y"         TO      SW-SET
                   END-IF
           END-PERFORM

           IF WK-PIN2-CNT = 1
              DISPLAY SW-SET
           END-IF

           IF      SW-SET      =       "N"
                   WRITE   POT1-REC    FROM    PIN2-REC
                   ADD     1           TO      WK-POT1-CNT
           ELSE
      *     IF WK-PIN2-CNT < 10
      *     DISPLAY "WK-PIN2-CNT=" WK-PIN2-CNT
      *     DISPLAY "WK-I1=" WK-I1
      *     DISPLAY "WK-I2=" WK-I2
      *     DISPLAY "WK-I3=" WK-I3
      *     DISPLAY "WK-I4=" WK-I4
      *     DISPLAY "WK-I5=" WK-I5
      *     DISPLAY "WK-I6=" WK-I6
      *     DISPLAY "WK-I7=" WK-I7
      *     DISPLAY "WK-I8=" WK-I8
      *     DISPLAY "WK-I9=" WK-I9-LEN

      *     DISPLAY "WK-I1-LEN=" WK-I1-LEN
      *     DISPLAY "WK-I2-LEN=" WK-I2-LEN
      *     DISPLAY "WK-I3-LEN=" WK-I3-LEN
      *     DISPLAY "WK-I4-LEN=" WK-I4-LEN
      *     DISPLAY "WK-I5-LEN=" WK-I5-LEN
      *     DISPLAY "WK-I6-LEN=" WK-I6-LEN
      *     DISPLAY "WK-I7-LEN=" WK-I7-LEN
      *     DISPLAY "WK-I8-LEN=" WK-I8-LEN
      *     DISPLAY "WK-I9-LEN=" WK-I9-LEN
      *     END-IF
                   MOVE    SPACE       TO      POT1-REC
                   MOVE    1           TO      P

                   MOVE    WK-I1 (1:WK-I1-LEN) TO POT1-REC (P:WK-I1-LEN)
                   ADD     WK-I1-LEN   TO      P
      *    *** X"09":TAB
                   MOVE    X"09"       TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    WK-I2 (1:WK-I2-LEN) TO POT1-REC (P:WK-I2-LEN)
                   ADD     WK-I2-LEN   TO      P

                   MOVE    X"09"       TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    WK-I3 (1:WK-I3-LEN) TO POT1-REC (P:WK-I3-LEN)
                   ADD     WK-I3-LEN   TO      P

                   MOVE    X"09"       TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    WK-I4 (1:WK-I4-LEN) TO POT1-REC (P:WK-I4-LEN)
                   ADD     WK-I4-LEN   TO      P

                   MOVE    X"09"       TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    WK-I5 (1:WK-I5-LEN) TO POT1-REC (P:WK-I5-LEN)
                   ADD     WK-I5-LEN   TO      P

                   MOVE    X"09"       TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   IF      WK-I6-LEN   =       ZERO
                           CONTINUE
                   ELSE
                           MOVE    WK-I6 (1:WK-I6-LEN) TO 
                                   POT1-REC (P:WK-I6-LEN)
                           ADD     WK-I6-LEN   TO      P
                   END-IF

                   MOVE    X"09"       TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   IF      WK-I7-LEN   =       ZERO
                           CONTINUE
                   ELSE
                           MOVE    WK-I7 (1:WK-I7-LEN) TO 
                                   POT1-REC (P:WK-I7-LEN)
                           ADD     WK-I7-LEN   TO      P
                   END-IF

                   MOVE    X"09"       TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    WK-I8 (1:WK-I8-LEN) TO POT1-REC (P:WK-I8-LEN)
                   ADD     WK-I8-LEN   TO      P

      *             MOVE    X"09"       TO      POT1-REC (P:1)
      *             ADD     1           TO      P

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF
           .
       S034-EX.
           EXIT.

      *    *** READ PIN2
       S035-10.

           READ    PIN2-F
               AT END
                   MOVE    HIGH-VALUE  TO      WK-PIN2-EOF
               NOT AT END
                   MOVE    SPACE       TO      WK-I1
                                               WK-I2
                                               WK-I3
                                               WK-I4
                                               WK-I5
                                               WK-I6
                   MOVE    ZERO        TO      WK-I1-LEN
                                               WK-I2-LEN
                                               WK-I3-LEN
                                               WK-I4-LEN
                                               WK-I5-LEN
                                               WK-I6-LEN

                    UNSTRING PIN2-REC
                        DELIMITED BY X'09'
                      OR '<div class="l-box"><div class="l-rank-box">'
                        OR '<span>'
                        OR '</span>'
                        OR '</div>'
                        INTO
                            WK-I1 COUNT WK-I1-LEN
                            WK-I2 COUNT WK-I2-LEN
                            WK-I3 COUNT WK-I3-LEN
                            WK-I4 COUNT WK-I4-LEN
                            WK-I5 COUNT WK-I5-LEN
                            WK-I6 COUNT WK-I6-LEN
                    END-UNSTRING
           IF WK-PIN2-CNT < 10
              DISPLAY WK-PIN2-CNT
                      " WK-I3=" WK-I3 (1:10)
                      " WK-I4=" WK-I4 (1:10)
                      " WK-I5=" WK-I5 (1:10)
                      " AAA"
           END-IF

                   ADD     1           TO      WK-PIN2-CNT
           END-READ
           .
       S035-EX.
           EXIT.

      *    *** TBL04 SET
       S036-10.

           ADD     1           TO      I
           IF      I           >       400
                   DISPLAY WK-PGM-NAME " TBL08 OVER I=" I
                   STOP    RUN
           END-IF

           MOVE    PIN2-REC    TO      TBL08-ITEM1 (I)
           MOVE    WK-PIN2-LEN TO      TBL08-ITEM1-LEN (I)
           MOVE    I           TO      I-MAX
           .
       S036-EX.
           EXIT.

      *    *** READ PIN3
       S040-10.

           READ    PIN3-F
               AT END
                   MOVE    HIGH-VALUE  TO      WK-PIN3-EOF
               NOT AT END
                   ADD     1           TO      WK-PIN3-CNT
           END-READ
           .
       S040-EX.
           EXIT.

      *    *** TBL02 SET
       S042-10.

           ADD     1           TO      J
           IF      J           >       15000
                   DISPLAY WK-PGM-NAME " TBL02 OVER J=" J
                   STOP    RUN
           END-IF

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-IMG
           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-IMG-LEN

           UNSTRING PIN3-REC
                    DELIMITED BY " ,"
                    INTO
                    WK-ITEM1     COUNT WK-ITEM1-LEN
                    WK-ITEM2     COUNT WK-ITEM2-LEN
                    WK-IMG       COUNT WK-IMG-LEN

           PERFORM VARYING J3 FROM 1 BY 1
                   UNTIL J3 > J

               IF      WK-ITEM1 =          TBL02-ITEM1     (J3)
                   ADD     -1          TO      J
                   EXIT    PERFORM
               END-IF

               IF      J3  =  J
                   MOVE    WK-ITEM1    TO      TBL02-ITEM1     (J)
                   MOVE    WK-ITEM1-LEN TO     TBL02-ITEM1-LEN (J)
                   MOVE    WK-IMG      TO      TBL02-IMG       (J)
                   MOVE    WK-IMG-LEN  TO      TBL02-IMG-LEN   (J)
               END-IF
           END-PERFORM

           MOVE    J           TO      J-MAX
           .
       S042-EX.
           EXIT.

      *    *** 0-255 WRITE POT1
       S100-10.

           PERFORM VARYING I FROM 1 BY 1
                   UNTIL   I > 256
                   compute PIC-Halfword = I - 1
                   MOVE    SPACE       TO      POT1-REC
      *             MOVE    PIC-X       TO      POT1-I1 (1)
      *             MOVE    X"0D"       TO      POT1-I1 (2)
      *             MOVE    X"0A"       TO      POT1-I1 (3)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   MOVE    "P"         TO      WFD-ID
                   MOVE    I           TO      WFD-SEQ
                   MOVE    2           TO      WFD-SU
                   MOVE    "M"         TO      WFD-TYPE
                   MOVE    "      "    TO      WFD-ITEM
                   CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                               POT1-REC
           END-PERFORM

      *     MOVE    "あいうえお" TO       PIN1-KANJI
      *     WRITE   POT1-REC    FROM      PIN1-REC
      *     WRITE   POT1-REC    FROM      PIN1-REC
      *     ADD     1           TO        WK-POT1-CNT
      *

      *     PERFORM S100        THRU      S100-EX
           .
       S100-EX.
           EXIT.

      *    *** WRITE POT1
       S110-10.

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S110-EX.
           EXIT.

      *    *** WRITE POT1
       S120-10.

           MOVE    SPACE       TO      WK-ITEM1

           MOVE    ZERO        TO      WK-ITEM1-LEN

           UNSTRING PIN1-REC
                    DELIMITED BY ","
                    INTO
                    WK-ITEM1     COUNT WK-ITEM1-LEN

           WRITE   POT1-REC    FROM    WK-ITEM1
           ADD     1           TO      WK-POT1-CNT
           .
       S120-EX.
           EXIT.

      *    *** WRITE POT1
       S130-10.

           MOVE    SPACE       TO      WK-ITEM1
           MOVE    ZERO        TO      WK-ITEM1-LEN

           UNSTRING PIN1-REC
                    DELIMITED BY ","
                    INTO
                    WK-ITEM1     COUNT WK-ITEM1-LEN

           MOVE    "N"         TO      SW-SEARCH
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > I-MAX

                   IF      TBL01-ITEM1 (I)  (1:WK-ITEM1-LEN)
                       =   WK-ITEM1 (1:WK-ITEM1-LEN)
                           MOVE    "Y"         TO      SW-SEARCH
                       IF      TBL01-WRITE (I) =   ZERO

                               WRITE   POT1-REC    FROM    PIN1-REC
                               ADD     1           TO      WK-POT1-CNT
                               MOVE    1           TO    TBL01-WRITE (I)
                               MOVE    PIN1-REC    TO      TBL01-REC (I)
                       ELSE
                           IF      PIN1-REC (1:WK-PIN1-LEN)
                                 = TBL01-REC (I) (1:WK-PIN1-LEN)
                                   CONTINUE
                           ELSE
                               WRITE   POT2-REC    FROM    PIN1-REC
                               ADD     1           TO      WK-POT2-CNT
                           END-IF
                       END-IF
                       EXIT    PERFORM
                   END-IF

                   IF      I           =       I-MAX
      *                 IF      TBL01-WRITE (I) =   ZERO

                               WRITE   POT1-REC    FROM    PIN1-REC
                               ADD     1           TO      WK-POT1-CNT
      *                 END-IF
                   END-IF
           END-PERFORM

           .
       S130-EX.
           EXIT.

      *    *** WRITE POT1
       S140-10.

           MOVE    SPACE       TO      WK-ITEM1X
           MOVE    ZERO        TO      WK-ITEM1X-LEN

           UNSTRING PIN1-REC
                    DELIMITED BY ","
                    INTO
                    WK-ITEM1X     COUNT WK-ITEM1X-LEN

           PERFORM VARYING J FROM 1 BY 1
                   UNTIL J > J-MAX

                   IF      TBL02-ITEM1 (J)  (1:WK-ITEM1X-LEN)
                       =   WK-ITEM1X (1:WK-ITEM1X-LEN)

                           MOVE    SPACE       TO      POT1-REC

                           MOVE    "1"         TO      TBL02-SET (J)
                           MOVE    1           TO      P
                           MOVE    WK-ITEM1X (1:WK-ITEM1X-LEN) TO
                                   POT1-REC (P:WK-ITEM1X-LEN)
                           ADD     WK-ITEM1X-LEN TO    P

                           MOVE    ","         TO      POT1-REC (P:1)
                           ADD     1           TO      P

                           MOVE    TBL02-IMG-LEN (J) TO    L
                           MOVE    TBL02-IMG (J) (1:L) TO
                                   POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    ZERO        TO      WK-KANMA
                           PERFORM VARYING J2 FROM 1 BY 1
                                   UNTIL J2 > WK-PIN1-LEN
                               IF      PIN1-REC (J2:1) = ","
                                   ADD     1           TO      WK-KANMA
                               END-IF

                               IF      WK-KANMA > 1
                                       MOVE PIN1-REC (J2:1) TO
                                            POT1-REC (P:1)
                                       ADD     1       TO      P
                               END-IF
                           END-PERFORM

                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                                                       WK-HIT
                           EXIT    PERFORM
                   ELSE
                           CONTINUE
                   END-IF

                   IF      J           =       J-MAX
                           WRITE   POT1-REC    FROM    PIN1-REC
                           ADD     1           TO      WK-POT1-CNT
                   END-IF
           END-PERFORM

           .
       S140-EX.
           EXIT.

      *    *** WRITE IMG 追加分
       S150-10.

           PERFORM VARYING J FROM 1 BY 1
                   UNTIL J > J-MAX
                   IF      TBL02-SET (J) NOT = "1"
                           MOVE    SPACE       TO      POT2-REC

                           MOVE    1           TO      P
                           MOVE    TBL02-ITEM1-LEN (J) TO L
                           MOVE    TBL02-ITEM1 (J) TO  POT2-REC (P:L)
                           ADD     L           TO      P

                           MOVE    ","         TO      POT2-REC (P:1)
                           ADD     1           TO      P

                           MOVE    TBL02-IMG-LEN (J) TO L
                           MOVE    TBL02-IMG (J) TO    POT2-REC (P:L)
                           ADD     L           TO      P

                           MOVE    ","         TO      POT2-REC (P:1)
                           ADD     1           TO      P

                           WRITE   POT2-REC
                           ADD     1           TO      WK-POT2-CNT
                   END-IF
           END-PERFORM
           .
       S150-EX.
           EXIT.

       S160-10.

           IF      PIN1-REC (22:2) = " 0"
                OR PIN1-REC (22:2) = "05"
                OR PIN1-REC (22:2) = "20"
                OR PIN1-REC (22:2) = "5C"
                OR PIN1-REC (24:2) = " 0"
                OR PIN1-REC (24:2) = "05"
                OR PIN1-REC (24:2) = "20"
                OR PIN1-REC (24:2) = "5C"
                OR PIN1-REC (26:2) = " 0"
                OR PIN1-REC (26:2) = "05"
                OR PIN1-REC (26:2) = "20"
                OR PIN1-REC (26:2) = "5C"
                   DISPLAY "WK-PIN1-CNT=" WK-PIN1-CNT 
                           " PIN1-REC (22:6)=" PIN1-REC (22:6)
           END-IF

           MOVE    PIN1-REC (22:2) TO  POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    PIN1-REC (24:2) TO  POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    PIN1-REC (26:2) TO  POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S160-EX.
           EXIT.

       S170-10.

           MOVE    "CHANGE"    TO      WDE05-ID
           MOVE    WK-HENKAN   TO      WDE05-HENKAN
           MOVE    WK-MODE     TO      WDE05-MODE
           MOVE    100         TO      WDE05-BUF1-LEN
           MOVE    WK-PIN1-CNT TO      WDE05-BUF1-CNT
      *    *** 漢字 ＵＴＦ８＝＞ＳＪＩＳに変換
      *     CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
      *                                 WK-DISPLAY1
      *                                 WK-DISPLAY2
      *     CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
      *                                 PIN1-REC
      *                                 WK-DISPLAY2

           CALL    "COBDUMP"   USING   WK-DISPLAY3
           DISPLAY WK-DISPLAY3

           CALL    "COBDUMP"   USING   WK-DISPLAY3-41
           DISPLAY WK-DISPLAY3-41

           CALL    "COBDUMP"   USING   WK-DISPLAY3-43
           DISPLAY WK-DISPLAY3-43
           .
       S170-EX.
           EXIT.

      *    *** DISPLAY CHECK SJIS FILEDUMP
       S180-10.

           MOVE    "X"         TO      WFD-ID
           MOVE    1           TO      WFD-SEQ
           MOVE    "SJIS"      TO      WFD-KANJI
           MOVE    "WK-ITEM1-1" TO     WFD-ITEM
           MOVE    "WK-ITEM1-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3 (1:38)

           MOVE    "X"         TO      WFD-ID
           MOVE    2           TO      WFD-SEQ
           MOVE    "SJIS"      TO      WFD-KANJI
           MOVE    "WK-ITEM2-1" TO     WFD-ITEM
           MOVE    "WK-ITEM2-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3 (1:39)

           MOVE    "X"         TO      WFD-ID
           MOVE    3           TO      WFD-SEQ
           MOVE    "SJIS"      TO      WFD-KANJI
           MOVE    "WK-ITEM3-1" TO     WFD-ITEM
           MOVE    "WK-ITEM3-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3 (1:40)

      *    *** X:100バイトを超える項目出力しても、１００まで出力
           MOVE    "X"         TO      WFD-ID
           MOVE    4           TO      WFD-SEQ
           MOVE    "SJIS"      TO      WFD-KANJI
           MOVE    "WK-ITEM4-1" TO     WFD-ITEM
           MOVE    "WK-ITEM4-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3 (1:101)

      *    *** P:指定したバイト全部出力、レコード出力向き、長い時(P:L)で
      *    *** 調整する
           MOVE    "P"         TO      WFD-ID
           MOVE    5           TO      WFD-SEQ
           MOVE    "SJIS"      TO      WFD-KANJI
           MOVE    "WK-ITEM5-1" TO     WFD-ITEM
           MOVE    "WK-ITEM5-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3 (1:198)

           MOVE    "P"         TO      WFD-ID
           MOVE    6           TO      WFD-SEQ
           MOVE    "SJIS"      TO      WFD-KANJI
           MOVE    "WK-ITEM6-1" TO     WFD-ITEM
           MOVE    "WK-ITEM6-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3 (1:199)

           MOVE    "P"         TO      WFD-ID
           MOVE    7          TO      WFD-SEQ
           MOVE    "SJIS"      TO      WFD-KANJI
           MOVE    "WK-ITEM7-1" TO     WFD-ITEM
           MOVE    "WK-ITEM7-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3 (1:200)

           MOVE    "P"         TO      WFD-ID
           MOVE    8           TO      WFD-SEQ
           MOVE    "SJIS"      TO      WFD-KANJI
           MOVE    "WK-ITEM8-1" TO     WFD-ITEM
           MOVE    "WK-ITEM8-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3 (1:201)
           .
       S180-EX.
           EXIT.

      *    *** DISPLAY CHECK UTF8 FILEDUMP
       S181-10.


           MOVE    "X"         TO      WFD-ID
           MOVE    1           TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "WK-ITEM1-1" TO     WFD-ITEM
           MOVE    "WK-ITEM1-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3U (1:38)

           MOVE    "X"         TO      WFD-ID
           MOVE    2           TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "WK-ITEM2-1" TO     WFD-ITEM
           MOVE    "WK-ITEM2-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3U (1:39)

           MOVE    "X"         TO      WFD-ID
           MOVE    3           TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "WK-ITEM3-1" TO     WFD-ITEM
           MOVE    "WK-ITEM3-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3U (1:40)

           MOVE    "X"         TO      WFD-ID
           MOVE    4           TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "WK-ITEM4-1" TO     WFD-ITEM
           MOVE    "WK-ITEM4-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3U (1:101)

           MOVE    "P"         TO      WFD-ID
           MOVE    5           TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "WK-ITEM5-1" TO     WFD-ITEM
           MOVE    "WK-ITEM5-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3U (1:198)

           MOVE    "P"         TO      WFD-ID
           MOVE    6           TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "WK-ITEM6-1" TO     WFD-ITEM
           MOVE    "WK-ITEM6-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3U (1:199)

           MOVE    "P"         TO      WFD-ID
           MOVE    7          TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "WK-ITEM7-1" TO     WFD-ITEM
           MOVE    "WK-ITEM7-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3U (1:200)

           MOVE    "P"         TO      WFD-ID
           MOVE    8           TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "WK-ITEM8-1" TO     WFD-ITEM
           MOVE    "WK-ITEM8-2" TO     WFD-ITEM2
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-DISPLAY3U (1:201)
           .
       S181-EX.
           EXIT.

      *    *** DISPLAY CHECK SJIS COBDUMP
       S182-10.

           CALL    "COBDUMP"   USING   WK-DISPLAY3 (1:15)

           CALL    "COBDUMP"   USING   WK-DISPLAY3 (1:16)

           CALL    "COBDUMP"   USING   WK-DISPLAY3 (1:17)

           CALL    "COBDUMP"   USING   WK-DISPLAY3 (1:18)

           CALL    "COBDUMP"   USING   WK-DISPLAY3 (1:31)

           CALL    "COBDUMP"   USING   WK-DISPLAY3 (1:32)

           CALL    "COBDUMP"   USING   WK-DISPLAY3 (1:33)

           CALL    "COBDUMP"   USING   WK-DISPLAY3 (1:34)
           .
       S182-EX.
           EXIT.

       S190-10.

           UNSTRING PIN1-REC
                    DELIMITED BY " url : /watch?v=" OR " ," OR "&pp"
                               OR "&list" OR "&start"
                    INTO
                    WK-ITEM1     COUNT WK-ITEM1-LEN
                    WK-ITEM2     COUNT WK-ITEM2-LEN
                    WK-IMG       COUNT WK-IMG-LEN

      *     DISPLAY PIN1-REC (1:80)
      *     DISPLAY WK-ITEM1 (1:80)
           WRITE   POT1-REC    FROM    WK-ITEM2
           ADD     1           TO      WK-POT1-CNT
           .
       S190-EX.
           EXIT.

       S200-10.

           MOVE    "N"         TO      SW-SET
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > I-MAX

               PERFORM VARYING I2 FROM 1 BY 1
                       UNTIL I2 > WK-PIN1-LEN
                          OR SW-SET = "Y"

                   IF      TBL03-ITEM1 (I) (1:11)  = PIN1-REC (I2:11)
                           ADD     1           TO      TBL03-SET (I)
                           MOVE    "Y"         TO      SW-SET
                           ADD     1           TO      J
                           DISPLAY J  " " TBL03-ITEM1 (I) (1:11)
                   END-IF
               END-PERFORM
           END-PERFORM
           .
       S200-EX.
           EXIT.

       S210-10.

           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > I-MAX
                   IF      TBL03-SET (I) = ZERO
                           WRITE   POT1-REC    FROM    TBL03-ITEM1 (I)
                           ADD     1           TO      WK-POT1-CNT
                   END-IF
           END-PERFORM
           .
       S210-EX.
           EXIT.

       S220-10.

           EVALUATE TRUE
               WHEN WK-PIN1-LEN = ZERO
                   MOVE    SPACE       TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

      *    *** ジャパリ
      *         WHEN PIN1-REC (1:12) = X"E382B8E383A3E38391E383AA"
      *             MOVE    SPACE       TO      POT1-REC
      *             WRITE   POT1-REC
      *             ADD     1           TO      WK-POT1-CNT

               WHEN OTHER
                   IF      PIN1-REC (WK-PIN1-LEN:1) = ","
                           CONTINUE
                   ELSE
                           MOVE    " ,"         TO
                                   PIN1-REC (WK-PIN1-LEN + 1:2)
                   END-IF
                   WRITE   POT1-REC    FROM    PIN1-REC
                   ADD     1           TO      WK-POT1-CNT

           END-EVALUATE
           .
       S220-EX.
           EXIT.

       S230-10.

           UNSTRING PIN1-REC
                    DELIMITED BY "," OR SPACE
                    INTO
                    WK-ITEM1     COUNT WK-ITEM1-LEN
                    WK-ITEM2     COUNT WK-ITEM2-LEN
           IF WK-PIN1-CNT = 1
              DISPLAY "WK-ITEM2=" WK-ITEM2 " WK-ITEM2-LEN=" WK-ITEM2-LEN
           END-IF

           MOVE    WK-ITEM1    TO      POT1-REC
           COMPUTE P = WK-ITEM1-LEN + 1

           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    WK-ITEM2    TO      POT1-REC (P:WK-ITEM2-LEN)
           ADD     WK-ITEM2-LEN TO     P

           MOVE    " ,"        TO      POT1-REC (P:2)
           ADD     2           TO      P

           MOVE    WK-ITEM2    TO      POT1-REC (P:32)
           ADD     32          TO      P

           MOVE    "_img"      TO      POT1-REC (P:4)
           ADD     4           TO      P

           COMPUTE L = WK-ITEM2-LEN - 32
           MOVE    WK-ITEM2 (33:L) TO  POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    " ,"        TO      POT1-REC (P:2)
           ADD     2           TO      P

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S230-EX.
           EXIT.

       S240-10.

           CALL   "CBL_CHANGE_DIR" USING WK-SEIYU

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " CALL SYSTEM RETURN-CODE ERROR="
           END-IF

           CALL    "SYSTEM"    USING   "DIR *.jpg > TEST01.DIR.txt"

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                           " CALL SYSTEM DIR RETURN-CODE ERROR="
           END-IF

           .
       S240-EX.
           EXIT.

       S250-10.

           MOVE    "TEST134 "  TO      POT1-REC
           MOVE    PIN1-REC (37:) TO   POT1-REC (10:)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S250-EX.
           EXIT.

       S260-10.

           MOVE    X"E382A1"   TO      WK-HEX12
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL WK-HEX12 > X"E383B6"
      *    *** ダ
             IF      WK-HEX12 = X"E382C0"
                     MOVE    X"E38380"   TO      WK-HEX12
                     DISPLAY "ダダダダ"
             END-IF

      *       MOVE    "X"         TO      WFD-ID
      *       MOVE    "UTF8"      TO      WFD-KANJI
      *       MOVE    "HEX2"      TO      WFD-ITEM
      *       MOVE    WK-HEX1-SU  TO      WFD-SEQ
      *       CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                   WK-HEX1

      *    *** カタカナ側
             IF    ( WK-HEX12 >= X"E38380" AND <= X"E3839F" )

                     COMPUTE WK-HEX2-SU = WK-HEX1-SU - 480
             ELSE
                     COMPUTE WK-HEX2-SU = WK-HEX1-SU - 288
             END-IF

           

             MOVE    01          TO      WFD-SU
             MOVE    "X"         TO      WFD-ID
      *    *** UTF8 指定しないとSJISが既定値のため、変換してしまう
             MOVE    "UTF8"      TO      WFD-KANJI
             MOVE    "KANA"      TO      WFD-ITEM
             MOVE    WK-HEX1-SU  TO      WFD-SEQ
             CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                         WK-HEX12
      *       ADD 1 TO WK-HEX1-SU

             MOVE    01          TO      WFD-SU
             MOVE    "X"         TO      WFD-ID
             MOVE    "UTF8"      TO      WFD-KANJI
             MOVE    "HIRA"      TO      WFD-ITEM
             COMPUTE WFD-SEQ = WK-HEX1-SU - WK-HEX2-SU
             CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                         WK-HEX22

             MOVE    02          TO      WFD-SU
             MOVE    "X"         TO      WFD-ID
             MOVE    "UTF8"      TO      WFD-KANJI
             MOVE    "DISP"      TO      WFD-ITEM
             MOVE    I           TO      WFD-SEQ
             MOVE    WK-HEX12    TO      WK-DISP-KANA
             MOVE    WK-HEX22    TO      WK-DISP-HIRA
             COMPUTE WK-DISP-SA = WK-HEX1-SU - WK-HEX2-SU
             CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                         WK-DISP
             ADD 1 TO WK-HEX1-SU
           END-PERFORM
           .
       S260-EX.
           EXIT.

       S270-10.

             MOVE    "P"         TO      WFD-ID
             MOVE    "M"         TO      WFD-TYPE
             MOVE    WK-PIN1-CNT TO      WFD-SEQ
             CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                         PIN1-REC (1:100)
           MOVE    PIN1-REC    TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S270-EX.
           EXIT.

       S280-10.

           ADD     1           TO      I
           IF      I           >       83
                   DISPLAY WK-PGM-NAME " PIN1 TBL01 OVER I=" I
                   STOP    RUN
           END-IF

           MOVE    PIN1-REC (22:6) TO  TBL06-HIRA (I)
           MOVE    I           TO      I-MAX
           .
       S280-EX.
           EXIT.

       S282-10.

           ADD     1           TO      I
           IF      I           >       86
                   DISPLAY WK-PGM-NAME " PIN2 TBL06 OVER I=" I
                   STOP    RUN
           END-IF

           MOVE    PIN2-REC (22:6) TO  TBL06-KATA (I)
           MOVE    I           TO      I-MAX
           .
       S282-EX.
           EXIT.

       S284-10.

           PERFORM VARYING I FROM  1 BY 1
      *             UNTIL I > 83
                   UNTIL I > 86

                   IF  I > 83
                       MOVE    "E3"        TO      WK-UTF8-1 (2:2)
                       MOVE    "80"        TO      WK-UTF8-1 (5:2)
                       MOVE    "80"        TO      WK-UTF8-1 (8:2)
                   ELSE
                       MOVE    TBL06-HIRA (I) (1:2) TO WK-UTF8-1 (2:2)
                       MOVE    TBL06-HIRA (I) (3:2) TO WK-UTF8-1 (5:2)
                       MOVE    TBL06-HIRA (I) (5:2) TO WK-UTF8-1 (8:2)
                   END-IF
                   CALL    "DECODE02"  USING   WK-UTF8-1
                                               WK-BUF1-L
                                               WK-UTF8-2
                                               WK-BUF2-L
                   MOVE    WK-UTF8-2 TO        WK-HEX12

                   MOVE    TBL06-KATA (I) (1:2) TO WK-UTF8-1 (2:2)
                   MOVE    TBL06-KATA (I) (3:2) TO WK-UTF8-1 (5:2)
                   MOVE    TBL06-KATA (I) (5:2) TO WK-UTF8-1 (8:2)
                   CALL    "DECODE02"  USING   WK-UTF8-1
                                               WK-BUF1-L
                                               WK-UTF8-2
                                               WK-BUF2-L
                   MOVE    WK-UTF8-2 TO        WK-HEX22

                   COMPUTE TBL06-SA-SU (I) = WK-HEX2-SU - WK-HEX1-SU

      *             MOVE    "X"         TO      WFD-ID
      *             MOVE    TBL06-SA-SU (I) TO  WFD-SEQ
      *             CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                         WK-HEX12

      *             MOVE    "X"         TO      WFD-ID
      *             MOVE    TBL06-SA-SU (I) TO  WFD-SEQ
      *             CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                         WK-HEX22

                   IF      WK-HEX22 >= X"E38380" AND <= X"E3839F"

                           COMPUTE WK-HEX3-SU = WK-HEX2-SU - 480
                   ELSE
                           COMPUTE WK-HEX3-SU = WK-HEX2-SU - 288
                   END-IF

      *             MOVE    "X"         TO      WFD-ID
      *             MOVE    TBL06-SA-SU (I) TO  WFD-SEQ
      *             CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                         WK-HEX32

                   MOVE    WK-HEX12    TO      WK-UTF8-3 (1:3)
                   MOVE    WK-HEX22    TO      WK-UTF8-3 (4:3)
                   MOVE    WK-HEX32    TO      WK-UTF8-3 (7:3)
                   MOVE    "X"         TO      WFD-ID
                   MOVE    TBL06-SA-SU (I) TO  WFD-SEQ
                   CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                               WK-UTF8-3
           END-PERFORM
           .
       S284-EX.
           EXIT.

       S290-10.

           UNSTRING PIN1-REC
               DELIMITED BY ","
               INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN

           PERFORM VARYING I FROM 1 BY 3
                   UNTIL I > WK-ITEM1-LEN
                   IF    ( WK-ITEM1 (I:3) >= X"E38181" AND <= X"EFA881")
      *    *** 々
                       OR  WK-ITEM1 (I:3) >= X"E38085"
                           CONTINUE
                   ELSE
                           WRITE   POT1-REC    FROM    WK-ITEM1
                           ADD     1           TO      WK-POT1-CNT

                           MOVE    "X"         TO      WFD-ID
      *                     MOVE    "UTF8"      TO      WFD-KANJI
      *                     MOVE    I           TO      WFD-SEQ
                           MOVE    WK-PIN1-CNT  TO      WFD-SEQ
                           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                               WK-ITEM1 (1:WK-ITEM1-LEN)
                           MOVE    WK-ITEM1-LEN TO     I
                   END-IF
           END-PERFORM
           .
       S290-EX.
           EXIT.

       S300-10.

           MOVE    ZERO        TO      P
           MOVE    SPACE       TO      WK-POT1-REC
           IF      PIN2-REC (WK-PIN2-LEN - 2:3) = ", ,"
                   WRITE   POT1-REC    FROM    PIN2-REC
                   ADD     1           TO      WK-POT1-CNT
           ELSE
      *        MOVE    "N"         TO      SW-SPACE
               PERFORM VARYING I2 FROM 1 BY 1
                   UNTIL I2 > WK-PIN2-LEN
                   IF      PIN2-REC (I2:1) = SPACE
                           IF      WK-POT1-REC (1:1) NOT = SPACE
      *    *** ひらがなセット
                               PERFORM S310-10     THRU    S310-EX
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
                   DISPLAY WK-PIN2-CNT " " WK-PIN2-LEN
                           " I2=" I2 " I3=" I3 " P= P"
               END-PERFORM
           END-IF

           IF      WK-POT1-REC (1:1) NOT = SPACE
      *    *** ひらがなセット
                   PERFORM S310-10     THRU    S310-EX
                   WRITE   POT1-REC    FROM    WK-POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF
           .
       S300-EX.
           EXIT.

      *    *** ひらがなセット
       S310-10.

           SEARCH ALL TBL07-AREA
               AT  END
                   ADD     1           TO      P
                   MOVE    ", ,"       TO      WK-POT1-REC (P:3)
               WHEN TBL07-NAME(TBL07-IDX) = WK-POT1-REC
                   ADD     1           TO      P
                   MOVE    ","         TO      WK-POT1-REC (P:1)
                   ADD     1           TO      P
                   MOVE    TBL07-HIRA (TBL07-IDX) TO 
                           WK-POT1-REC (P:TBL07-HIRA-LEN (TBL07-IDX))
                   ADD     TBL07-HIRA-LEN (TBL07-IDX) TO P
                   MOVE    ","         TO      WK-POT1-REC (P:1)
           END-SEARCH
           .
       S310-EX.
           EXIT.

      *    *** DEL 作成
       S320-10.

           UNSTRING PIN1-REC
                DELIMITED BY ","
                INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
           END-UNSTRING

           MOVE    SPACE       TO      POT1-REC
           MOVE    'DEL "youtube.' TO  POT1-REC (1:13)
           MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) 
                               TO      POT1-REC (14:WK-ITEM1-LEN)
           MOVE    '.html"'    TO      POT1-REC (WK-ITEM1-LEN + 14:6)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S320-EX.
           EXIT.

      *    *** TEST68 タイトル抽出
       S330-10.

           IF      PIN1-REC (1:6) =    "TEST68"
                   MOVE    SPACE       TO      POT1-REC
                   COMPUTE L = WK-PIN1-LEN - 7
                   MOVE    PIN1-REC (8:L) TO   POT1-REC (1:L)
                   MOVE    ','         TO      POT1-REC (L + 1:1)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF
          .
       S330-EX.
           EXIT.

      *    *** TEST69.POT3 ITEM5 抽出
       S340-10.

           UNSTRING PIN1-REC
                DELIMITED BY " ,"
                INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN
           END-UNSTRING

           UNSTRING WK-ITEM5
                DELIMITED BY "&list"
                INTO
                   WK-ITEM51 COUNT WK-ITEM51-LEN
           END-UNSTRING

           MOVE    SPACE       TO      POT1-REC
           MOVE    WK-ITEM51-LEN TO    L
           MOVE    WK-ITEM51 (1:L) TO  POT1-REC (1:L)
           MOVE    ','         TO      POT1-REC (L + 1:1)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S340-EX.
           EXIT.

      *    *** SJIS チェック
       S350-10.

           MOVE    SPACE       TO      POT1-REC
           MOVE    -2          TO      I2

           PERFORM VARYING I FROM 1 BY 1
                   UNTIL   I > 256

                   COMPUTE I2 = I2 + 3
                   COMPUTE PIC-HALFWORD = I
                   MOVE    X"7C"       TO      PIC-X
                   MOVE    PIC-X       TO      POT1-I1 (I2)
                   MOVE    X"82"       TO      POT1-I1 (I2 + 1)
                   MOVE    X"A0"       TO      POT1-I1 (I2 + 2)

                   ADD     1           TO      I
                   COMPUTE I2 = I2 + 3
                   COMPUTE PIC-HALFWORD = I
                   MOVE    X"7C"       TO      PIC-X
                   MOVE    PIC-X       TO      POT1-I1 (I2)
                   MOVE    X"82"       TO      POT1-I1 (I2 + 1)
                   MOVE    X"A2"       TO      POT1-I1 (I2 + 2)

                   ADD     1           TO      I
                   COMPUTE I2 = I2 + 3
                   COMPUTE PIC-HALFWORD = I
                   MOVE    X"7C"       TO      PIC-X
                   MOVE    PIC-X       TO      POT1-I1 (I2)
                   MOVE    X"82"       TO      POT1-I1 (I2 + 1)
                   MOVE    X"A4"       TO      POT1-I1 (I2 + 2)

                   ADD     1           TO      I
                   COMPUTE I2 = I2 + 3
                   COMPUTE PIC-HALFWORD = I
                   MOVE    X"7C"       TO      PIC-X
                   MOVE    PIC-X       TO      POT1-I1 (I2)
                   MOVE    X"82"       TO      POT1-I1 (I2 + 1)
                   MOVE    X"A6"       TO      POT1-I1 (I2 + 2)

                   ADD     1           TO      I
                   COMPUTE I2 = I2 + 3
                   COMPUTE PIC-HALFWORD = I
                   MOVE    X"7C"       TO      PIC-X
                   MOVE    PIC-X       TO      POT1-I1 (I2)
                   MOVE    X"82"       TO      POT1-I1 (I2 + 1)
                   MOVE    X"A8"       TO      POT1-I1 (I2 + 2)
      *             WRITE   POT1-REC
      *             ADD     1           TO      WK-POT1-CNT
           END-PERFORM

                   MOVE    "P"         TO      WFD-ID
                   MOVE    I           TO      WFD-SEQ
                   MOVE    1           TO      WFD-SU
                   MOVE    "M"         TO      WFD-TYPE
                   MOVE    "SJIS"      TO      WFD-KANJI
                   CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                               POT1-REC
           .
       S350-EX.
           EXIT.

       S360-10.

           UNSTRING PIN1-REC
               DELIMITED BY "youtube." OR ".html"
               INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN

           MOVE    SPACE       TO      POT1-REC
           MOVE    WK-ITEM2    TO      POT1-REC (1:WK-ITEM2-LEN)
           MOVE    ","         TO      POT1-REC (WK-ITEM2-LEN + 1:1)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S360-EX.

       S370-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5
                                       WK-ITEM6
                                       WK-ITEM7
                                       WK-ITEM8
                                       WK-ITEM9
                                       WK-ITEM10
                                       WK-ITEM11
                                       WK-ITEM12
                                       WK-ITEM13
                                       WK-ITEM14
                                       WK-ITEM15

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN
                                       WK-ITEM6-LEN
                                       WK-ITEM7-LEN
                                       WK-ITEM8-LEN
                                       WK-ITEM9-LEN
                                       WK-ITEM10-LEN
                                       WK-ITEM11-LEN
                                       WK-ITEM12-LEN
                                       WK-ITEM13-LEN
                                       WK-ITEM14-LEN
                                       WK-ITEM15-LEN

           UNSTRING PIN1-REC
                   DELIMITED BY '"' OR "#" OR "<" OR ">"
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN
                   WK-ITEM6 COUNT WK-ITEM6-LEN
                   WK-ITEM7 COUNT WK-ITEM7-LEN
                   WK-ITEM8 COUNT WK-ITEM8-LEN
                   WK-ITEM9 COUNT WK-ITEM9-LEN
                   WK-ITEM10 COUNT WK-ITEM10-LEN
                   WK-ITEM11 COUNT WK-ITEM11-LEN
                   WK-ITEM12 COUNT WK-ITEM12-LEN
                   WK-ITEM13 COUNT WK-ITEM13-LEN
                   WK-ITEM14 COUNT WK-ITEM14-LEN
                   WK-ITEM15 COUNT WK-ITEM15-LEN
           END-UNSTRING

           MOVE    "X"         TO      WFD-ID
           MOVE    WK-PIN1-CNT TO      WFD-SEQ
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM1 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM1(1:WK-ITEM1-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM2 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM2(1:WK-ITEM2-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM3 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM3(1:WK-ITEM3-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM4 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM4(1:WK-ITEM4-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM5 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM5(1:WK-ITEM5-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM6 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM6(1:WK-ITEM6-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM7 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM7(1:WK-ITEM7-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM8 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM8(1:WK-ITEM8-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM9 "    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM9(1:WK-ITEM9-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM10"    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM10(1:WK-ITEM10-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM11"    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM11(1:WK-ITEM11-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM12"    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM12(1:WK-ITEM12-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM13"    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM13(1:WK-ITEM13-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM14"    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM14(1:WK-ITEM14-LEN)

           MOVE    "X"         TO      WFD-ID
           MOVE    "UTF8"      TO      WFD-KANJI
           MOVE    "ITEM15"    TO      WFD-ITEM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       WK-ITEM15(1:WK-ITEM15-LEN)

           .
       S370-EX.

       S380-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
           UNSTRING PIN1-REC
                   DELIMITED BY " ," OR "," 
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
           END-UNSTRING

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

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN

           UNSTRING WK-ITEM21
                   DELIMITED BY '/' OR SPACE
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN

           MOVE    WK-ITEM5    TO      POT1-REC (P:WK-ITEM5-LEN)
           COMPUTE P = P + WK-ITEM5-LEN
           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           .
       S380-EX.

       S390-10.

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

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN

           UNSTRING WK-ITEM31
                   DELIMITED BY '/' OR SPACE
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN

           MOVE    WK-ITEM4    TO      POT1-REC (P:WK-ITEM4-LEN)
           COMPUTE P = P + WK-ITEM4-LEN
           MOVE    ".jpg,"     TO      POT1-REC (P:5)
           ADD     5           TO      P

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           .
       S390-EX.

       S400-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
           UNSTRING PIN1-REC (37:)
                   DELIMITED BY "-uncensored-leak.jpg" 
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
           END-UNSTRING

           MOVE    "ren "      TO      POT1-REC
           MOVE    PIN1-REC (37:30) TO POT1-REC (5:30)

           MOVE    SPACE       TO      POT1-REC (35:1)

           MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) TO 
                   POT1-REC (36:WK-ITEM1-LEN)
           COMPUTE P = WK-ITEM1-LEN + 36

           MOVE    ".jpg"      TO      POT1-REC (P:4)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           .
       S400-EX.

       S410-10.

           ADD     SUM-A SUM-B TO SUM-DATA
           DISPLAY "ADD      : " SUM-DATA

           SUBTRACT SUM-A FROM SUM-C GIVING SUM-DATA
           DISPLAY "SUBTRACT : " SUM-DATA

           MULTIPLY SUM-A BY SUM-B GIVING SUM-DATA
           DISPLAY "MULTIPLY : " SUM-DATA

           DIVIDE  SUM-A BY SUM-C GIVING SUM-DATA
           DISPLAY "DIVIDE   : " SUM-DATA

           COMPUTE SUM-DATA = ( SUM-A + SUM-B ) / SUM-DATA
           DISPLAY "COMPUTE  : " SUM-DATA
           .
       S410-EX.

       S420-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
           UNSTRING PIN1-REC
                   DELIMITED BY X"09" 
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
           END-UNSTRING

           MOVE    SPACE       TO      POT1-REC
           MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) TO 
                   POT1-REC (1:WK-ITEM1-LEN)
           COMPUTE P = WK-ITEM1-LEN + 1

           MOVE    ","         TO      POT1-REC (P:1)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           .
       S420-EX.

       S430-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
           UNSTRING PIN1-REC
                   DELIMITED BY "," 
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
           END-UNSTRING

           MOVE    SPACE       TO      POT1-REC
           MOVE    WK-ITEM2 (1:WK-ITEM2-LEN) TO 
                   POT1-REC (1:WK-ITEM2-LEN)
           COMPUTE P = WK-ITEM2-LEN + 1

           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) TO 
                   POT1-REC (P:WK-ITEM1-LEN)
           COMPUTE P = P + WK-ITEM1-LEN

           MOVE    " ,"        TO      POT1-REC (P:2)
           ADD     2           TO      P

           IF WK-PIN2-CNT < 10
              DISPLAY WK-PIN2-CNT
                      " WK-I3=" WK-I3 (1:10)
                      " WK-I4=" WK-I4 (1:10)
                      " WK-I5=" WK-I5 (1:10)
                      " BBB"
           END-IF

           MOVE    WK-I3 (1:WK-I3-LEN) TO 
                   POT1-REC (P:WK-I3-LEN)
           COMPUTE P = P + WK-I3-LEN

           MOVE    " ,"        TO      POT1-REC (P:2)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S430-EX.

       S440-10.

           MOVE    "url,filename,mode" TO POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           PERFORM VARYING I FROM 1 BY 1 
                   UNTIL I > 57
                   EVALUATE TRUE

                       WHEN I = 1
                           MOVE    ",NEC_LAVIE_EXCEL.html,w" TO 
                                   PIN1-REC (179:)
                           WRITE   POT1-REC    FROM    PIN1-REC
                           ADD     1           TO      WK-POT1-CNT
                           ADD     20          TO      WK-SU

                       WHEN WK-SU < 100
                           MOVE    "&offset="  TO      PIN1-REC (179:8)
                           MOVE    WK-SU (4:2) TO      PIN1-REC (187:2)
                           MOVE    ",NEC_LAVIE_EXCEL.html,a" TO
                                   PIN1-REC (189:)
                           WRITE   POT1-REC    FROM    PIN1-REC
                           ADD     1           TO      WK-POT1-CNT
                           ADD     20          TO      WK-SU

                       WHEN WK-SU < 1000
                           MOVE    "&offset="  TO      PIN1-REC (179:8)
                           MOVE    WK-SU (3:3) TO      PIN1-REC (187:3)
                           MOVE    ",NEC_LAVIE_EXCEL.html,a" TO
                                   PIN1-REC (190:)
                           WRITE   POT1-REC    FROM    PIN1-REC
                           ADD     1           TO      WK-POT1-CNT
                           ADD     20          TO      WK-SU

                       WHEN WK-SU < 10000
                           MOVE    "&offset="  TO      PIN1-REC (179:8)
                           MOVE    WK-SU (2:4) TO      PIN1-REC (187:4)
                           MOVE    ",NEC_LAVIE_EXCEL.html,a" TO
                                   PIN1-REC (191:)
                           WRITE   POT1-REC    FROM    PIN1-REC
                           ADD     1           TO      WK-POT1-CNT
                           ADD     20          TO      WK-SU
                   END-EVALUATE
           END-PERFORM
      *    *** TEST01.POT1 => fetch_html_list.csv COPY して
      *    *** >Python fetch_html.py で実行
           .
       S440-EX.

       S450-10.

           MOVE    PIN1-REC (84:WK-PIN1-LEN - 83) TO POT1-REC (1:)
           COMPUTE P = WK-PIN1-LEN - 83 + 1

           MOVE    ","         TO      POT1-REC (P:1)
           ADD     1           TO      P

           MOVE    24          TO      L
           MOVE    "https://faq.nec-lavie.jp" TO POT1-REC (P:L)
           ADD     24          TO      P

           MOVE    PIN1-REC (10:72) TO POT1-REC (P:72)
           ADD     72          TO      P

           MOVE    " ,"        TO      POT1-REC (P:2)

      *     WRITE   POT1-REC    FROM   PIN1-REC (84:)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S450-EX.

       S460-10.

           IF      PIN1-REC (1:10) = "Excel 2021"

                   WRITE   POT1-REC    FROM    PIN1-REC
                   ADD     1           TO      WK-POT1-CNT

                   MOVE    SPACE       TO      WK-ITEM1
                                               WK-ITEM2
                                               WK-ITEM3

                   MOVE    ZERO        TO      WK-ITEM1-LEN
                                               WK-ITEM2-LEN
                                               WK-ITEM3-LEN
                   UNSTRING PIN1-REC
                       DELIMITED BY "," 
                       INTO
                           WK-ITEM1 COUNT WK-ITEM1-LEN
                           WK-ITEM2 COUNT WK-ITEM2-LEN
                           WK-ITEM3 COUNT WK-ITEM3-LEN
                   END-UNSTRING
                   ADD     1           TO      I
                   MOVE    WK-ITEM1    TO      TBL08-ITEM1 (I)
                   MOVE    WK-ITEM1-LEN TO     TBL08-ITEM1-LEN (I)
                   MOVE    I           TO      I-MAX

                   WRITE   POT2-REC    FROM    WK-ITEM1
                   ADD     1           TO      WK-POT2-CNT
           ELSE
                   MOVE    "N"         TO      SW-SEARCH
                   PERFORM VARYING J FROM 1 BY 1
                           UNTIL J > I-MAX
                              OR SW-SEARCH = "Y"

                       MOVE    SPACE       TO      WK-ITEM1
                                                   WK-ITEM2
                                                   WK-ITEM3

                       MOVE    ZERO        TO      WK-ITEM1-LEN
                                                   WK-ITEM2-LEN
                                                   WK-ITEM3-LEN
                       UNSTRING PIN1-REC
                           DELIMITED BY "," 
                           INTO
                               WK-ITEM1 COUNT WK-ITEM1-LEN
                               WK-ITEM2 COUNT WK-ITEM2-LEN
                               WK-ITEM3 COUNT WK-ITEM3-LEN
                       END-UNSTRING
                       IF      WK-ITEM1 (9:WK-ITEM1-LEN)
                             = TBL08-ITEM1 (J) (14:WK-ITEM1-LEN) 
                           MOVE    "Y"         TO      SW-SEARCH
                       END-IF
                   END-PERFORM

                   IF      SW-SEARCH   =       "N"
                       WRITE   POT1-REC    FROM    PIN1-REC
                       ADD     1           TO      WK-POT1-CNT

                       WRITE   POT2-REC    FROM    WK-ITEM1
                       ADD     1           TO      WK-POT2-CNT
                   END-IF
           END-IF
           .
       S460-EX.

       S470-10.

           MOVE    SPACE       TO      WK-NAME
           MOVE    ZERO        TO      WK-NAME-LEN
           MOVE    "N"         TO      SW-SET
           PERFORM VARYING I1 FROM 1 BY 1
                   UNTIL I1 > WK-PIN1-LEN
                      OR SW-SET = "Y"
                   IF      PIN1-REC (I1:1) = ","
                       IF      I1          =       1
                           MOVE    1           TO      WK-NAME-LEN
                           MOVE    WK-PIN1-LEN TO      I1
                           MOVE    "Y"         TO      SW-SET
                       ELSE
                           COMPUTE WK-NAME-LEN = I1 - 1
                           MOVE    WK-PIN1-LEN TO      I1
                           MOVE    "Y"         TO      SW-SET
                       END-IF
                   ELSE
                           MOVE    PIN1-REC (I1:1) TO  WK-NAME (I1:1)
                   END-IF
           END-PERFORM

           MOVE    "N"         TO      SW-SEARCH
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > I-MAX
                       OR SW-SEARCH = "Y"
                   IF      WK-PIN1-LEN NOT = ZERO
                       AND PIN1-REC (1:WK-NAME-LEN) = 
                           TBL08-ITEM1 (I) (1:WK-NAME-LEN)
                           MOVE    "Y"         TO      SW-SEARCH
                           MOVE    I           TO      SV-I
                   END-IF
           END-PERFORM

           IF      WK-PIN1-CNT >= 4794 AND <= 4800
                   DISPLAY WK-PIN1-CNT " " SW-SEARCH " " PIN1-REC (1:10)
                           " " WK-NAME (1:10) " " WK-NAME-LEN
           END-IF

           IF      SW-SEARCH   =       "Y"
                   DISPLAY WK-PIN1-CNT " " SW-SEARCH " " PIN1-REC (1:10)
           END-IF
           IF      WK-PIN1-LEN =       ZERO
                   MOVE    "N"         TO      SW-SEARCH
           END-IF

           IF      SW-SEARCH   =       "Y"
                   DISPLAY WK-PIN1-CNT " " SW-SEARCH " " PIN1-REC (1:10)
                           " " WK-NAME (1:10) " " WK-NAME-LEN " AAA"
                   MOVE    SPACE       TO     POT1-REC
                   MOVE    1           TO     P

      *    *** NAME 部分をセット
                   MOVE    WK-NAME-LEN TO     L
                   MOVE    WK-NAME (1:L) TO   POT1-REC (P:L)
                   ADD     L           TO     P

                   MOVE    ","         TO     POT1-REC (P:1)
                   ADD     1           TO     P

      *    *** PIN2 からIMG部分セット
      *    *** NiziU,https://www.nehannn.com/img/group/118/118-0.jpg,1
      *    ***       ***********************************************
      *    *** * 部分をセット
                   COMPUTE P1 = WK-NAME-LEN + 2
                   MOVE    "N"         TO      SW-SET
                   DISPLAY WK-PIN1-CNT " " SW-SEARCH " " PIN1-REC (1:10)
                           " " WK-NAME (1:10) " " WK-NAME-LEN " BBB"
                   PERFORM VARYING I2 FROM P1 BY 1 
                           UNTIL SW-SET = "Y"
                           MOVE    TBL08-ITEM1 (SV-I) (I2:1) TO
                                   POT1-REC (P:1)
                           ADD     1           TO      P
                           IF      TBL08-ITEM1 (SV-I) (I2:5) =   ".jpg,"
                                   MOVE    "jpg ,"     TO
                                           POT1-REC (P:5)
                                   ADD     5           TO      P 
                                   MOVE    "Y"         TO      SW-SET
                           END-IF
                   END-PERFORM
                   DISPLAY WK-PIN1-CNT " " SW-SEARCH " " PIN1-REC (1:10)
                           " " WK-NAME (1:10) " " WK-NAME-LEN " CCC"

      *    *** PIN1 NAME 以降セット
      *    *** NiziU,../YouTube声優/indexNiziUyoutube.html !NiziU ,
      *    ***       **********************************************
      *    *** * 部分をセット
                   COMPUTE P1 = WK-NAME-LEN + 2
                   PERFORM VARYING I2 FROM P1 BY 1
                           UNTIL I2 > WK-PIN1-LEN
                           MOVE    PIN1-REC (I2:1) TO  POT1-REC (P:1)
                           ADD     1           TO      P
                   END-PERFORM

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           ELSE
                   WRITE   POT1-REC    FROM    PIN1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF
           .
       S470-EX.

       S471-10.

           MOVE    "N"         TO      SW-SEARCH
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > I-MAX
                   MOVE    SPACE       TO     POT2-REC
                   MOVE    1           TO     P
                   MOVE    ZERO        TO     WK-KANMA

                   PERFORM VARYING I2 FROM 1 BY 1
                           UNTIL I2 > TBL08-ITEM1-LEN (I)
                           IF      TBL08-ITEM1 (I) (I2:1) = ","
                                   ADD     1           TO      WK-KANMA
                               IF  WK-KANMA = 2
                                   MOVE    " "         TO      POT2-REC 
                                                               (P:1)
                                   ADD     1           TO      P
                               ELSE
                                   MOVE    ","         TO      POT2-REC 
                                                               (P:1)
                                   ADD     1           TO      P
                               END-IF
                           END-IF

                           EVALUATE TRUE
                               WHEN WK-KANMA = ZERO
                                   MOVE    TBL08-ITEM1 (I) (I2:1) TO
                                           POT2-REC (P:1)
                                   ADD     1           TO     P

                               WHEN WK-KANMA = 1
                                   CONTINUE

                               WHEN WK-KANMA = 2
                                   MOVE    TBL08-ITEM1 (I) (I2:1) TO
                                           POT2-REC (P:1)
                                   ADD     1           TO     P
                           END-EVALUATE

                   END-PERFORM

                   IF      TBL08-ITEM1-LEN (I) =       ZERO
      *    *** ジャパリ
                        OR TBL08-ITEM1 (I) (1:12)
                         = X"E382B8E383A3E38391E383AA"
                           CONTINUE
                   ELSE
                           MOVE    " ,"        TO      POT2-REC (P:2)
                           ADD     2           TO      P
                   END-IF

                   WRITE   POT2-REC
                   ADD     1           TO      WK-POT2-CNT
           END-PERFORM
           .
       S471-EX.

      *    *** CLOSE
       S900-10.
           
           CLOSE   PIN1-F
                   PIN2-F
                   PIN3-F
                   POT1-F
                   POT2-F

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

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
