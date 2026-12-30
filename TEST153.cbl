      *    *** MissAV スマホ用にimage 抽出するインプットデータ作成
      *    *** 
      *    *** 私は叡智を極める修行中の身であるため普段から複数の
      *    *** 無料アダルトサイトで修行を重ねていますので、＜＝他からの流用
      *    *** アクセスしやすいように、htmlを作っています。
      *    *** このプログラムは、このような内容の為、
      *    *** １８禁（１８歳未満使用不可）です。
      *    *** 使用については、参照者のモラルに任せます。
      *    *** 
      *    *** スマホに送ったhtmlのimage直では表示出来ないため、
      *    *** pythonでimage取得のインプットデータcsvを作成する
      *    *** >python download.py
      *    *** で.jpgを
      *    *** >image\ に作成される
      *    *** XX.jpgを配下の送信済\imageX にコピーし、次回実行時に参照し、
      *    *** 作成済、jpgは除いてPythonインプットを作成する
      *    ***
      *    ***
      *    *** A:女優、G:ジャンル、K;検索、L:レーベル、M:メーカー、
      *    *** S:シリーズ、T:ｔａｇ、Y:頁無し
      *    ***
      *    *** A00001 等はTEST103.PRM1 参照
      *    ***
      *    *** TEST153 A00000        <= Aを全件分作成
      *    *** TEST153 A00001        <= A00001のみ作成
      *    *** TEST153 A00001A00002  <= A00001からA00002のみ作成
      *    *** TEST153 A00000X       <= Aを全件分作成、作成済も含めて作成
      *    *** TEST153 A00010A00002X <= A00001からA00002のみ、作成済も含めて作成
      *    *** TEST140 はbat C.TEST140.bat を参照
      *    *** TEST145 はbat C.TEST145.bat を参照
      *    *** TEST153 はbat C.TEST153.bat を参照
      *    *** 
      *    *** TEST140 (Python=>TEST10=>TEST134(TEST144)=>TEST104=>TEST53=>TEST54)
      *    ***    ｜
      *    ***    ｜         TEST134(TEST144)
      *    ***    ｜           ｜
      *    ***    ｜         TEST145
      *    ***    ｜           ｜
      *    ***    ｜         TEST104 A00000
      *    ***    ｜           ｜
      *    ***    ｜<-----------
      *    *** TEST104 A00001
      *    ***    ｜
      *    *** TEST53 032 02
      *    ***    ｜
      *    *** TEST54 S  => indexAMｉｓｓＡＶ　ＸＸＸＸ  02.html で作成する
      *    ***    ｜             ^
      *    ***    ｜             --A,G,K,L,M,S,T,Y がセットされる
      *    ***    ｜        S を指定すると、スマホ、タブレット用html作成
      *    ***    ｜        img参照をスマホフォルダに格納されたxx.jpgを参照
      *    ***    ｜
      *    *** TEST153 A00001
      *    ***    ｜
      *    *** python download.py

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST153.

       ENVIRONMENT             DIVISION.
       Configuration section.
       repository.
           function all intrinsic.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST103,TEST104 パラメータ
       SELECT PRM1-F           ASSIGN   WK-PRM1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** COBOL/TEST103.XXX.PIN1_BACKUP DIR & 
      *    *** TEST103.ＭｉｓｓＡＶ　ＡＡＡ.PIN1
      *    ***  ↓
      *    *** TEST103.ＭｉｓｓＡＶ　ＺＺＺ.PIN1
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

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
           03                  PIC  X(036).
           03  PIN1-F-NAME     PIC  X(100).
           03                  PIC  X(9864)

       FD  PIN2-F
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03                  PIC  X(036).
           03  PIN2-F-NAME     PIC  X(100).
           03                  PIC  X(100)

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03                  PIC  X(10000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST153".

           03  WK-PRM1-F-NAME  PIC  X(032) VALUE "TEST103.PRM1".
      *    *** DIR 取得時=TEST153.PIN1
      *    *** WK-BACKUP からの取得時=TEST103.ＭｉｓｓＡＶ　XXX.PIN1 等
           03  WK-PIN1-F-NAME  PIC  X(100) VALUE "TEST153.PIN1".
           03  WK-PIN2-F-NAME.
             05                PIC  X(034) VALUE
               "C:/Users/koko/ドキュメントL/COBOL/".
             05  WK-PIN2-F-NAME2 PIC  X(033) VALUE
               "image/送信済/image  /TEST153.PIN2".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST153.POT1".

           03  WK-PRM1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN2-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PRM1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PRM1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PRM1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-PRM1-REC     PIC  X(100) VALUE SPACE.
           03  WK-FILE-NAME    PIC  X(064) VALUE SPACE.
           03  WK-FILE-NAME2   PIC  X(064) VALUE SPACE.
           03  WK-ID           PIC  X(30) VALUE SPACE.
           03  WK-ID-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-UNCEN-CNT    BINARY-LONG SYNC VALUE ZERO.
           03  WK-KANMA-CNT    BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM1        PIC  X(100) VALUE SPACE.
           03  WK-ITEM2        PIC  X(100) VALUE SPACE.
           03  WK-ITEM3        PIC  X(100) VALUE SPACE.
           03  WK-ITEM4        PIC  X(100) VALUE SPACE.
           03  WK-ITEM5        PIC  X(100) VALUE SPACE.
           03  WK-ITEM6        PIC  X(100) VALUE SPACE.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM6-LEN    BINARY-LONG SYNC VALUE ZERO.

           03  WK-DELI1        PIC  X(100) VALUE SPACE.
           03  WK-DELI2        PIC  X(100) VALUE SPACE.
           03  WK-DELI3        PIC  X(100) VALUE SPACE.
           03  WK-DELI4        PIC  X(100) VALUE SPACE.

           03  WK-ITEM21       PIC  X(100) VALUE SPACE.

      *    *** 初期値 MODE=AA   (ANK=>ANK)
           03  WK-MODE         PIC  X(002) VALUE "AA".
      *    *** 初期値 HENKAN=US (UTF8=>SJIS)
           03  WK-HENKAN       PIC  X(006) VALUE "US".

           03  WK-ARGUMENT-NUMBER BINARY-LONG SYNC VALUE ZERO.
           03  WK-ACCEPT
             05  WK-ACCEPT1    PIC  X(001) VALUE SPACE.
             05  WK-ACCEPT2    PIC  X(005) VALUE SPACE.
             05  WK-ACCEPT21   PIC  X(001) VALUE SPACE.
             05  WK-ACCEPT22   PIC  X(005) VALUE SPACE.
             05  WK-ACCEPT3    PIC  X(001) VALUE SPACE.

           03  WK-PIN1.
               05              PIC  X(023) VALUE 
                   "C:/Users/koko/OneDrive/".
               05              PIC  X(038) VALUE 
                   "ドキュメント/COBOL/TEST103.PIN1_BACKUP".

           03  WK-PIN2.
      *         05              PIC  X(023) VALUE 
      *             "C:/Users/koko/OneDrive/".
      *         05              PIC  X(037) VALUE 
      *            "ドキュメント\COBOL\image\送信済\image".
      *    *** image OneDrive => C:/Users/koko/ドキュメントL に変更
               05              PIC  X(052) VALUE 
                 "C:/Users/koko/ドキュメントL\COBOL\image\送信済\image".
               05  WK-PIN2-ITEM1
                               PIC  X(001) VALUE SPACE.
               05  WK-PIN2-ITEM2
                               PIC  X(001) VALUE SPACE.

           03  WK-BACKUP.
               05              PIC  X(022) VALUE 
                   ".\TEST103.PIN1_BACKUP\".
               05  WK-BACKUP-F-NAME
                               PIC  X(064) VALUE SPACE.

           03  WK-COBOL.
               05              PIC  X(023) VALUE 
                   "C:/Users/koko/OneDrive/".
               05              PIC  X(018) VALUE 
                   "ドキュメント/COBOL".

           03  WK-DIR.
               05              PIC  X(026) VALUE 
                   "DIR *.PIN1 > TEST153.PIN1".

           03  WK-DIR2.
               05              PIC  X(026) VALUE 
                   "DIR *.jpg > TEST153.PIN2".

           03  WK-COPY.
               05              PIC  X(044) VALUE 
                   "COPY /y TEST153.PIN1 C:\Users\koko\OneDrive\".
               05              PIC  X(019) VALUE 
                   "ドキュメント\COBOL\".

           03  WK-COPY2.
               05              PIC  X(044) VALUE 
                   "COPY /y TEST153.PIN2 C:\Users\koko\OneDrive\".
               05              PIC  X(019) VALUE 
                   "ドキュメント\COBOL\".

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

           COPY    CPDECODE05  REPLACING ==:##:== BY ==WDE05==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I-MAX           BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  J-MAX           BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  K2              BINARY-LONG SYNC VALUE ZERO.
           03  K-MAX           BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.

       01  TBL-AREA1.

      *    *** PIN1-F 用
           03  TBL01-AREA.
             05  TBL01-F-NAME  OCCURS 500
                               PIC  X(064) VALUE SPACE.
       01  TBL-AREA2.
      *    *** PRM1-F 用
           03  TBL02-AREA      OCCURS 500
                               INDEXED BY TBL02-IDX.
             05  TBL02-F-NAME  PIC  X(064) VALUE SPACE.
             05  TBL02-F-NAME-LEN
                               BINARY-LONG SYNC VALUE ZERO.

      *    *** IMAGE/作成済のID 
       01  TBL-AREA3.
           03  TBL03-AREA      OCCURS 100000
                               INDEXED BY TBL03-IDX
                               ASCENDING  KEY IS TBL03-ID.
             05  TBL03-ID      PIC  X(30) VALUE HIGH-VALUE.
             05  TBL03-ID-LEN  BINARY-LONG SYNC VALUE ZERO.
             05  TBL03-SET     PIC  X(001) VALUE SPACE.

       01  SW-AREA.
           03  SW-HIT          PIC  X(001) VALUE "N".
           03  SW-SET          PIC  X(001) VALUE "N".
           03  SW-SEARCH       PIC  X(001) VALUE "N".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX



      *    *** CALL SYSTEM
           PERFORM S015-10     THRU    S015-EX

      *    *** OPEN PIN2
           PERFORM S016-10     THRU    S016-EX

      *    *** READ PIN2
      *    *** TEST153.PIN2 ディレクトリ READ
           PERFORM S030-10     THRU    S030-EX

           PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE

                   IF      PIN2-REC (1:4) IS NUMERIC
      *    *** TBL03 SET
                           PERFORM S032-10     THRU    S032-EX
                   END-IF

      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX
           END-PERFORM

           SORT    TBL03-AREA
                   ASCENDING  KEY TBL03-ID



      *    *** CALL SYSTEM
           PERFORM S013-10     THRU    S013-EX

      *    *** OPEN PIN1
           PERFORM S011-10     THRU    S011-EX

      *    *** READ PIN1
      *    *** TEST153.PIN1 ディレクトリ READ
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

                   MOVE    "N"         TO      SW-SEARCH
                   IF      PIN1-REC (1:4) IS NUMERIC
      *    *** PIN1 FILE NAME CHECK
                           PERFORM S110-10     THRU    S110-EX
                   END-IF

                   IF      SW-SEARCH   =       "Y"
      *    *** TBL01 SET
                           PERFORM S100-10     THRU    S100-EX
                   END-IF

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

      *    *** CLOSE PIN1
           PERFORM S012-10     THRU    S012-EX



      *    *** PIN1を流用する、 各ファイル入力に使う
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL   I > I-MAX

      *    *** OPEN PIN1
      *    *** TEST103.XXX.PIN1 データ READ
                   PERFORM S014-10     THRU    S014-EX

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX

                   PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

      *    *** IMAGE/作成済にあるかチェック
                           PERFORM S120-10     THRU    S120-EX

      *    *** READ PIN1
                           PERFORM S020-10     THRU    S020-EX
                   END-PERFORM

      *    *** CLOSE PIN1
                   PERFORM S012-10     THRU    S012-EX
           END-PERFORM

           DISPLAY "K-MAX=" K-MAX
      *    *** WRITE POT1
           PERFORM S130-10     THRU    S130-EX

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

           ACCEPT  WK-ARGUMENT-NUMBER FROM ARGUMENT-NUMBER

           EVALUATE WK-ARGUMENT-NUMBER
               WHEN 1
                   ACCEPT  WK-ACCEPT FROM ARGUMENT-VALUE

               WHEN OTHER
                   DISPLAY WK-PGM-NAME " WK-ARGUMENT-NUMBER ERROR="
                           WK-ARGUMENT-NUMBER
                   DISPLAY WK-PGM-NAME 
                           " PRM1-F 読み込み 1個まで指定可"
                   DISPLAY WK-PGM-NAME 
                          " TEST153 A00001 <=例 PRM1のレコード1,6を指定"
                           " 女優なら A00000 指定なら Aを全て読み込み"
                           " A00001 指定なら A00001のみを読み込み"
                           " A00000X 指定なら 配信済をチェックしない"
                   STOP    RUN
           END-EVALUATE

      *    *** TEST103.PRM1 MISSAV 用 IDチェック
           IF      WK-ACCEPT1  =       "A" OR "G" OR "K" OR "L"
                                    OR "M" OR "S" OR "T" OR "Y"
                   MOVE    WK-ACCEPT1  TO      WK-PIN2-F-NAME2 (19:1)
                                               WK-PIN2-ITEM1
                   MOVE    WK-ACCEPT2(3:1) TO  WK-PIN2-F-NAME2 (20:1)
                                               WK-PIN2-ITEM2
                   EVALUATE TRUE
                       WHEN WK-ACCEPT21= "X"
                           MOVE    WK-ACCEPT21 TO     WK-PIN2-F-NAME2
                                                      (19:1)
                                                      WK-PIN2-ITEM1
                           MOVE    ZERO        TO     WK-PIN2-F-NAME2
                                                      (20:1)
                                                      WK-PIN2-ITEM2
                           DISPLAY WK-PGM-NAME
                                   " ARGUMENT-VALUE(7:1)=X 配信済み"
                                   "含んでチェックする"

                       WHEN WK-ACCEPT21= SPACE
                           CONTINUE

                       WHEN WK-ACCEPT1 = WK-ACCEPT21
                           IF    ( WK-ACCEPT2  <=      WK-ACCEPT22
      *    *** FROM-TO 指定の時、数字3桁目同じ時のみOKとする
                               AND WK-ACCEPT2 (3:1) =  WK-ACCEPT22(3:1))
                               IF      WK-ACCEPT3  =       SPACE
                                       CONTINUE
                               ELSE
                                 IF  WK-ACCEPT3 = "X"
                                     MOVE    WK-ACCEPT3 TO
                                             WK-PIN2-F-NAME2 (19:1)
                                             WK-PIN2-ITEM1
                                     MOVE    ZERO        TO
                                             WK-PIN2-F-NAME2 (20:1)
                                             WK-PIN2-ITEM2
                                     DISPLAY WK-PGM-NAME
                                             " ARGUMENT-VALUE(13:1)=X"
                                           " 配信済み含んでチェックする"
                                 ELSE
                                     DISPLAY WK-PGM-NAME
                                             " ARGUMENT-VALUE(13:1)=X"
                                             " のみ指定可"
                                     DISPLAY WK-PGM-NAME " >TEST153 "
                                         "A00001A00002X"
                                     STOP    RUN
                                 END-IF
                           ELSE
                                   DISPLAY WK-PGM-NAME " " WK-ACCEPT
                                   DISPLAY WK-PGM-NAME " ARGUMENT FROM-"
                                           "TO で指定する時、FROM <= TO"
                                           "で指定する、かつ数字3桁目"
                                           "同じにする"
                                   DISPLAY WK-PGM-NAME " >TEST153 "
                                           "A00001A00002"
                                   DISPLAY WK-PGM-NAME " >TEST153 "
                                           "A00099A00100 はエラーとする"
                                   STOP    RUN
                           END-IF

                       WHEN OTHER
                                   DISPLAY WK-PGM-NAME " " WK-ACCEPT
                           DISPLAY WK-PGM-NAME " ARGUMENT FROM-"
                                   "TO で指定する時、ID-同じに"
                                   "する、またはXを指定する"
                           DISPLAY WK-PGM-NAME " >TEST153 "
                                   "A00001A00002"
                           DISPLAY WK-PGM-NAME " >TEST153 "
                                   "A00000X"
                           STOP    RUN
                   END-EVALUATE
           ELSE
                   DISPLAY WK-PGM-NAME 
                           " TEST103.PRM1 MISSAV 用 ID エラー"
                           " WK-ACCEPT1=" WK-ACCEPT1
                   STOP    RUN
           END-IF

           OPEN    INPUT       PRM1-F
           PERFORM UNTIL WK-PRM1-EOF = HIGH-VALUE
                   READ    PRM1-F
                       AT  END
                           MOVE    HIGH-VALUE  TO      WK-PRM1-EOF
                           MOVE    J           TO      J-MAX
                       NOT  AT  END
                           ADD     1           TO      WK-PRM1-CNT

      *    ***  WK-ACCEPT = WK-ACCEPT1 + 00000
                           IF      WK-ACCEPT (1:6) =  PRM1-REC (1:6)
                                   MOVE    "Y"         TO      SW-HIT
                           END-IF

                           IF      WK-ACCEPT1  =       PRM1-REC (1:1)
                             IF  WK-ACCEPT2  =       "00000"
                                 IF  PRM1-REC (2:5) = ZERO
                                   CONTINUE
                                 ELSE
                                   ADD     1           TO      J
                                   IF      J           >       500
                                           DISPLAY WK-PGM-NAME 
                                           " TBL02 OVER MAX=500 J=" J
                                           STOP    RUN
                                   END-IF
                                   MOVE    PRM1-REC (7:) TO 
                                           TBL02-F-NAME (J)
                                   COMPUTE TBL02-F-NAME-LEN (J) =
                                           WK-PRM1-LEN - 6
                                 END-IF
                             ELSE
                                 IF  PRM1-REC (2:5) = WK-ACCEPT2
                                  OR ( WK-ACCEPT22 NOT = SPACE
                                   AND PRM1-REC (2:5) >= WK-ACCEPT2
                                   AND PRM1-REC (2:5) <= WK-ACCEPT22 )
                                   ADD     1           TO      J
                                   IF      J           >       500
                                           DISPLAY WK-PGM-NAME 
                                           " TBL02 OVER MAX=500 J=" J
                                           STOP    RUN
                                   END-IF
                                   MOVE    PRM1-REC (7:) TO 
                                           TBL02-F-NAME (J)
                                   COMPUTE TBL02-F-NAME-LEN (J) =
                                           WK-PRM1-LEN - 6
                                 ELSE
                                   CONTINUE
                                 END-IF
                             END-IF
                           END-IF
                   END-READ
           END-PERFORM

           IF      SW-HIT      =       "N"
                   DISPLAY WK-PGM-NAME
                           " PRM1-F 指定レコードＮｏ無し,"
                           "A00000,A00001,K00000,M00000,..."
                           " 等指定する"
                   STOP    RUN
           ELSE
                   CONTINUE
           END-IF

           OPEN    OUTPUT      POT1-F

      *    *** 1件目ヘッダー
           MOVE    "url,filename," TO  POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "O"         TO      WFD-ID
      *     MOVE    WK-PGM-NAME TO      WFD-PGM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

      *****     CALL "COBDUMP" USING  WK-DATA
           .
       S010-EX.
           EXIT.

      *    *** OPEN PIN1
       S011-10.

           OPEN    INPUT       PIN1-F
           MOVE    LOW-VALUE   TO      WK-PIN1-EOF
           .
       S011-EX.
           EXIT.

      *    *** CLOSE PIN1
       S012-10.

           CLOSE   PIN1-F
           .
       S012-EX.
           EXIT.

      *    *** CALL SYSTEM
       S013-10.

           CALL   "CBL_CHANGE_DIR" USING WK-PIN1

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                 " CALL CBL_CHANGE_DIR 1 RETURN-CODE ERROR=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL    "SYSTEM"    USING   WK-DIR

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                       " CALL SYSTEM DIR RETURN-CODE ERROR=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL    "SYSTEM"    USING   WK-COPY
           DISPLAY WK-COPY

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                      " CALL SYSTEM COPY RETURN-CODE ERROR=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL   "CBL_CHANGE_DIR" USING WK-COBOL

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                 " CALL CBL_CHANGE_DIR 2 RETURN-CODE ERROR=" RETURN-CODE
                   STOP    RUN
           END-IF
           .
       S013-EX.
           EXIT.

      *    *** OPEN PIN1
       S014-10.

           MOVE    TBL01-F-NAME (I) TO WK-BACKUP-F-NAME
           MOVE    WK-BACKUP   TO      WK-PIN1-F-NAME
           DISPLAY WK-PGM-NAME " OPEN " WK-PIN1-F-NAME

           OPEN    INPUT       PIN1-F
           MOVE    LOW-VALUE   TO      WK-PIN1-EOF
           .
       S014-EX.
           EXIT.

      *    *** CALL SYSTEM
       S015-10.

           CALL   "CBL_CHANGE_DIR" USING WK-PIN2

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                " CALL CBL_CHANGE_DIR 21 RETURN-CODE ERROR=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL    "SYSTEM"    USING   WK-DIR2

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                     " CALL SYSTEM DIR 2 RETURN-CODE ERROR=" RETURN-CODE
                   STOP    RUN
           END-IF

      *     CALL    "SYSTEM"    USING   WK-COPY2
      *     DISPLAY WK-COPY2

      *     IF      RETURN-CODE NOT =   ZERO
      *             DISPLAY WK-PGM-NAME 
      *               " CALL SYSTEM COPY2 RETURN-CODE ERROR=" RETURN-CODE
      *             STOP    RUN
      *     END-IF

           CALL   "CBL_CHANGE_DIR" USING WK-COBOL

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                " CALL CBL_CHANGE_DIR 22 RETURN-CODE ERROR=" RETURN-CODE
                   STOP    RUN
           END-IF
           .
       S015-EX.
           EXIT.

      *    *** OPEN PIN2
       S016-10.

           OPEN    INPUT       PIN2-F
           .
       S016-EX.
           EXIT.

      *    *** READ PIN1
       S020-10.

           READ    PIN1-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN1-CNT
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** READ PIN2
       S030-10.

           READ    PIN2-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN2-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN2-CNT
           END-READ
           .
       S030-EX.
           EXIT.

      *    *** TBL03 SET
       S032-10.

           ADD     1           TO      K
           IF      K           >       100000
                   DISPLAY WK-PGM-NAME 
                           " TBL03 OVER K=" K
                   STOP    RUN
           END-IF

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
           UNSTRING PIN2-F-NAME
                   DELIMITED BY "."
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
           END-UNSTRING

           IF      WK-ITEM1-LEN >      30
                   DISPLAY WK-PGM-NAME " PIN2 WK-ID-LEN OVER "
                           " PIN2-F-NAME=" PIN2-F-NAME
                           " WK-PIN2-CNT=" WK-PIN2-CNT
                           " WK-ITEM1=" WK-ITEM1 (1:WK-ITEM1-LEN)
                           " WK-ITEM1-LEN=" WK-ITEM1-LEN
                   STOP    RUN
           END-IF

           MOVE    WK-ITEM1    TO      TBL03-ID (K) (1:WK-ITEM1-LEN)
           MOVE    WK-ITEM1-LEN TO     TBL03-ID-LEN (K)
           MOVE    "Y"         TO      TBL03-SET (K)

           MOVE    K           TO      K-MAX
           .
       S032-EX.
           EXIT.

      *    *** TBL01 SET
       S100-10.

      *    *** >TEST153 A なら
      *    *** S110-10 でチェックしたPRM1-REC (1:1) = "A" のファイル名のみセット
      *    *** (2:5) = "00000" は除く
           ADD     1           TO      I
           IF      I           >       500
                   DISPLAY WK-PGM-NAME " TBL OVER MAX=500 I=" I
                   STOP    RUN
           END-IF

           MOVE    PIN1-F-NAME TO      TBL01-F-NAME (I)
           MOVE    I           TO      I-MAX
           .
       S100-EX.
           EXIT.

      *    *** PIN1 FILE NAME CHECK
       S110-10.

           PERFORM VARYING J FROM 1 BY 1
                   UNTIL J > J-MAX
                      OR SW-SEARCH = "Y"

                   MOVE    SPACE       TO      WK-FILE-NAME
      *    *** ファイル名は漢字のみか、１バイト系のみのどちらかに編集する
                   MOVE    "CHANGE"    TO      WDE05-ID
                   MOVE    WK-HENKAN   TO      WDE05-HENKAN
                   MOVE    WK-MODE     TO      WDE05-MODE
                   MOVE    TBL02-F-NAME-LEN (J) TO WDE05-BUF1-LEN
                   MOVE    64          TO      WDE05-BUF2-LEN
                   MOVE    J           TO      WDE05-BUF1-CNT
      *    *** ファイル名 ＵＴＦ８＝＞ＳＪＩＳに変換
                   CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                               TBL02-F-NAME (J)
                                               WK-FILE-NAME
                   MOVE    "TEST103."  TO      WK-FILE-NAME2 (1:8)
                   MOVE    WK-FILE-NAME TO     WK-FILE-NAME2 (9:)
      *    *** WK-FILE-NAME = SJIS
                   MOVE    ".PIN1"     TO      WK-FILE-NAME2
                                               (WDE05-BUF2-LEN + 9:5)

      *    *** PIN1-F-NAME : PIN1=TEST153.PIN1 ディレクトリのデータ上のファイル名
      *    *** WK-FILE-NAME2 : PRM1 
                   IF      PIN1-F-NAME =       WK-FILE-NAME2
                           MOVE    "Y"         TO      SW-SEARCH
                   END-IF
           END-PERFORM
           .
       S110-EX.
           EXIT.

      *    *** IMAGE/作成済にあるかチェック
       S120-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-DELI1
                                       WK-DELI2
                                       WK-DELI3
                                       WK-DELI4

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
           UNSTRING PIN1-REC
                   DELIMITED BY "," OR "-uncensored-leak"
                                    OR "-chinese-subtitle"
                                    OR "-english-subtitle"
                   INTO
                   WK-ITEM1 DELIMITER WK-DELI1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 DELIMITER WK-DELI2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 DELIMITER WK-DELI3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 DELIMITER WK-DELI4 COUNT WK-ITEM4-LEN
           END-UNSTRING

      *     IF      WK-DELI2 (1:17) =   "-chinese-subtitle"
      *                              OR "-english-subtitle"
      *             DISPLAY WK-PGM-NAME " OPEN " WK-PIN1-F-NAME " "
      *                     WK-ITEM2 (1:100)
      *     END-IF

           MOVE    WK-ITEM2    TO      WK-ITEM21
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

           UNSTRING WK-ITEM21
                   DELIMITED BY '/' OR SPACE
                   INTO
                   WK-ITEM1 COUNT WK-ITEM1-LEN
                   WK-ITEM2 COUNT WK-ITEM2-LEN
                   WK-ITEM3 COUNT WK-ITEM3-LEN
                   WK-ITEM4 COUNT WK-ITEM4-LEN
                   WK-ITEM5 COUNT WK-ITEM5-LEN
                   WK-ITEM6 COUNT WK-ITEM6-LEN

           MOVE    SPACE       TO      WK-ID
           IF      WK-ITEM5 (1:WK-ITEM5-LEN) = "ja"
                   MOVE    WK-ITEM6    TO      WK-ID
                   MOVE    WK-ITEM6-LEN TO     WK-ID-LEN
           ELSE
                   IF      WK-ITEM4 (1:WK-ITEM5-LEN) = "ja"
                           MOVE    WK-ITEM5    TO      WK-ID
                           MOVE    WK-ITEM5-LEN TO     WK-ID-LEN
                   ELSE
                           DISPLAY WK-PGM-NAME " PIN1 ja 無しエラー"
                                   " PIN1-F-NAME=" PIN1-F-NAME
                                   " WK-PIN1-CNT=" WK-PIN1-CNT
                                " WK-ITEM21=" WK-ITEM21 (1:WK-ITEM2-LEN)
                           STOP    RUN
                   END-IF
           END-IF

           IF      WK-ID-LEN   >       30
                   DISPLAY WK-PGM-NAME " PIN1 WK-ID-LEN OVER "
                           " PIN1-F-NAME=" PIN1-F-NAME
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-ID=" WK-ID (1:WK-ID-LEN)
                           " WK-ID-LEN=" WK-ID-LEN
                   STOP    RUN
           END-IF

           MOVE    "N"         TO      SW-SEARCH
           PERFORM VARYING K2 FROM 1 BY 1
                   UNTIL K2 > K-MAX
                      OR SW-SEARCH = "Y"

      *             IF      TBL03-ID (K2) (1:TBL03-ID-LEN(K2))
      *                   = WK-ID (1:TBL03-ID-LEN(K2))
      *    *** 下記データあった為、変更PIN1で指定された方の長さで比較する
      *    *** https://missav.ai/ja/fjin-141-uncensored-leak,Y,00007,
      *    *** https://missav.ai/dm39/ja/fjin-141-2,
                   IF      TBL03-ID (K2) (1:WK-ID-LEN)
                         = WK-ID (1:WK-ID-LEN)
                           MOVE    "Y"         TO      SW-SEARCH
                   END-IF
           END-PERFORM

           IF      SW-SEARCH   =       "N"

                   ADD     1           TO      K
                   IF      K           >       100000
                           DISPLAY WK-PGM-NAME " S120-10 TBL03 OVER K=" 
                                   K
                           STOP    RUN
                   END-IF

                   MOVE    WK-ID       TO     TBL03-ID (K) (1:WK-ID-LEN)
                   MOVE    WK-ID-LEN   TO      TBL03-ID-LEN (K)
                   MOVE    "N"         TO      TBL03-SET (K)

                   MOVE    K           TO      K-MAX
           END-IF
           .
       S120-EX.
           EXIT.

      *    *** WRITE POT1
       S130-10.

           PERFORM VARYING K2 FROM 1 BY 1
                   UNTIL K2 > K-MAX
               IF      TBL03-SET (K2) =     "N"
                   MOVE    SPACE       TO      POT1-REC
                   MOVE    1           TO      P
                   MOVE    "https://fourhoi.com/"
                                       TO      POT1-REC (P:20)
                   ADD     20          TO      P

                   MOVE    TBL03-ID-LEN (K2) TO L
                   MOVE    TBL03-ID (K2) TO    POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "/cover-n.jpg," TO  POT1-REC (P:13)
                   ADD     13          TO      P

                   MOVE    TBL03-ID-LEN (K2) TO L
                   MOVE    TBL03-ID (K2) TO    POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    ".jpg,"     TO      POT1-REC (P:5)
                   ADD     5           TO      P

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
               END-IF
           END-PERFORM
           .
       S130-EX.
           EXIT.

      *    *** CLOSE
       S900-10.

           CLOSE   PRM1-F
                   PIN2-F
                   POT1-F

           MOVE    "CLOSE "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       POT1-REC

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           DISPLAY WK-PGM-NAME " END"

           MOVE    WK-PRM1-CNT TO      WK-PRM1-CNT-E
           DISPLAY WK-PGM-NAME " PRM1 件数 = " WK-PRM1-CNT-E
                   " (" WK-PRM1-F-NAME ")"
      *    *** PIN1-F-NAME LAST FILE NAME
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
