      *    *** MissAV 無修正のみ抽出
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
      *    *** TEST139
      *    ***   ↓
      *    ***   ↓ --->   TEST149
      *    ***   ↓           ↓       TEST103.ＭｉｓｓａｖA.PIN2 にふりがな
      *    ***   ↓        TEST145 A  付かない時、TEST146 で女優情報追加しを再実行する
      *    ***   ↓           ↓      A のみは、PC用で全女優を処理する
      *    ***   ↓           ↓      はスマホ用 A0:A00001-A00099 を作成
      *    ***   ↓           ↓            TEST145 A0
      *    ***   ↓           ↓               ↓
      *    ***   ↓        TEST104 A00000   TEST104 A0
      *    ***   ↓           ↓               ↓
      *    ***   ↓           ↓               ↓
      *    *** TEST53 065  TEST53 032 02    TEST53 032 02
      *    ***   ↓           ↓               ↓
      *    *** TEST54      TEST54           TEST54 S スマホ用
      *    ***             TEST54 S スマホ用
      *    ***                ↓
      *    ***             TEST53 032 05
      *    ***                ↓
      *    ***             TEST54
      *    ***
      *    *** A:女優、G:ジャンル、K;検索、L:レーベル、M:メーカー、
      *    *** S:シリーズ、T:ｔａｇ
      *    ***
      *    *** TEST145 A0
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
       PROGRAM-ID.             TEST145.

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

       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT POT2-F           ASSIGN   WK-POT2-F-NAME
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

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03                  PIC  X(10000).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST145".

           03  WK-PRM1-F-NAME  PIC  X(032) VALUE "TEST103.PRM1".
      *    *** DIR 取得時=TEST145.PIN1
      *    *** WK-BACKUP からの取得時=TEST103.ＭｉｓｓＡＶ　XXX.PIN1 等
           03  WK-PIN1-F-NAME  PIC  X(090) VALUE "TEST145.PIN1".
      *     03  WK-PIN2-F-NAME  PIC  X(090) VALUE "TEST139.POT1".
           03  WK-POT1-F-NAME  PIC  X(064) VALUE "TEST103.XXX.PIN1".

           03  WK-PRM1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PRM1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PRM1-LEN2    BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PRM1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PRM1-CNT2    BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-CNT2    BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PRM1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-PRM1-REC     PIC  X(100) VALUE SPACE.
           03  WK-FILE-NAME    PIC  X(064) VALUE SPACE.
           03  WK-FILE-NAME2   PIC  X(064) VALUE SPACE.
           03  WK-UNCEN-CNT    BINARY-LONG SYNC VALUE ZERO.
           03  WK-KANMA-CNT    BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM21       PIC  X(1000) VALUE SPACE.
           03  WK-ITEM22       PIC  X(200) VALUE SPACE.
           03  WK-ITEM23       PIC  X(200) VALUE SPACE.
           03  WK-ITEM24       PIC  X(200) VALUE SPACE.

           03  WK-ITEM21-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM21-LEN-MAX BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM22-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM23-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM24-LEN   BINARY-LONG SYNC VALUE ZERO.

      *    *** 初期値 MODE=AA   (ANK=>ANK)
           03  WK-MODE         PIC  X(002) VALUE "AA".
      *    *** 初期値 HENKAN=US (UTF8=>SJIS)
           03  WK-HENKAN       PIC  X(006) VALUE "US".

           03  WK-ARGUMENT-NUMBER BINARY-LONG SYNC VALUE ZERO.
           03  WK-ACCEPT.
             05  WK-ACCEPT1    PIC  X(001) VALUE SPACE.
      *    *** A00000 の
      *    ***    |
      *    *** (4:1)を指定する
      *    *** 0:A00001 - A00099 を対象に抽出する
      *    *** 1:A00100 - A00199 を対象に抽出する
      *    *** 
      *    *** スマホのimage登録数が10,000 位にしたいので、
      *    *** imageA0,imageA1 として、htmlも下記のようにする
      *    *** indexS0ｉｓｓＡＶ　無修正＿女優  02
             05  WK-ACCEPT2    PIC  X(001) VALUE ZERO.

           03  WK-PIN1.
               05              PIC  X(023) VALUE 
                   "C:/Users/koko/OneDrive/".
               05              PIC  X(038) VALUE 
                   "ドキュメント/COBOL/TEST103.PIN1_BACKUP".

           03  WK-BACKUP.
               05              PIC  X(022) VALUE 
                   "./TEST103.PIN1_BACKUP/".
               05  WK-BACKUP-F-NAME
                               PIC  X(064) VALUE SPACE.

           03  WK-COBOL.
               05              PIC  X(023) VALUE 
                   "C:/Users/koko/OneDrive/".
               05              PIC  X(018) VALUE 
                   "ドキュメント/COBOL".

           03  WK-ATTR.
               05              PIC  X(028) VALUE 
                   "attrib -r -h -s TEST145.PIN1".

           03  WK-DIR.
               05              PIC  X(026) VALUE 
                   "DIR *.PIN1 > TEST145.PIN1".


           03  WK-COPY.
               05              PIC  X(044) VALUE 
                   "COPY /y TEST145.PIN1 C:\Users\koko\OneDrive\".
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
           03  K2-MAX          BINARY-LONG SYNC VALUE ZERO.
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
      *                         ASCENDING KEY TBL02-HIRAGANA
                               INDEXED BY TBL02-IDX.
             05  TBL02-F-NAME  PIC  X(064) VALUE SPACE.
             05  TBL02-F-NAME-LEN
                               BINARY-LONG SYNC VALUE ZERO.
      *       05  TBL02-HIRAGANA PIC  X(100) VALUE HIGH-VALUE.
      *       05  TBL02-HIRAGANA-LEN
      *                         BINARY-LONG SYNC VALUE ZERO.
      *       05  TBL02-UN-CNT  BINARY-LONG SYNC VALUE ZERO.

       01  TBL-AREA3.
           03  TBL03-AREA      OCCURS 10000
                               ASCENDING  KEY IS TBL03-TITLE
                               DESCENDING KEY IS TBL03-UNCEN.
             05  TBL03-TITLE   PIC  X(1000) VALUE HIGH-VALUE.
             05  TBL03-TITLE-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL03-HTTPS   PIC  X(100) VALUE SPACE.
             05  TBL03-HTTPS-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL03-UNCEN   PIC  X(001) VALUE SPACE.
             05  TBL03-SEQ     PIC  9(005) VALUE ZERO.

       01  SW-AREA.
           03  SW-HIT          PIC  X(001) VALUE "N".
           03  SW-SET          PIC  X(001) VALUE "N".
           03  SW-SEARCH       PIC  X(001) VALUE "N".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** CALL SYSTEM
           PERFORM S013-10     THRU    S013-EX

      *    *** OPEN PIN1
           PERFORM S011-10     THRU    S011-EX

      *    *** READ PIN1
      *    *** TEST145.PIN1 ディレクトリ READ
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

      *    *** uncensored-leak CHECK TBL03 SET
                           PERFORM S120-10     THRU    S120-EX

      *    *** READ PIN1
                           PERFORM S020-10     THRU    S020-EX
                   END-PERFORM

      *    *** CLOSE PIN1
                   PERFORM S012-10     THRU    S012-EX
           END-PERFORM

           SORT    TBL03-AREA
                   ASCENDING  KEY TBL03-TITLE
                   DESCENDING KEY TBL03-UNCEN

      *    *** WRITE POT1
           PERFORM S140-10     THRU    S140-EX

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
                           " TEST145 A <=例 PRM1のレコード1,1を指定"
                           " 女優なら A"
                   STOP    RUN
           END-EVALUATE

      *    *** TEST103.PRM1 MISSAV 用 IDチェック
           IF    ( WK-ACCEPT1  =       "A" OR "G" OR "K" OR "L"
                                    OR "M" OR "S" OR "T" OR "Y" )
               AND ( WK-ACCEPT2  IS    NUMERIC
                  OR WK-ACCEPT2 =      SPACE )
                   CONTINUE
           ELSE
                   DISPLAY WK-PGM-NAME 
                           " TEST103.PRM1 MISSAV 用 ID エラー"
                           " >TEST145 A0 >TEST145 A1 等を指定する" 
                           " WK-ACCEPT=" WK-ACCEPT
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
                           IF      PRM1-REC (1:1) =    WK-ACCEPT1
                               AND PRM1-REC (2:5) =    ZERO
                                   MOVE    PRM1-REC    TO   WK-PRM1-REC
                                   MOVE    WK-PRM1-LEN TO   WK-PRM1-LEN2
                                   MOVE    WK-PRM1-CNT TO   WK-PRM1-CNT2
                                   MOVE    "Y"         TO      SW-HIT
                           END-IF

      *    *** WK-ACCEPT2 = 数字 はスマホ用、同じIDの4:1一致のナンバー
      *    *** 対象に抽出
                           IF      WK-ACCEPT2 IS      NUMERIC
                               IF  PRM1-REC (1:1) =    WK-ACCEPT1
                               AND PRM1-REC (4:1) =    WK-ACCEPT2
                               AND PRM1-REC (2:5) NOT = ZERO
      *    *** TBL02 SET
                                   PERFORM S015-10     THRU    S015-EX
                               ELSE
                                   CONTINUE
                               END-IF
                           ELSE
      *    *** WK-ACCEPT2 = SPACE はPC用、同じIDの全ナンバー対象に抽出
                               IF  PRM1-REC (1:1) =    WK-ACCEPT1
                               AND PRM1-REC (2:5) NOT = ZERO
      *    *** TBL02 SET
                                   PERFORM S015-10     THRU    S015-EX
                               ELSE
                                   CONTINUE
                               END-IF
                           END-IF
                   END-READ
           END-PERFORM

           IF      SW-HIT      =       "N"
                   DISPLAY WK-PGM-NAME
                           " PRM1-F 指定レコードＮｏ無し,"
                           "A00000,K00000,M00000,..."
                           " 等指定する"
                   STOP    RUN
           ELSE
                   CONTINUE
           END-IF

      *    *** ファイル名は漢字のみか、１バイト系のみのどちらかに編集する
      *     IF      WK-PRM1-REC (1:1) >=   X"E0" AND <= X"EF"
           IF      WK-PRM1-REC (7:1) >=   X"E0" AND <= X"EF"
                   MOVE    "CHANGE"    TO      WDE05-ID
                   MOVE    WK-HENKAN   TO      WDE05-HENKAN
                   MOVE    WK-MODE     TO      WDE05-MODE
                   COMPUTE WDE05-BUF1-LEN = WK-PRM1-LEN2 - 6
                   MOVE    64          TO      WDE05-BUF2-LEN
                   MOVE    WK-PRM1-CNT2 TO     WDE05-BUF1-CNT
      *    *** ファイル名 ＵＴＦ８＝＞ＳＪＩＳに変換
                   CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                               WK-PRM1-REC (7:)
                                               WK-FILE-NAME
                   MOVE    "TEST103."  TO      WK-POT1-F-NAME (1:8)
                   MOVE    WK-FILE-NAME TO     WK-POT1-F-NAME (9:)
      *    *** WK-FILE-NAME = SJIS
                   MOVE    ".PIN1"     TO      WK-POT1-F-NAME
                                               (WDE05-BUF2-LEN + 9:5)
           ELSE
                   DISPLAY WK-PGM-NAME
                           " PRM1-F A00000ＭｉｓｓＡＶ　女優＿無修正"
                           " 等指定が指定してある"
                   STOP    RUN
           END-IF

           OPEN    OUTPUT      POT1-F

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

           CALL   "SYSTEM"     USING   WK-ATTR

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                 " CALLSYSTEM ARRR RETURN-CODE ERROR=" RETURN-CODE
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
           MOVE    ZERO       TO       WK-PIN1-CNT2
           .
       S014-EX.
           EXIT.

       S015-10.

           ADD     1           TO      J
           IF      J           >       500
                   DISPLAY WK-PGM-NAME 
                           " TBL02 OVER MAX=500 J=" J
                   STOP    RUN
           END-IF

           MOVE    PRM1-REC (7:) TO    TBL02-F-NAME (J)
           COMPUTE TBL02-F-NAME-LEN (J) = WK-PRM1-LEN - 6
           .
       S015-EX.
           EXIT.

      *    *** READ PIN1
       S020-10.

           READ    PIN1-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN1-CNT
                                               WK-PIN1-CNT2
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** TBL01 SET
       S100-10.

      *    *** >TEST145 A なら
      *    *** S110-10 でチェックしたPRM1-REC (1:1) = "A" のファイル名
      *    *** のみセット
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

      *    *** PIN1-F-NAME : PIN1=TEST145.PIN1 ディレクトリのデータ上のファイル名
      *    *** WK-FILE-NAME2 : PRM1 
                   IF      PIN1-F-NAME =       WK-FILE-NAME2
                           MOVE    "Y"         TO      SW-SEARCH
                   END-IF
           END-PERFORM
           .
       S110-EX.
           EXIT.

      *    *** uncensored-leak CHECK TBL03 SET
       S120-10.

           MOVE    SPACE       TO      WK-ITEM21
                                       WK-ITEM22
                                       WK-ITEM23
                                       WK-ITEM24

           MOVE    ZERO        TO      WK-ITEM21-LEN
                                       WK-ITEM22-LEN
                                       WK-ITEM23-LEN
                                       WK-ITEM24-LEN

           MOVE    ZERO        TO      WK-UNCEN-CNT
                                       WK-KANMA-CNT

           INSPECT PIN1-REC TALLYING
                   WK-UNCEN-CNT FOR ALL "-uncensored-leak"

           IF      WK-UNCEN-CNT >      ZERO
                   MOVE    "Y,00000,"    TO      
                           PIN1-REC (WK-PIN1-LEN - 7:8)
           END-IF

           INSPECT PIN1-REC TALLYING
                   WK-KANMA-CNT FOR ALL ","
           IF      WK-KANMA-CNT NOT =  4
                   DISPLAY WK-PGM-NAME " PIN1 カンマエラー"
                           " WK-PIN1-F-NAME=" WK-PIN1-F-NAME
                           " WK-PIN1-CNT2=" WK-PIN1-CNT2
                           " WK-KANMA-CNT=" WK-KANMA-CNT
           END-IF

           UNSTRING PIN1-REC
                   DELIMITED BY ","
                   INTO
                   WK-ITEM21 COUNT WK-ITEM21-LEN
                   WK-ITEM22 COUNT WK-ITEM22-LEN
                   WK-ITEM23 COUNT WK-ITEM23-LEN
                   WK-ITEM24 COUNT WK-ITEM24-LEN
           END-UNSTRING

           IF      WK-ITEM21-LEN >     WK-ITEM21-LEN-MAX
                   MOVE    WK-ITEM21-LEN TO   WK-ITEM21-LEN-MAX
                   IF      WK-ITEM21-LEN-MAX > 1000
                           DISPLAY WK-PGM-NAME " WK-ITEM21-LEN OVER"
                                 " WK-ITEM21-LEN-MAX=" WK-ITEM21-LEN-MAX
                           STOP    RUN
                   END-IF
           END-IF

           IF      WK-UNCEN-CNT >      ZERO
      *    *** 無修正のデータのみセット
      *    *** TBL03 SET
                   PERFORM S130-10     THRU    S130-EX
           END-IF
           .
       S120-EX.
           EXIT.

      *    *** TBL03 SET
       S130-10.

           ADD     1           TO      K2
           IF      K2          >       10000
                   DISPLAY WK-PGM-NAME " TBL03 OVER 10000 K2=" K2
                   STOP    RUN
           END-IF

           MOVE    WK-ITEM21     TO    TBL03-TITLE      (K2)
           MOVE    WK-ITEM21-LEN TO    TBL03-TITLE-LEN  (K2)

           MOVE    WK-ITEM22     TO    TBL03-HTTPS      (K2)
           MOVE    WK-ITEM22-LEN TO    TBL03-HTTPS-LEN  (K2)

           MOVE    WK-ITEM23   TO      TBL03-UNCEN      (K2)

           MOVE    WK-ITEM24   TO      TBL03-SEQ        (K2)
           MOVE    K2          TO      K2-MAX
           .
       S130-EX.
           EXIT.

      *    *** WRITE POT1
       S140-10.

           PERFORM VARYING K2 FROM 1 BY 1
                   UNTIL K2 > K2-MAX
                   MOVE    SPACE       TO      POT1-REC
                   MOVE    1           TO      P
                   MOVE    TBL03-TITLE-LEN (K2) TO L
                   MOVE    TBL03-TITLE (K2) (1:L) TO POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    ","         TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    TBL03-HTTPS-LEN (K2) TO L
                   MOVE    TBL03-HTTPS (K2) (1:L) TO POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    ","         TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    TBL03-UNCEN (K2) TO POT1-REC (P:1)
                    ADD     1           TO      P

                   MOVE    ","         TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    TBL03-SEQ (K2) (1:5) TO POT1-REC (P:5)
                   ADD     5           TO      P

                   MOVE    ","         TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-PERFORM
           .
       S140-EX.
           EXIT.

      *    *** CLOSE
       S900-10.

           CLOSE   PRM1-F
                   POT1-F

           MOVE    "CLOSE "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       POT1-REC

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           DISPLAY WK-PGM-NAME " END"

           DISPLAY WK-PGM-NAME " WK-ITEM21-LEN-MAX=" WK-ITEM21-LEN-MAX

           MOVE    WK-PRM1-CNT TO      WK-PRM1-CNT-E
           DISPLAY WK-PGM-NAME " PRM1 件数 = " WK-PRM1-CNT-E
                   " (" WK-PRM1-F-NAME ")"
      *    *** PIN1-F-NAME LAST FILE NAME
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
