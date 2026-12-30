      *    *** MISSAV 検索 検索結果 画像拡大表示 横５ OR ２個
      *    *** このプログラムで 
      *    *** 全部実行(Python=>TEST10=>TEST134(TEST144)=>TEST104=>TEST53=>TEST54)
      *    *** 
      *    *** 私は叡智を極める修行中の身であるため普段から複数の
      *    *** 無料アダルトサイトで修行を重ねていますので、＜＝他からの流用
      *    *** アクセスしやすいように、htmlを作っています。
      *    *** このプログラムは、このような内容の為、
      *    *** １８禁（１８歳未満使用不可）です。
      *    *** 使用については、参照者のモラルに任せます。
      *    *** 
      *    *** 
      *    *** TEST140 "https://missav.ai/dm27/ja/actresses/%E5%B8%82%E5%B7%9D%E3%82%8A%E3%81%8F?filters=individual&sort=views&page=" 6 市川りく A PA
      *    *** このプログラムでPython プログラムを作成（TEST140.POT1.py）
      *    *** 実行して、AV女優のプレイリストを作成する
      *    *** 
      *    *** Pythonで該当ページ（１-Ｎページ）のhtmlを取得してファイル作成する
      *    *** MissAV_XXXX.htmlに出力
      *    *** ARGUMENT 第5パラメータ:PN の時、MissAV_XXXX.html 作成しておく
      *    *** 下記プログラムもこのプログラムで自動実行する
      *    *** 
      *    *** TEST147 ページ無しPython対応 （PN が指定された時実行）
      *    ***   ↓    （PA が指定された時、このプログラム内のPython実行）
      *    ***   ↓
      *    *** TEST10 MissAV.XXXX.html
      *    ***   ↓   (又は、PIN2 1件目にファイル名 MISSAV.XXXX.html を指定)
      *    ***   ↓
      *    *** TEST134 MissAV.XXXX.html PAGE有り または
      *    *** TEST144 MissAV.XXXX.html PAGE無し
      *    ***   ↓
      *    *** TEST104 A00001
      *    ***   ↓
      *    *** TEST53 032 02
      *    ***   ↓
      *    *** TEST54
      *    ***   ↓
      *    *** TEST53 032 05
      *    ***   ↓
      *    *** TEST54

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST140.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** python 実行ファイル
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST54.PIN2 データ
       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST103.PRM1 データ
       SELECT PIN3-F           ASSIGN   WK-PIN3-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** C.TEST104_1A.bat データ
       SELECT PIN4-F           ASSIGN   WK-PIN4-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** python 変更後、実行ファイル
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST54.PIN2 変更データ
       SELECT POT2-F           ASSIGN   WK-POT2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST103.PRM1 変更データ
       SELECT POT3-F           ASSIGN   WK-POT3-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** C.TEST104_1A.bat 変更データ
       SELECT POT4-F           ASSIGN   WK-POT4-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03  FILLER          PIC  X(1000).

       FD  PIN2-F
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03  FILLER          PIC  X(10000).

       FD  PIN3-F
           RECORD VARYING DEPENDING ON WK-PIN3-LEN.
       01  PIN3-REC.
           03  FILLER          PIC  X(100).

       FD  PIN4-F
           RECORD VARYING DEPENDING ON WK-PIN4-LEN.
       01  PIN4-REC.
           03  FILLER          PIC  X(100).

       FD  POT1-F.
       01  POT1-REC.
           03  FILLER          PIC  X(1000).

       FD  POT2-F.
       01  POT2-REC.
           03  FILLER          PIC  X(10000).

       FD  POT3-F.
       01  POT3-REC.
           03  FILLER          PIC  X(100).

       FD  POT4-F.
       01  POT4-REC.
           03  FILLER          PIC  X(100).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST140 ".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "MissAV_XXXX.py".
           03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST54.PIN2".
           03  WK-PIN3-F-NAME  PIC  X(032) VALUE "TEST103.PRM1".
           03  WK-PIN4-F-NAME  PIC  X(032) VALUE "C.TEST104_1A.bat".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST140.POT1.py".
           03  WK-POT2-F-NAME  PIC  X(032) VALUE "TEST140.POT2".
           03  WK-POT3-F-NAME  PIC  X(032) VALUE "TEST140.POT3".
           03  WK-POT4-F-NAME  PIC  X(032) VALUE "TEST140.POT4".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN2-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN3-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN4-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-CNT2    BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN3-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN4-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT3-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT4-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN3-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN4-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT3-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT4-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN3-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN4-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-ARGUMENT-NUMBER BINARY-LONG SYNC VALUE ZERO.
           03  WK-ACCEPT1      PIC  X(300) VALUE SPACE.
           03  WK-ACCEPT2      PIC  ZZZ9   VALUE ZERO.
           03  WK-ACCEPT3      PIC  X(100) VALUE SPACE.
           03  WK-ACCEPT4      PIC  X(001) VALUE SPACE.
           03  WK-ACCEPT5      PIC  X(002) VALUE SPACE.
           03  WK-UTF8         PIC  X(100) VALUE SPACE.
           03  WK-UTF8-NAME2   PIC  X(100) VALUE SPACE.
           03  WK-UTF82        PIC  X(100) VALUE SPACE.
           03  WK-CHCP-932     PIC  X(010) VALUE "CHCP 932".
           03  WK-CHCP-65001   PIC  X(010) VALUE "CHCP 65001".
           03  WK-ITEM1        PIC  X(100) VALUE SPACE.
           03  WK-ITEM2        PIC  X(100) VALUE SPACE.
           03  WK-ITEM3        PIC  X(100) VALUE SPACE.
           03  WK-ITEM4        PIC  X(100) VALUE SPACE.
           03  WK-URL          PIC  X(100) VALUE SPACE.
           03  WK-NAME         PIC  X(100) VALUE SPACE.
           03  WK-NAME2        PIC  X(100) VALUE SPACE.
           03  WK-ID           PIC  X(100) VALUE SPACE.
           03  WK-UTF8-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-UTF8-NAME2-LEN BINARY-LONG SYNC VALUE ZERO.
           03  WK-UTF82-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-URL-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-NAME-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-NAME2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ID-LEN       BINARY-LONG SYNC VALUE ZERO.
           03  WK-ID-CNT       BINARY-LONG SYNC VALUE ZERO.
           03  WK-UN-CNT       BINARY-LONG SYNC VALUE ZERO.
           03  WK-NO.
             05  WK-NO-9       PIC  9(005) VALUE ZERO.

           03  WK-PYTHON-EXEC  PIC  X(022) VALUE 
               "python TEST140.POT1.py".

           03  WK-TEST147-EXEC PIC  X(200) VALUE 
      *         'TEST147 "https://missav.ai/XXX" 女優名_KTR-000'.
               'TEST147 "XXX" YYY'.

           03  WK-TEST10-EXEC  PIC  X(100) VALUE 
               "TEST10  MissAV.X.html".

           03  WK-TEST10-EXEC2 PIC  X(100) VALUE 
               "TEST10  #bookmarks.html.xvi".

           03  WK-TEST134-EXEC PIC  X(100) VALUE 
               "TEST134 MissAV.X.html".

           03  WK-TEST144-EXEC PIC  X(100) VALUE 
               "TEST144 MissAV.X.html".

           03  WK-TEST104-EXEC PIC  X(100) VALUE 
               "TEST104 XXXXXX".

           03  WK-TEST53-EXEC  PIC  X(100) VALUE 
               "TEST53 032 XX".

           03  WK-TEST53-EXEC2 PIC  X(100) VALUE 
               "TEST53 050".

           03  WK-TEST54-EXEC  PIC  X(100) VALUE 
               "TEST54".

           03  WK-TEST74-EXEC  PIC  X(100) VALUE 
               "TEST74".

      *    *** 置換えCOPY 実行ファイル
           03  WK-COPY1-EXEC.
             05                 PIC  X(032) VALUE
                 "copy /y TEST140.POT2 TEST54.PIN2".
           03  WK-COPY2-EXEC.
             05                 PIC  X(033) VALUE
                 "copy /y TEST140.POT3 TEST103.PRM1".
           03  WK-COPY3-EXEC.
             05                 PIC  X(037) VALUE
                 "copy /y TEST140.POT4 C.TEST104_1A.bat".
           03  WK-COPY4-EXEC.
             05                 PIC  X(070) VALUE
                 "copy /y MissAV.X.html".
             05                 PIC  X(015) VALUE
                 " .\html_BACKUP\".
           03  WK-COPY5-EXEC.
             05                 PIC  X(070) VALUE
                 'copy /y "TEST103.ＭｉｓｓＡＶ　X.PIN1'.
             05                 PIC  X(027) VALUE
                 " .\TEST103.PIN1_BACKUP\".

      *    *** DEL 実行ファイル
           03  WK-DEL1-EXEC.
             05                 PIC  X(100) VALUE
                 "del     MissAV.X.html ".
           03  WK-DEL2-EXEC.
             05                 PIC  X(100) VALUE
                 'del    "TEST103.ＭｉｓｓＡＶ　X.PIN1 '.

      *    *** 女優名,https://fourhoi.com/actress/1079452-t.jpg 
           03  WK-TEST54-PIN2-1.
             05                 PIC  X(032) VALUE
                 ",file:///C:/Users/koko/OneDrive/".
      *    *** ドキュメント
             05                 PIC  X(018) VALUE
                 X"E38389E382ADE383A5E383A1E383B3E38388".
             05                 PIC  X(013) VALUE "/html/YouTube".
      *    *** ＡＸ
             05                 PIC  X(006) VALUE
                 X"EFBCA1EFBCB8".
             05                 PIC  X(006) VALUE "/index".
      *    *** ＭｉｓｓＡＶ　
             05                 PIC  X(021) VALUE
                 X"EFBCADEFBD89EFBD93EFBD93EFBCA1EFBCB6E38080".

      *    *** 女優名
           03  WK-TEST54-PIN2-2.
             05                 PIC  X(012) VALUE SPACE.

           03  WK-TEST54-PIN2-3.
             05                 PIC  X(010) VALUE " 02.html !".

      *    *** 女優名
           03  WK-TEST54-PIN2-4.
             05                 PIC  X(012) VALUE SPACE.

           03  WK-TEST54-PIN2-5.
             05                 PIC  X(035) VALUE
                 " 02,file:///C:/Users/koko/OneDrive/".
      *    *** ドキュメント
             05                 PIC  X(018) VALUE
                 X"E38389E382ADE383A5E383A1E383B3E38388".
             05                 PIC  X(013) VALUE "/html/YouTube".
      *    *** ＡＸ
             05                 PIC  X(006) VALUE
                 X"EFBCA1EFBCB8".
             05                 PIC  X(006) VALUE "/index".
      *    *** ＭｉｓｓＡＶ　
             05                 PIC  X(021) VALUE
                 X"EFBCADEFBD89EFBD93EFBD93EFBCA1EFBCB6E38080".

      *    *** 女優名
           03  WK-TEST54-PIN2-6.
             05                 PIC  X(012) VALUE SPACE.

           03  WK-TEST54-PIN2-7.
             05                 PIC  X(010) VALUE " 05.html !".

      *    *** 女優名
           03  WK-TEST54-PIN2-8.
             05                 PIC  X(012) VALUE SPACE.

           03  WK-TEST54-PIN2-9.
             05                 PIC  X(004) VALUE " 05,".

           03  WK-TEST104-1.
             05                 PIC  X(004) VALUE "REM ".
      *    *** SJIS
             05                 PIC  X(014) VALUE "ＭｉｓｓＡＶ　".

           03  WK-TEST104-2.
      *    *** 女優名
             05                 PIC  X(012) VALUE SPACE.

           03  WK-TEST104-3.
             05                 PIC  X(003) VALUE " 02".

      *    *** 初期値 MODE=AA   (ANK=>ANK)
           03  WK-MODE         PIC  X(002) VALUE "AA".
      *    *** 初期値 HENKAN=SU (SJIS=>UTF8)
           03  WK-HENKAN       PIC  X(006) VALUE "SU".
           03  WK-POT2-REC     PIC  X(1000) VALUE SPACE.
           03  WK-POT3-REC.
             05  WK-POT3-ID    PIC  X(001) VALUE SPACE.
             05  WK-POT3-NO    PIC  9(005) VALUE ZERO.
      *    *** ＭｉｓｓＡＶ　
             05                PIC  X(021) VALUE
                 X"EFBCADEFBD89EFBD93EFBD93EFBCA1EFBCB6E38080".
             05  WK-POT3-NAME  PIC  X(073) VALUE SPACE.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

           COPY    CPDECODE05  REPLACING ==:##:== BY ==WDE05==.

       01  SAVE-AREA.
           03  SV-PIN2-CNT     BINARY-LONG SYNC VALUE ZERO.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.
           03  P2              BINARY-LONG SYNC VALUE ZERO.
           03  P3              BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-SETSUMI      PIC  X(001) VALUE "N".
           03  SW-SETSUMI2     PIC  X(001) VALUE "N".
           03  SW-EXPANSION    PIC  X(001) VALUE "N".
           03  SW-ACCEPT4      PIC  X(001) VALUE "N".
           03  SW-YES          PIC  X(001) VALUE "N".
           03  SW-FIRST        PIC  X(001) VALUE "Y".
           03  SW-UN           PIC  X(001) VALUE "N".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
      *    *** WRITE POT1
                   PERFORM S100-10     THRU    S100-EX
      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

           IF      WK-ACCEPT5  =       "PA" OR "DA"
                   IF      WK-ACCEPT5  =       "PA"
      *    *** python 実行
                           PERFORM S110-10     THRU    S110-EX
                   ELSE
      *    *** CLOSE POT1
                           PERFORM S014-10     THRU    S014-EX
                   END-IF
           ELSE
                   IF      WK-ACCEPT5  =       "PN"
      *    *** TEST147 実行
                           PERFORM S210-10     THRU    S210-EX
                   ELSE
                           CONTINUE
                   END-IF

      *    *** CLOSE POT1
                   PERFORM S014-10     THRU    S014-EX
           END-IF

      *    *** TEST10,TEST134 又は TEST144 実行
           PERFORM S120-10     THRU    S120-EX



      *    *** PIN2 : TEST54.PIN2 の変更　A:女優の時、
      *    *** Y:ページ無し
           IF      WK-ACCEPT4  =       "A"
                                    OR "Y"

      *    *** TEST54.PIN2 に女優無い時
                   PERFORM S134-10     THRU    S134-EX

      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX

                   PERFORM UNTIL SW-EXPANSION = "Y"
                              OR WK-PIN2-EOF = HIGH-VALUE

      *    *** TEST54.PIN2 データ変更
                           PERFORM S130-10     THRU    S130-EX
      *    *** READ PIN2
                           PERFORM S030-10     THRU    S030-EX
                   END-PERFORM

      *    *** Y:ページ無しで、女優名登録がPIN2に無い時、SW-EXPANSION=N
      *    *** なので追加情報チェックする
                   IF      WK-ACCEPT4  =       "Y"
                           IF      SW-EXPANSION =      "N"
      *    *** WK-POT2-REC 追加情報チェック
                                   PERFORM S136-10     THRU    S136-EX
                           END-IF
                   END-IF

      *    *** CLOSE PIN2 OPEN PIN2
                   PERFORM S012-10     THRU    S012-EX

                   MOVE    "N"         TO      SW-FIRST
      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX

                   PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE

      *    *** S130 でヒットしない時、SV-PIN2-CNT=ZERO S134 でWK-POT2-REC
      *    *** 初期値セット済
      *    *** ヒットした時、SV-PIN2-CNT に値が入り、PIN2から削除される
      *    *** 編集後レコードは、
      *    *** PIN2 EXPANSION 直後にWRITEされる
                           IF      WK-PIN2-CNT2 =      SV-PIN2-CNT
                                   CONTINUE
                           ELSE
      *    *** TEST54.PIN2 変更 => POT2-REC
                                   PERFORM S132-10     THRU    S132-EX
                           END-IF

      *    *** READ PIN2
                           PERFORM S030-10     THRU    S030-EX
                   END-PERFORM
           END-IF

      *    *** READ PIN3
           PERFORM S040-10     THRU    S040-EX

           PERFORM UNTIL WK-PIN3-EOF = HIGH-VALUE
                      OR SW-SETSUMI2 = "Y"

      *    *** TEST103.PRM1 変更
                   PERFORM S140-10     THRU    S140-EX

      *    *** READ PIN3
                   PERFORM S040-10     THRU    S040-EX
           END-PERFORM



           IF      SW-SETSUMI  =       "N"

      *    *** READ PIN4
                   PERFORM S050-10     THRU    S050-EX

                   PERFORM UNTIL WK-PIN4-EOF = HIGH-VALUE

      *    *** C.TEST104_1A.bat 既存分
                           PERFORM S150-10     THRU    S150-EX

      *    *** READ PIN4
                           PERFORM S050-10     THRU    S050-EX
                   END-PERFORM

      *    *** C.TEST104_1A.bat 追加分
                   PERFORM S152-10     THRU    S152-EX
           END-IF



      *    *** COPY POT2 実行
           PERFORM S160-10     THRU    S160-EX

           IF      SW-SETSUMI  =       "N"
      *    *** COPY POT3,POT4 実行
                   PERFORM S162-10     THRU    S162-EX
           END-IF



      *    *** TEST104,TEST53,TEST54 実行
           PERFORM S170-10     THRU    S170-EX

           IF      WK-ACCEPT5  =       "PA" OR "PN"
      *    *** A:女優の時のみ,TEST74 実行する
                   IF      WK-ACCEPT4  =       "A"
      *    *** TEST10,TEST74,TEST53,TEST54 実行
      *    *** 実行止める
      *                     PERFORM S180-10     THRU    S180-EX
                           CONTINUE
                   END-IF

      *    *** COPY2 実行
                   PERFORM S190-10     THRU    S190-EX

      *    *** DEL 実行
                   PERFORM S200-10     THRU    S200-EX
           END-IF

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

           MOVE    "OPEN  "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       POT1-REC

           ACCEPT  WK-ARGUMENT-NUMBER FROM ARGUMENT-NUMBER

           EVALUATE WK-ARGUMENT-NUMBER
               WHEN 5
                   ACCEPT  WK-ACCEPT1 FROM ARGUMENT-VALUE
                   ACCEPT  WK-ACCEPT2 FROM ARGUMENT-VALUE
                   ACCEPT  WK-ACCEPT3 FROM ARGUMENT-VALUE
                   ACCEPT  WK-ACCEPT4 FROM ARGUMENT-VALUE
                   ACCEPT  WK-ACCEPT5 FROM ARGUMENT-VALUE
               WHEN OTHER
                   DISPLAY WK-PGM-NAME " WK-ARGUMENT-NUMBER ERROR="
                           WK-ARGUMENT-NUMBER
                   DISPLAY WK-PGM-NAME 
                           " ARGUMENT-VALUE ５個指定"
                    " >TEST140"
                   ' "https://missav.ai/ja/actresses/女優名&page= PPPP"'
                    " 女優名 A PA <=例 PPPP=ページＮｏ＋１　又は"
                    " 女優名_ID Y PN <= ページ無しの時、httpsは 特定の"
                    "動画url、IDはタイトルIDなどを指定"
                   STOP    RUN
           END-EVALUATE

           MOVE     SPACE      TO      WK-URL
           MOVE     ZERO       TO      WK-URL-LEN
           UNSTRING WK-ACCEPT1
                    DELIMITED BY SPACE
                    INTO
                    WK-URL COUNT WK-URL-LEN
           END-UNSTRING

           IF      WK-URL-LEN  =      ZERO
                OR WK-URL (1:1) =     SPACE
                   MOVE    SPACE       TO      WK-URL
                   MOVE    1           TO      WK-URL-LEN
           END-IF

           MOVE     SPACE      TO      WK-NAME
           MOVE     ZERO       TO      WK-NAME-LEN
      *    *** SJIS
           UNSTRING WK-ACCEPT3
                    DELIMITED BY SPACE
                    INTO
                    WK-NAME COUNT WK-NAME-LEN
           END-UNSTRING

           IF      WK-NAME-LEN =       ZERO
                OR WK-NAME (1:1) =     SPACE
                   MOVE    SPACE       TO      WK-NAME
                   MOVE    1           TO      WK-NAME-LEN
           END-IF

           IF      WK-ACCEPT4  =       "Y"
                   IF      WK-ACCEPT5  =       "PN" OR "DN"
                           CONTINUE
                   ELSE
                           DISPLAY WK-PGM-NAME 
                                   " ACCEPT4=Y で"
                                   " ACCEPT5=PN OR DN 以外指定して"
                                   "います 指定に誤り無いですか？" 
                           STOP    RUN
                   END-IF

                   MOVE    SPACE       TO      WK-NAME2
                                               WK-ID
                   MOVE    ZERO        TO      WK-NAME2-LEN
                                               WK-ID-LEN
                                               WK-UN-CNT

                   INSPECT WK-ACCEPT3 TALLYING
                           WK-UN-CNT FOR ALL "_"
                   IF      WK-UN-CNT   NOT =   ZERO
                           UNSTRING WK-ACCEPT3
                                    DELIMITED BY "_" OR SPACE
                                    INTO
                                    WK-NAME2      COUNT WK-NAME2-LEN
                                    WK-ID         COUNT WK-ID-LEN
                   END-IF

                   IF      WK-NAME2-LEN =      ZERO
                        OR WK-NAME2 (1:1) =    SPACE
                           MOVE    SPACE       TO      WK-NAME2
                           MOVE    1           TO      WK-NAME2-LEN
                   END-IF

                   IF      WK-ID-LEN   =       ZERO
                        OR WK-ID (1:1) =       SPACE
                           MOVE    SPACE       TO      WK-ID
                           MOVE    1           TO      WK-ID-LEN
                   END-IF
           END-IF

           MOVE    9           TO      P
           MOVE    '"'         TO      WK-TEST147-EXEC (P:1)
           ADD     1           TO      P

           MOVE    WK-URL-LEN  TO      L
           MOVE    WK-URL      TO      WK-TEST147-EXEC (P:L)
           ADD     L           TO      P

           MOVE    '" '        TO      WK-TEST147-EXEC (P:2)
           ADD     2           TO      P

           MOVE    WK-NAME-LEN TO      L
           MOVE    WK-NAME     TO      WK-TEST147-EXEC (P:L)
           ADD     L           TO      P

      *    *** TEST103.PRM1 MISSAV 用 IDチェック
           IF      WK-ACCEPT4  =       "A" OR "G" OR "K" OR "L"
                                    OR "M" OR "S" OR "T" OR "Y"
                   MOVE    WK-ACCEPT4  TO      WK-PIN4-F-NAME (12:1)
           ELSE
                   DISPLAY WK-PGM-NAME 
                           " TEST103.PRM1 MISSAV 用 ID エラー"
                           " WK-ACCEPT4=" WK-ACCEPT4
                   STOP    RUN
           END-IF

      *    *** ACCEPT 第5　パラメータチェック
           IF      WK-ACCEPT5  =       "PA" OR "PN"
      *    *** デバック用
                                    OR "DA" OR "DN"
                   CONTINUE
           ELSE
                   DISPLAY WK-PGM-NAME 
                           " ARGUMENT 5 PARA ERROR"
                           " WK-ACCEPT5=" WK-ACCEPT5
                   DISPLAY WK-PGM-NAME " PA:PAGE有り、PN:PAGE無しを指定"
                           " DA,DN デバック用、Python実行しない、"
                           " 削除しない"
                   STOP    RUN
           END-IF

           OPEN    INPUT       PIN1-F
                               PIN2-F
                               PIN3-F
                               PIN4-F
                   OUTPUT      POT1-F
                               POT2-F
                               POT3-F
                               POT4-F

           MOVE    "O"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

      *****     CALL "COBDUMP" USING  WK-DATA
           .
       S010-EX.
           EXIT.

      *    *** CLOSE PIN2 OPEN PIN2
       S012-10.

           CLOSE   PIN2-F
           OPEN    INPUT       PIN2-F

           MOVE    LOW-VALUE   TO      WK-PIN2-EOF
           MOVE    ZERO        TO      WK-PIN2-CNT2
           .
       S012-EX.
           EXIT.

      *    *** CLOSE POT1
       S014-10.

           CLOSE   POT1-F
           .
       S014-EX.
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

                   IF     SW-FIRST =     "Y"
                          ADD     1          TO      WK-PIN2-CNT
                   ELSE
                          ADD     1          TO      WK-PIN2-CNT2
                   END-IF
           END-READ
           .
       S030-EX.
           EXIT.

      *    *** READ PIN3
       S040-10.

           READ    PIN3-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN3-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN3-CNT
           END-READ
           .
       S040-EX.
           EXIT.

      *    *** READ PIN4
       S050-10.

           READ    PIN4-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN4-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN4-CNT
           END-READ
           .
       S050-EX.
           EXIT.

      *    *** WRITE POT1
       S100-10.

           IF      WK-PIN1-CNT =       10
                   MOVE    "CHANGE"    TO      WDE05-ID
                   MOVE    WK-HENKAN   TO      WDE05-HENKAN
                   MOVE    WK-MODE     TO      WDE05-MODE
                   MOVE    100         TO      WDE05-BUF1-LEN
                   MOVE    WK-PIN1-CNT TO      WDE05-BUF1-CNT
      *    *** 女優名 ＳＪＩＳ＝＞ＵＴＦ８に変換
                   CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                               WK-ACCEPT3
                                               WK-UTF8

                   PERFORM VARYING I FROM 1 BY 1
                           UNTIL WK-ACCEPT3 (I:1) = SPACE
      *    *** BAT SJIS
                           MOVE    WK-ACCEPT3 (I:1) TO
                                              WK-TEST10-EXEC  (I + 15:1)
                                              WK-TEST134-EXEC (I + 15:1)
                                              WK-TEST144-EXEC (I + 15:1)

                                              WK-DEL1-EXEC    (I + 15:1)
                                              WK-DEL2-EXEC    (I + 30:1)

                                              WK-COPY4-EXEC   (I + 15:1)
                                              WK-COPY5-EXEC   (I + 31:1)
                   END-PERFORM
                   MOVE   '.html'      TO     WK-TEST10-EXEC  (I + 15:5)
                                              WK-TEST134-EXEC (I + 15:5)
                                              WK-TEST144-EXEC (I + 15:5)

                                              WK-DEL1-EXEC    (I + 15:5)
                   MOVE   '.PIN1"'     TO     WK-DEL2-EXEC    (I + 30:6)

                   MOVE   '.html'      TO     WK-COPY4-EXEC   (I + 15:5)
                   MOVE   '.PIN1"'     TO     WK-COPY5-EXEC   (I + 31:6)

                   MOVE    34          TO      P
                   MOVE    ZERO        TO      WK-UTF8-LEN
                   MOVE    ZERO        TO      WK-UTF8-NAME2-LEN
                   MOVE    SPACE       TO      WK-UTF8-NAME2
                   MOVE    "N"         TO      SW-UN
                   PERFORM VARYING I FROM 1 BY 1
                           UNTIL WK-UTF8 (I:1) = SPACE
      *    *** PYTHON UTF8
                           MOVE    WK-UTF8 (I:1) TO    PIN1-REC  (P:1)
                           ADD     1           TO      WK-UTF8-LEN
                           ADD     1           TO      P

                           IF      WK-UTF8 (I:1) =     "_"
                                   MOVE    "Y"         TO      SW-UN
                           END-IF
                           IF      SW-UN       =       "N"
                                   MOVE    WK-UTF8 (I:1) TO
                                           WK-UTF8-NAME2 (I:1)
                                   ADD     1           TO
                                           WK-UTF8-NAME2-LEN
                           END-IF
                   END-PERFORM
                   MOVE   '.html")'    TO      PIN1-REC (P:7)

                   IF      WK-UTF8-LEN =       ZERO
                           DISPLAY WK-PGM-NAME " DECODE05 変換エラー"
                                   " WK-UTF8-LEN=" WK-UTF8-LEN
                   END-IF
           END-IF

           IF      WK-PIN1-CNT =       11
                   MOVE    13          TO      P
                   PERFORM VARYING I FROM 1 BY 1
                           UNTIL WK-ACCEPT1 (I:1) = SPACE
                           MOVE    WK-ACCEPT1 (I:1) TO PIN1-REC (P:1)
                           ADD     1           TO      P
                   END-PERFORM
                   MOVE    "'"         TO      PIN1-REC (P:1)
           END-IF

      *    *** PAGE SET
           IF      WK-PIN1-CNT =       21
                   MOVE    WK-ACCEPT2  TO      PIN1-REC (26:4)
           END-IF

           WRITE   POT1-REC    FROM    PIN1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S100-EX.
           EXIT.

      *    *** python 実行
       S110-10.

           CLOSE   POT1-F

           CALL    "SYSTEM"    USING   WK-PYTHON-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " python SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF
           .
       S110-EX.
           EXIT.

      *    *** TEST10,TEST134 実行
       S120-10.

           CALL    "SYSTEM"    USING   WK-TEST10-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST10 S120-10"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           IF      WK-ACCEPT5  =       "PA" OR "DA"
                   CALL    "SYSTEM"    USING   WK-TEST134-EXEC
           ELSE
                   CALL    "SYSTEM"    USING   WK-TEST144-EXEC
           END-IF

           IF      RETURN-CODE NOT =   ZERO
               IF      WK-ACCEPT5  =       "PA" OR "DA"
                   DISPLAY WK-PGM-NAME " BAT TEST134 SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
               ELSE
                   DISPLAY WK-PGM-NAME " BAT TEST144 SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
               END-IF
               STOP    RUN
           END-IF
           .
       S120-EX.
           EXIT.

      *    *** TEST54.PIN2 変更
       S130-10.

           MOVE     SPACE      TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
           MOVE     ZERO       TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
           UNSTRING PIN2-REC
                    DELIMITED BY ","
                    INTO
                    WK-ITEM1 COUNT WK-ITEM1-LEN
                    WK-ITEM2 COUNT WK-ITEM2-LEN
                    WK-ITEM3 COUNT WK-ITEM3-LEN
           END-UNSTRING

      *    *** には他の用途のデータも保存されているため、"," 無いデータ
      *    *** もあるため、データ修正しておく

           IF      WK-ITEM1-LEN =      ZERO
                OR WK-ITEM1 (1:1) =    SPACE
                   MOVE    SPACE       TO      WK-ITEM1
                   MOVE    1           TO      WK-ITEM1-LEN
           END-IF

           IF      WK-ITEM2-LEN =      ZERO
                OR WK-ITEM2 (1:1) =    SPACE
                   MOVE    SPACE       TO      WK-ITEM2
                   MOVE    1           TO      WK-ITEM2-LEN
           END-IF

           IF      WK-ITEM3-LEN =      ZERO
                OR WK-ITEM3 (1:1) =    SPACE
                   MOVE    SPACE       TO      WK-ITEM3
                   MOVE    1           TO      WK-ITEM3-LEN
           END-IF

           MOVE     SPACE      TO      WK-UTF82
           MOVE     ZERO       TO      WK-UTF82-LEN
           IF      WK-ACCEPT4 =       "Y"
                   IF       WK-UN-CNT  NOT =   ZERO
                            UNSTRING WK-UTF8
                                DELIMITED BY "_"
                                INTO
                                WK-UTF82 COUNT WK-UTF82-LEN
                   END-IF
           END-IF

           IF      WK-UTF82-LEN =      ZERO
                OR WK-UTF82 (1:1) =    SPACE
                   MOVE    SPACE       TO      WK-UTF82
                   MOVE    1           TO      WK-UTF82-LEN
           END-IF

           IF      WK-ITEM1-LEN NOT =  ZERO
            AND (( WK-ACCEPT4 = "A"
               AND WK-UTF8 (1:WK-UTF8-LEN) = WK-ITEM1 (1:WK-UTF8-LEN)
               AND WK-UTF8-LEN = WK-ITEM1-LEN )
              OR ( WK-ACCEPT4 = "Y"
               AND WK-UTF82 (1:WK-UTF82-LEN) = WK-ITEM1 (1:WK-UTF82-LEN)
               AND WK-UTF82-LEN = WK-ITEM1-LEN ))

      *    *** すでに作成済か？
               IF      WK-ITEM3 (1:5) = "file:"

                   MOVE    PIN2-REC    TO      WK-POT2-REC
                   MOVE    WK-PIN2-LEN TO      P2
                   ADD     1           TO      P2

                   MOVE    WK-PIN2-CNT TO      SV-PIN2-CNT

      *    *** SW-EXPANSION="Y"はPIN2 EXPANSION の配下に女優名が」有り
      *    *** "file:"を持つ
                   MOVE    "Y"         TO      SW-EXPANSION

      *    *** SW-SETSUMI="Y" はPIN2に"file:"有り
      *    *** POT3,POT4 出力済であるとし、"Y"にする
                   MOVE    "Y"         TO      SW-SETSUMI
               ELSE
                   MOVE    SPACE       TO      WK-POT2-REC

      *    *** 女優名 UTF8
                   MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) TO
                           WK-POT2-REC (1:WK-ITEM1-LEN)
                   COMPUTE P2 = WK-ITEM1-LEN + 1

                   MOVE    ","        TO      WK-POT2-REC (P2:1)
                   ADD     1          TO      P2

      *    *** IMG
                   MOVE    WK-ITEM2 ( 1:WK-ITEM2-LEN) TO 
                           WK-POT2-REC (P2:WK-ITEM2-LEN)
                   ADD     WK-ITEM2-LEN TO     P2

      *    *** ",file:///C:/Users/koko/OneDrive/..."
                   MOVE    WK-TEST54-PIN2-1 TO 
                           WK-POT2-REC (P2:96)
                   ADD     96          TO      P2

      *    *** 女優名 UTF8
                   MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) TO 
                           WK-POT2-REC (P2:WK-ITEM1-LEN)
                   ADD     WK-ITEM1-LEN TO   P2

      *    *** " 02.html !".
                   MOVE    WK-TEST54-PIN2-3 TO 
                           WK-POT2-REC (P2:10)
                   ADD     10          TO      P2

      *    *** 女優名 UTF8
                   MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) TO 
                           WK-POT2-REC (P2:WK-ITEM1-LEN)
                   ADD     WK-ITEM1-LEN TO   P2

      *    *** " 02,file:///C:/Users/koko/OneDrive/..."
                   MOVE    WK-TEST54-PIN2-5 TO 
                           WK-POT2-REC (P2:99)
                   ADD     99          TO      P2

      *    *** 女優名 UTF8
                   MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) TO 
                           WK-POT2-REC (P2:WK-ITEM1-LEN)
                   ADD     WK-ITEM1-LEN TO   P2

      *    *** " 05.html !".
                   MOVE    WK-TEST54-PIN2-7 TO 
                           WK-POT2-REC (P2:10)
                   ADD     10          TO      P2

      *    *** 女優名 UTF8
                   MOVE    WK-ITEM1 (1:WK-ITEM1-LEN) TO 
                           WK-POT2-REC (P2:WK-ITEM1-LEN)
                   ADD     WK-ITEM1-LEN TO   P2

      *    *** " 05,"
                   MOVE    WK-TEST54-PIN2-9 TO 
                           WK-POT2-REC (P2:4)
                   ADD     4           TO      P2

                   MOVE    WK-PIN2-CNT TO      SV-PIN2-CNT

                   MOVE    "Y"         TO      SW-EXPANSION
      *    *** POT3,POT4 出力無しであるとし、"N"にする
                   MOVE    "N"         TO      SW-SETSUMI
               END-IF

      *    *** WK-POT2-REC 追加情報チェック
               PERFORM S136-10     THRU    S136-EX
           ELSE
                   CONTINUE
           END-IF
           .
       S130-EX.
           EXIT.

      *    *** TEST54.PIN2 変更 => POT2-REC
       S132-10.

           IF      PIN2-REC (1:9) =    "EXPANSION"

                   WRITE   POT2-REC    FROM    PIN2-REC
                   ADD     1           TO      WK-POT2-CNT

      *    *** 変更後、EXPANSION の次のレコードに出力
                   WRITE   POT2-REC    FROM    WK-POT2-REC
                   ADD     1           TO      WK-POT2-CNT
           ELSE
      *    *** その他のレコードそのまま出力
                   WRITE   POT2-REC    FROM    PIN2-REC
                   ADD     1           TO      WK-POT2-CNT
           END-IF
           .
       S132-EX.
           EXIT.
           .

      *    *** TEST54.PIN2 に女優無い時
       S134-10.

      *    *** S130-10 でWK-POT2-REC が作成されない時、このレコードが、
      *    *** PIN2 EXPANSION 直後にWRITEされる
      *    *** このレコードが出力される時、SV-PIN2-CNT=ZERO である
      *    *** PIN2 に女優名登録無し、IMGはスペースセット

           MOVE    SPACE       TO      WK-POT2-REC

           IF      WK-ACCEPT4  =       "Y"
      *    *** 女優名のみセット
                   MOVE    WK-UTF8-NAME2 (1:WK-UTF8-NAME2-LEN) TO
                           WK-POT2-REC (1:WK-UTF8-NAME2-LEN)
                   COMPUTE P2 = WK-UTF8-NAME2-LEN + 1
           ELSE
                   MOVE    WK-UTF8 (1:WK-UTF8-LEN) TO
                           WK-POT2-REC (1:WK-UTF8-LEN)
                   COMPUTE P2 = WK-UTF8-LEN + 1
           END-IF

           MOVE    ","         TO      WK-POT2-REC (P2:1)
           ADD     1           TO      P2

           MOVE    SPACE       TO      WK-POT2-REC (P2:1)
           ADD     1           TO      P2

           MOVE    WK-TEST54-PIN2-1 TO WK-POT2-REC (P2:96)
           ADD     96          TO      P2

           IF      WK-ACCEPT4  =       "Y"
      *    *** 女優名のみセット
                   MOVE    WK-UTF8-NAME2 (1:WK-UTF8-NAME2-LEN) TO
                           WK-POT2-REC (P2:WK-UTF8-NAME2-LEN)
                   ADD     WK-UTF8-NAME2-LEN TO      P2
           ELSE
                   MOVE    WK-UTF8 (1:WK-UTF8-LEN) TO 
                           WK-POT2-REC (P2:WK-UTF8-LEN)
                   ADD     WK-UTF8-LEN TO      P2
           END-IF

           MOVE    WK-TEST54-PIN2-3 TO WK-POT2-REC (P2:10)
           ADD     10          TO      P2

           IF      WK-ACCEPT4  =       "Y"
      *    *** 女優名のみセット
                   MOVE    WK-UTF8-NAME2 (1:WK-UTF8-NAME2-LEN) TO
                           WK-POT2-REC (P2:WK-UTF8-NAME2-LEN)
                   ADD     WK-UTF8-NAME2-LEN TO      P2
           ELSE
                   MOVE    WK-UTF8 (1:WK-UTF8-LEN) TO 
                           WK-POT2-REC (P2:WK-UTF8-LEN)
                   ADD     WK-UTF8-LEN TO      P2
           END-IF

           MOVE    WK-TEST54-PIN2-5 TO WK-POT2-REC (P2:99)
           ADD     99          TO      P2

           IF      WK-ACCEPT4  =       "Y"
      *    *** 女優名のみセット
                   MOVE    WK-UTF8-NAME2 (1:WK-UTF8-NAME2-LEN) TO
                           WK-POT2-REC (P2:WK-UTF8-NAME2-LEN)
                   ADD     WK-UTF8-NAME2-LEN TO      P2
           ELSE
                   MOVE    WK-UTF8 (1:WK-UTF8-LEN) TO 
                           WK-POT2-REC (P2:WK-UTF8-LEN)
                   ADD     WK-UTF8-LEN TO      P2
           END-IF

           MOVE    WK-TEST54-PIN2-7 TO WK-POT2-REC (P2:10)
           ADD     10          TO      P2

           IF      WK-ACCEPT4  =       "Y"
      *    *** 女優名のみセット
                   MOVE    WK-UTF8-NAME2 (1:WK-UTF8-NAME2-LEN) TO
                           WK-POT2-REC (P2:WK-UTF8-NAME2-LEN)
                   ADD     WK-UTF8-NAME2-LEN TO      P2
           ELSE
                   MOVE    WK-UTF8 (1:WK-UTF8-LEN) TO 
                           WK-POT2-REC (P2:WK-UTF8-LEN)
                   ADD     WK-UTF8-LEN TO      P2
           END-IF

           MOVE    WK-TEST54-PIN2-9 TO WK-POT2-REC (P2:4)
           ADD     4           TO      P2
           .
       S134-EX.
           EXIT.

      *    *** WK-POT2-REC 追加情報チェック
       S136-10.

      *    *** Y:ページ無しの時、女優名_ID PIN2に無い時追加する
      *    *** 女優名_ID で作成するが、WK-ITEM1-LEN は女優名のみの長さ
      *    *** なのでヒットする

           IF      WK-ACCEPT4  =       "Y"
      *    *** ACCEPT3 に"_" あったか？
                   MOVE    ZERO        TO      WK-ID-CNT
                   IF      WK-ID-LEN NOT = ZERO
                           IF      WK-UN-CNT   NOT =   ZERO
                                   INSPECT PIN2-REC TALLYING
                                           WK-ID-CNT 
                                           FOR ALL WK-ID (1:WK-ID-LEN)
                           END-IF
                   END-IF

      *    *** WK-ID-CNT <> ZERO は既にPOT3,POT4 出力済,
      *    *** PIN2に"file:"有りの時、WK-SETSUMI="Y" でも問題ないはず
      *    *** ID PIN2に登録無し
                   IF      WK-ID-CNT    =      ZERO
                           DISPLAY WK-PGM-NAME " WK-ID-CNT=" WK-ID-CNT
                                   " 女優名_ID Y PIN2 に追加"

      *    *** 未登録のID 追加 
                           MOVE    "./index"   TO    WK-POT2-REC (P2:7)
                           ADD     7           TO      P2

      *    *** ＭｉｓｓＡＶ　
                           MOVE
                 X"EFBCADEFBD89EFBD93EFBD93EFBCA1EFBCB6E38080" TO
                                    WK-POT2-REC (P2:21)
                           ADD     21          TO      P2

      *    *** 女優名+ID
                           MOVE    WK-UTF8     TO
                                   WK-POT2-REC (P2:WK-UTF8-LEN)
                           ADD     WK-UTF8-LEN TO      P2

                           MOVE    " 02.html !"     TO
                                   WK-POT2-REC (P2:10)
                           ADD     10          TO      P2

      *    *** 女優名+ID
                           MOVE    WK-UTF8     TO
                                   WK-POT2-REC (P2:WK-UTF8-LEN)
                           ADD     WK-UTF8-LEN TO      P2

                           MOVE    " 02,./index"     TO
                                   WK-POT2-REC (P2:11)
                           ADD     11          TO      P2

      *    *** ＭｉｓｓＡＶ　
                           MOVE
                 X"EFBCADEFBD89EFBD93EFBD93EFBCA1EFBCB6E38080" TO
                                    WK-POT2-REC (P2:21)
                           ADD     21          TO      P2

      *    *** 女優名+ID
                           MOVE    WK-UTF8     TO
                                   WK-POT2-REC (P2:WK-UTF8-LEN)
                           ADD     WK-UTF8-LEN TO      P2

                           MOVE    " 05.html !"     TO
                                   WK-POT2-REC (P2:10)
                           ADD     10          TO      P2

      *    *** 女優名+ID
                           MOVE    WK-UTF8     TO
                                   WK-POT2-REC (P2:WK-UTF8-LEN)
                           ADD     WK-UTF8-LEN TO      P2

                           MOVE    " 05,"      TO
                                   WK-POT2-REC (P2:4)
                           ADD     4           TO      P2

      *                     MOVE    WK-PIN2-CNT TO      SV-PIN2-CNT
      *                     MOVE    "Y"         TO      SW-EXPANSION
      *    *** WK-SETSUMI="Y" はPIN2に"file:"有りだが、追加ID有りで"N"にする
      *    *** POT3,POT4 COPY 必要
                           MOVE    "N"         TO      SW-SETSUMI

                   END-IF
           END-IF
           .
       S136-EX.
           EXIT.

      *    *** TEST103.PRM1 変更
       S140-10.

           IF       PIN3-REC (1:1) = WK-ACCEPT4
                AND PIN3-REC (28:WK-UTF8-LEN) = WK-UTF8 (1:WK-UTF8-LEN)
                AND WK-PIN3-LEN - 27 = WK-UTF8-LEN

                   MOVE    PIN3-REC (1:1) TO   WK-POT3-ID
                   MOVE    PIN3-REC (2:5) TO   WK-POT3-NO
                   MOVE    "Y"         TO      SW-SETSUMI2
                                               SW-SETSUMI
           ELSE

               IF  WK-ACCEPT4  =       PIN3-REC (1:1)
                   MOVE    "Y"         TO      SW-ACCEPT4
                   MOVE    PIN3-REC (2:5) TO   WK-NO

                   WRITE   POT3-REC    FROM    PIN3-REC
                   ADD     1           TO      WK-POT3-CNT
               ELSE

      *    *** 同じIDの最後に今回分追加
                   IF      SW-ACCEPT4  =       "Y"
                       AND WK-PIN3-LEN =       ZERO
                           MOVE    WK-ACCEPT4  TO      WK-POT3-ID
                           COMPUTE WK-POT3-NO = WK-NO-9 + 1
                           MOVE    WK-UTF8     TO      WK-POT3-NAME

                           WRITE   POT3-REC    FROM    WK-POT3-REC
                           ADD     1           TO      WK-POT3-CNT
                           MOVE    "N"         TO      SW-ACCEPT4
      *    *** 通常はA を先に登録し、Y をいくつか登録する
      *    *** WK-ACCEPT4=Y 登録時、PIN2に女優名、"file:"が登録されるため、
      *    *** その後、WK-ACCEPT4=A を登録すると、POT3,POT4 出力しない為
      *    *** SW-SETSUMI=N にする
                           MOVE    "N"         TO      SW-SETSUMI
                   END-IF

                   WRITE   POT3-REC    FROM    PIN3-REC
                   ADD     1           TO      WK-POT3-CNT
               END-IF
           END-IF
           .
       S140-EX.
           EXIT.

      *    *** C.TEST104_1A.bat 既存分
       S150-10.

           WRITE   POT4-REC    FROM    PIN4-REC
           ADD     1           TO      WK-POT4-CNT
           .
       S150-EX.
           EXIT.

      *    *** C.TEST104_1A.bat 追加分
       S152-10.

      *    *** 02

           MOVE    SPACE       TO      POT4-REC
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           MOVE    WK-TEST104-1 TO     POT4-REC
           MOVE    19          TO      P3

      *    *** SJIS 女優名セット
           MOVE    WK-NAME (1:WK-NAME-LEN) TO
                   POT4-REC (P3:WK-NAME-LEN)
           ADD     WK-NAME-LEN TO   P3

           MOVE    " 02"       TO      POT4-REC (P3:4)
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           MOVE    WK-TEST10-EXEC TO   POT4-REC
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           IF      WK-ACCEPT5  =       "PA" OR "DA"
                   MOVE    WK-TEST134-EXEC TO  POT4-REC
           ELSE
                   MOVE    WK-TEST144-EXEC TO  POT4-REC
           END-IF
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           MOVE    "TEST104 "  TO      POT4-REC
           MOVE    WK-POT3-REC (1:6) TO POT4-REC (9:6)
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           MOVE    "TEST53 032 02" TO  POT4-REC
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           MOVE    "TEST54  "  TO      POT4-REC
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

      *    *** 05

           MOVE    SPACE       TO      POT4-REC
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           MOVE    WK-TEST104-1 TO     POT4-REC
           MOVE    19          TO      P3

      *    *** SJIS
           MOVE    WK-NAME (1:WK-NAME-LEN) TO
                   POT4-REC (P3:WK-NAME-LEN)
           ADD     WK-NAME-LEN TO   P3

           MOVE    " 05"       TO      POT4-REC (P3:4)
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           MOVE    "TEST53 032 05" TO  POT4-REC
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT

           MOVE    "TEST54  "  TO      POT4-REC
           WRITE   POT4-REC
           ADD     1           TO      WK-POT4-CNT
           .
       S152-EX.
           EXIT.

      *    *** COPY POT2 実行
       S160-10.

      *    *** PIN2 : TEST54.PIN2 の変更　A:女優の時

           IF      WK-ACCEPT4  =       "A"
                   CLOSE   POT2-F

                   DISPLAY WK-COPY1-EXEC
                   CALL    "SYSTEM"    USING   WK-COPY1-EXEC

                   IF      RETURN-CODE NOT =   ZERO
                           DISPLAY WK-PGM-NAME " BAT COPY1 SYSTEM ERROR"
                                   " RETURN-CODE=" RETURN-CODE
                           STOP    RUN
                   END-IF
           ELSE

      *    *** Y:ページ無しの時、Y:PIN2に女優名登録済とする
               IF      WK-ACCEPT4  =       "Y"

      *    *** ACCEPT3 の女優名_ID に下線"_"が有り(WK-UN-CNT NOT = ZERO)、
      *    *** ID が PIN2 に登録無い時(WK-ID-CNT = ZERO) のみ、COPY実行
                   IF      WK-UN-CNT   NOT =   ZERO
                       AND WK-ID-CNT   =       ZERO

                       CLOSE   POT2-F

                       DISPLAY WK-COPY1-EXEC
                       CALL    "SYSTEM"    USING   WK-COPY1-EXEC

                       IF      RETURN-CODE NOT =   ZERO
                           DISPLAY WK-PGM-NAME " BAT COPY1 SYSTEM ERROR"
                                   " RETURN-CODE=" RETURN-CODE
                           STOP    RUN
                       END-IF
                   ELSE
                       CLOSE   POT2-F
                   END-IF
               ELSE
                   CLOSE   POT2-F
               END-IF
           END-IF
           .
       S160-EX.
           EXIT.

      *    *** COPY POT3,POT4 実行
       S162-10.

           CLOSE   POT3-F
                   POT4-F

           DISPLAY WK-COPY2-EXEC
           CALL    "SYSTEM"    USING   WK-COPY2-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT COPY2 SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           MOVE    WK-ACCEPT4  TO      WK-COPY3-EXEC (33:1)
           DISPLAY WK-COPY3-EXEC

           CALL    "SYSTEM"    USING   WK-COPY3-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT COPY3 SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF
           .
       S162-EX.
           EXIT.

      *    *** TEST104,TEST53,TEST54 実行
       S170-10.

      *    *** 02

      *    *** TEST104 は1回実行
           MOVE    WK-POT3-REC (1:6) TO WK-TEST104-EXEC (9:6)
           CALL    "SYSTEM"    USING   WK-TEST104-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST104"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           MOVE    "02"        TO      WK-TEST53-EXEC (12:2)
           CALL    "SYSTEM"    USING   WK-TEST53-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST53 S170-10 "
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL    "SYSTEM"    USING   WK-TEST54-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST54 S170-10"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF



      *    *** 05

           MOVE    "05"        TO      WK-TEST53-EXEC (12:2)
           CALL    "SYSTEM"    USING   WK-TEST53-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST53 S170-10 "
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL    "SYSTEM"    USING   WK-TEST54-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST54 S170-10"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF
           .
       S170-EX.
           EXIT.

      *    *** TEST10,TEST74,TEST53,TEST54 実行
       S180-10.

           CALL    "SYSTEM"    USING   WK-TEST10-EXEC2

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST10 S180-10"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL    "SYSTEM"    USING   WK-TEST74-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST74 S180-10"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL    "SYSTEM"    USING   WK-TEST53-EXEC2

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST53 S180-10"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           CALL    "SYSTEM"    USING   WK-TEST54-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST54 S180-10"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           .
       S180-EX.
           EXIT.

      *    *** COPY2 実行
       S190-10.

      *    *** html のバックアップ止める

      *     DISPLAY WK-COPY4-EXEC
      *     CALL    "SYSTEM"    USING   WK-COPY4-EXEC

      *     IF      RETURN-CODE NOT =   ZERO
      *             DISPLAY WK-PGM-NAME " BAT COPY4 SYSTEM ERROR"
      *                     " RETURN-CODE=" RETURN-CODE
      *             STOP    RUN
      *     END-IF

           DISPLAY WK-COPY5-EXEC
           CALL    "SYSTEM"    USING   WK-COPY5-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT COPY5 SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF
           .
       S190-EX.
           EXIT.

      *    *** DEL 実行
       S200-10.

           DISPLAY WK-DEL1-EXEC
           CALL    "SYSTEM"    USING   WK-DEL1-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT DEL1 SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF

           DISPLAY WK-DEL2-EXEC
           CALL    "SYSTEM"    USING   WK-DEL2-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT DEL2 SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF
           .
       S200-EX.
           EXIT.

      *    *** TEST147 実行
       S210-10.

           CALL    "SYSTEM"    USING   WK-TEST147-EXEC

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME " BAT TEST147"
                           " SYSTEM ERROR"
                           " RETURN-CODE=" RETURN-CODE
                   STOP    RUN
           END-IF
           .
       S210-EX.
           EXIT.

      *    *** CLOSE
       S900-10.

           CLOSE   PIN1-F
                   PIN2-F
                   PIN3-F
                   PIN4-F

      *    *** 別の場所でCLOSE
      *             POT1-F
           IF      SW-SETSUMI  =       "Y"
      *             CLOSE   POT2-F
                   CLOSE   POT3-F
                           POT4-F
           END-IF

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
           MOVE    WK-PIN2-CNT2 TO     WK-PIN2-CNT-E
           DISPLAY WK-PGM-NAME " PIN2 件数 = " WK-PIN2-CNT-E
                   " (" WK-PIN2-F-NAME ")"
           MOVE    WK-PIN3-CNT TO      WK-PIN3-CNT-E
           DISPLAY WK-PGM-NAME " PIN3 件数 = " WK-PIN3-CNT-E
                   " (" WK-PIN3-F-NAME ")"
           MOVE    WK-PIN4-CNT TO      WK-PIN4-CNT-E
           DISPLAY WK-PGM-NAME " PIN4 件数 = " WK-PIN4-CNT-E
                   " (" WK-PIN4-F-NAME ")"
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
