      *    *** YouTibe html ｗｉｋｉ汎用 作成
      *    ***
      *    *** TEST53 TEST55 TEST56 TEST57 TEST70 TEST74 TEST78 TEST83
      *    ***   ↓     ↓     ↓     ↓     ↓     ↓     ↓     ↓
      *    *** TEST54 TEST53 TEST53 TEST53 TEST53 TEST53 TEST53 TEST53
      *    ***          ↓     ↓     ↓     ↓     ↓     ↓     ↓
      *    ***        TEST54 TEST54 TEST54 TEST54 TEST53 TEST54 TEST54
      *    ***
      *    *** TEST53 01-12
      *    *** TEST55 13 芸能人 ひらがな順
      *    *** TEST56 14 2000年代生まれの女優 名前順、誕生日順
      *    *** TEST57 15 アイドル大図鑑（グループ順）、（名前順)
      *    *** TEST60 18 XVI 国別
      *    *** TEST74 24 Qosmio_DIR
      *    *** TEST70 21 XVI （女優分）
      *    *** TEST78 25 XVI2
      *    *** TEST83 28 expo_jam_2018
      *    *** TEST89 29 DMM 検索結果　画像拡大表示
      *    *** TEST70 30 XVIS (その他分）
      *    *** TEST70 32 Youtube 動画サムネイル拡大

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST54.

       ENVIRONMENT             DIVISION.
       CONFIGURATION           SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.

       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST104 用 PRM1
       SELECT PRM1-F           ASSIGN   WK-PRM1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** ｗｉｋｉデータ　ＵＴＦ８
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** X,instagram等 データ
       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** HTML データ
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PRM1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PRM1-LEN.
       01  PRM1-REC.
           03  PRM1-ID         PIC  X(006).
           03  PRM1-NAME       PIC  X(094).

       FD  PIN1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03  FILLER          PIC  X(1000).

       FD  PIN2-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03  FILLER          PIC  X(10000).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03  FILLER          PIC  X(1000).

       WORKING-STORAGE         SECTION.

       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST54  ".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST53.POT1".

           03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST54.PIN2".
      *     03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST54.POT1".
           03  WK-PRM1-F-NAME  PIC  X(032) VALUE "TEST103.PRM1".
           03  WK-POT1-F-NAME.
             05              PIC X(023) VALUE "C:/Users/koko/OneDrive/".
             05                PIC X(012) VALUE "ドキュメント".
             05                PIC X(013) VALUE "/HTML/YouTube".
             05  WK-POT1-F-NAME22 PIC X(004) VALUE "汎用".
             05                PIC X(006) VALUE "/index".
             05  WK-POT1-F-NAME21 PIC X(200) VALUE SPACE.
           03  WK-POT1-F-NAME31 PIC X(200) VALUE SPACE.

           03  WK-PRM1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN2-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PRM1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PRM1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-CNT2    BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PRM1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN1-CNT2-E  PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

      *    *** YouTube
           03  WK-TITLE-HEAD.
             05                PIC  X(200) VALUE SPACE.

           03  WK-TITLE2       PIC  X(200) VALUE SPACE.
           03  WK-SITE-TBL.
             05  WK-SITE       OCCURS 20
                               PIC  X(200) VALUE SPACE.
           03  WK-KENSAKU      PIC  X(200) VALUE SPACE.
           03  WK-KENSAKU2     PIC  X(200) VALUE SPACE.
           03  WK-WIDTH        PIC  9(002) VALUE 8.
           03  WK-K2           PIC  9(010) VALUE ZERO.

           03  WK-TITLE        PIC  X(1000) VALUE SPACE.
           03  WK-TITLE-X      PIC  X(1000) VALUE SPACE.
           03  WK-TITLE-A      PIC  X(1000) VALUE SPACE.
           03  WK-TITLE-A1     PIC  X(1000) VALUE SPACE.
           03  WK-TITLE-A2     PIC  X(1000) VALUE SPACE.
           03  WK-TITLE-A3     PIC  X(1000) VALUE SPACE.
           03  WK-TITLE-A3-2     PIC  X(1000) VALUE SPACE.
           03  WK-ITEM3        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM4        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM5        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM5-R      REDEFINES WK-ITEM5.
             05  WK-ITEM5-9    PIC  9(005).
             05                PIC  X(395).
           03  WK-ITEM5-E.
      *    *** 順位:
             05                PIC  X(007) VALUE X"E9A086E4BD8D3A".
             05  WK-ITEM5-E-9  PIC  ZZZZ9  VALUE ZERO.
           03  WK-ITEM6        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM7        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM8        PIC  X(1000) VALUE SPACE.
           03  WK-ITEM21       PIC  X(100) VALUE SPACE.
           03  WK-ITEM22       PIC  X(100) VALUE SPACE.
           03  WK-ITEM23       PIC  X(100) VALUE SPACE.
           03  WK-ITEM24       PIC  X(100) VALUE SPACE.
           03  WK-ITEM25       PIC  X(100) VALUE SPACE.
           03  WK-TITLE-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE2-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE2-LEN-MAX BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE-A-LEN  BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE-A1-LEN BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE-A2-LEN BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE-A3-LEN BINARY-LONG SYNC VALUE ZERO.
           03  WK-TITLE-A3-2-LEN BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM6-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM7-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM8-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM21-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM22-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM23-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM24-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM25-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-LEFT-POS     PIC  9(004) VALUE ZERO.
           03  WK-SU           PIC  ZZZ,ZZZ,ZZ9 VALUE ZERO.
           03  WK-SITE-LEN     OCCURS 20
                               BINARY-LONG SYNC VALUE ZERO.
           03  WK-KENSAKU2-LEN BINARY-LONG SYNC VALUE ZERO.
           03  WK-IDX          PIC  9(005) VALUE ZERO.
           03  WK-COUNT-1      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-2      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-3      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-4      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-5      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-6      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-7      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-8      BINARY-LONG SYNC VALUE ZERO.
           03  WK-COUNT-9      BINARY-LONG SYNC VALUE ZERO.
           03  WK-PREV-X.
             05  WK-PREV       PIC  9(004) VALUE ZERO.
           03  WK-NEXT-X.
             05  WK-NEXT       PIC  9(004) VALUE ZERO.

           03  WK-TITLE-MAX    BINARY-LONG SYNC VALUE ZERO.
           03  WK-SITE-LEN-MAX BINARY-LONG SYNC VALUE ZERO.
           03  WK-JYAPARI-CNT  BINARY-LONG SYNC VALUE ZERO.
           03  WK-FILE         PIC  X(003) VALUE SPACE.
           03  WK-JYUNI.
             05                PIC  X(006) VALUE X"E9A086E4BD8D".
             05                PIC  X(003) VALUE " : ".
             05  WK-JYUNI1     PIC  X(004) VALUE SPACE.
      *    *** 日本の女優一覧2000年代生まれ（誕生日順）
           03  WK-2000JYOYU. 
        05 PIC X(020) VALUE X"E697A5E69CACE381AEE5A5B3E584AAE4B880E8A6".
        05 PIC X(020) VALUE X"A732303030E5B9B4E4BBA3E7949FE381BEE3828C".
            05 PIC X(018) VALUE X"EFBC88E8AA95E7949FE697A5E9A086EFBC89".
           03  WK-SHIROUTO.
        05 PIC X(020) VALUE X"202D20E7B4A0E4BABAE381A8E38381E383A3E383".
        05 PIC X(019) VALUE X"B3E3838DE383ABE381AEE3839AE383BCE382B8".
           03  WK-URL          PIC  X(200) VALUE SPACE.
           03  WK-SITE-NAME    PIC  X(200) VALUE SPACE.
           03  WK-URL-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-SITE-NAME-LEN BINARY-LONG SYNC VALUE ZERO.
           03  WK-MODEL-CHANNELS.
      *    *** のモデル・チャンネルのページ 
             05  PIC  X(020) VALUE
                 X"E381AEE383A2E38387E383ABE383BBE38381E383".
             05  PIC  X(022) VALUE
                 X"A3E383B3E3838DE383ABE381AEE3839AE383BCE382B8".
      *    *** aduxviチャンネル・イメージ
           03  WK-CHANNEL-IMAGE.
             05  PIC  X(018) VALUE
                 X"616475787669E38381E383A3E383B3E3838D".
             05  PIC  X(018) VALUE
                 X"E383ABE383BBE382A4E383A1E383BCE382B8".
      *    *** aduxviプロフィール・アニメ
           03  WK-PROFILE-ANIME.
             05  PIC  X(018) VALUE
                 X"616475787669E38397E383ADE38395E382A3".
             05  PIC  X(018) VALUE
                 X"E383BCE383ABE383BBE382A2E3838BE383A1".

           03  WK-META1.
             05                PIC  X(020) VALUE "<meta http-equiv='Ca".
             05                PIC  X(020) VALUE "che-Control' content".
             05                PIC  X(020) VALUE "='no-cache, no-store".
             05                PIC  X(019) VALUE ", must-revalidate'>".
           03  WK-META2.
             05                PIC  X(020) VALUE "<meta http-equiv='Pr".
             05                PIC  X(020) VALUE "agma' content='no-ca".
             05                PIC  X(005) VALUE "che'>".
           03  WK-META3.
             05                PIC  X(020) VALUE "<meta http-equiv='Ex".
             05                PIC  X(019) VALUE "pires' content='0'>".

           03  WK-META4.
             05                PIC  X(040) VALUE
                 "<meta name='viewport' content='width=dev".
             05                PIC  X(030) VALUE 
                 "ice-width, initial-scale=1.0'>".

           03  WK-ARGUMENT-NUMBER BINARY-LONG SYNC VALUE ZERO.
           03  WK-ACCEPT
             05  WK-ACCEPT1    PIC  X(001) VALUE SPACE.
           03  WK-ACCEPT2      PIC  X(003) VALUE SPACE.
           03  WK-ENDHTML1.
             05                PIC  X(035) VALUE
                 "</tr></table><a href='#top'>TOP</a>".
           03  WK-ENDHTML2.
             05                PIC  X(008) VALUE
                 "<script>".
           03  WK-ENDHTML3.
             05                PIC  X(005) VALUE
                 "  // ".
             05                PIC  X(027) VALUE
      *    *** ページ内のすべての
        X"E3839AE383BCE382B8E58685E381AEE38199E381B9E381A6E381AE".
      *    *** imgタグを取得して
             05                PIC  X(024) VALUE
                 X"696D67E382BFE382B0E38292E58F96E5BE97E38197E381A6".
      *    *** ドメインを書き換える
             05                PIC  X(030) VALUE
        X"E38389E383A1E382A4E383B3E38292E69BB8E3818DE68F9BE38188E3828B".
           03  WK-ENDHTML4.
             05                PIC  X(051) VALUE
                 "  document.querySelectorAll('img').forEach(img => {".
           03  WK-ENDHTML5.
             05                PIC  X(005) VALUE SPACE.
             05                PIC  X(063) VALUE
       "img.src = img.src.replace('://fourhoi.com', '://d.surrit.com');"
           .
           03  WK-ENDHTML6.
             05                PIC  X(005) VALUE
                 "  });".
           03  WK-ENDHTML7.
             05                PIC  X(009) VALUE
                 "</script>".
           03  WK-ENDHTML8.
             05                PIC  X(014) VALUE
                 "</body></html>".

      *    *** 初期値 MODE=AA   (ANK=>ANK)
           03  WK-MODE         PIC  X(002) VALUE "AA".
      *    *** 初期値 HENKAN=SU (UTF8=>SJIS)
           03  WK-HENKAN       PIC  X(002) VALUE "US".

      *    *** 変換前 が入っているデータ
      * 01  WDE03-BUF1          PIC  X(001) ANY LENGTH.

      *    *** 変換前のデータの長さ
       01  WDE03-BUF1-LEN      BINARY-LONG SYNC VALUE ZERO.

      *    *** 16進数 変換後 が入っているデータ
      *    *** 富士通のNETCOBOLの資料によると、項目最大長は64770バイトである
       01  WDE03-BUF2.
      *    *** LLL...
           03  WDE03-BUF2-L-TBL.
             05  WDE03-BUF2-L  OCCURS 65536
                               PIC  X(001) VALUE SPACE.
      *    *** RRR...
           03  WDE03-BUF2-R-TBL.
             05  WDE03-BUF2-R  OCCURS 65536
                               PIC  X(001) VALUE SPACE.
      *    *** LRLR...
           03  WDE03-BUF2-LR-TBL.
             05  WDE03-BUF2-LR-TBL2 OCCURS 65536.
               07  WDE03-BUF2-L2 PIC  X(001) VALUE SPACE.
               07  WDE03-BUF2-R2 PIC  X(001) VALUE SPACE.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

           COPY    CPDECODE05  REPLACING ==:##:== BY ==WDE05==.

           COPY    CPDECODE08  REPLACING ==:##:== BY ==WDE08==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I2              BINARY-LONG SYNC VALUE ZERO.
           03  I3              BINARY-LONG SYNC VALUE ZERO.
           03  I4              BINARY-LONG SYNC VALUE ZERO.
           03  I4-MAX          BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  J2              BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  K2              BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  L2              BINARY-LONG SYNC VALUE ZERO.
           03  L3              BINARY-LONG SYNC VALUE ZERO.
           03  L4              BINARY-LONG SYNC VALUE ZERO.
           03  L5              BINARY-LONG SYNC VALUE ZERO.
           03  M               BINARY-LONG SYNC VALUE ZERO.
           03  N               BINARY-LONG SYNC VALUE ZERO.
           03  N2              BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.
           03  Q               BINARY-LONG SYNC VALUE ZERO.
           03  Q1              BINARY-LONG SYNC VALUE ZERO.
           03  R               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-SEARCH       PIC  X(001) VALUE "N".
           03  SW-WA           PIC  X(001) VALUE "N".
           03  SW-CHANGE       PIC  X(001) VALUE "N".
           03  SW-TIE-UP       PIC  X(001) VALUE "N".
           03  SW-DO           PIC  X(001) VALUE "N".
           03  SW-WO           PIC  X(001) VALUE "N".
           03  SW-IDOLZUKAN    PIC  X(001) VALUE "N".
           03  SW-YOUTUBE.
             05  SW-YOUTUBE1   PIC  X(001) VALUE "N".
             05  SW-YOUTUBE2   PIC  X(001) VALUE "N".
           03  SW-FIRST        PIC  X(001) VALUE "Y".
           03  SW-MISSAV       PIC  X(001) VALUE "N".
           03  SW-MISSAV2      PIC  X(001) VALUE "N".
           03  SW-XVI          PIC  X(001) VALUE "N".
           03  SW-DMM          PIC  X(001) VALUE "N".
           03  SW-JYOYU-A      PIC  X(001) VALUE "N".

       01  TBL-AREA1.
           03  TBL01-AREA      OCCURS 15000
                               ASCENDING KEY IS TBL01-TITLE2
                               INDEXED BY TBL01-IDX.
             05  TBL01-TITLE2  PIC  X(1000) VALUE HIGH-VALUE.
      *       05  TBL01-TITLE2-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-IMG     PIC  X(200) VALUE HIGH-VALUE.
             05  TBL01-IMG-LEN BINARY-LONG SYNC VALUE ZERO.
      *    *** PIN2 X,instagram
             05  TBL01-SITE    OCCURS 20
                               PIC  X(400) VALUE SPACE.
             05  TBL01-SITE-LEN OCCURS 20
                               BINARY-LONG SYNC VALUE ZERO.
       01  TBL-AREA2.
           03  TBL02-AREA      OCCURS 1000.
             05  TBL02-ID      PIC  X(006) VALUE HIGH-VALUE.
             05  TBL02-NAME    PIC  X(094) VALUE HIGH-VALUE.

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN 1
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

      *    *** READ PRM1
           PERFORM S080-10     THRU    S080-EX

           PERFORM UNTIL WK-PRM1-EOF = HIGH-VALUE
                   IF      WK-PRM1-LEN =       ZERO
                        OR PRM1-REC (1:1) =    SPACE
                           CONTINUE
                   ELSE
      *    *** PRM1 TBL02 SET
                         PERFORM S082-10     THRU    S082-EX
                   END-IF
      *    *** READ PRM1
                   PERFORM S080-10     THRU    S080-EX
           END-PERFORM

      *    *** コード変換 UTF8=>SJIS
           PERFORM S040-10     THRU    S040-EX

      *    *** OPEN 2
           PERFORM S012-10     THRU    S012-EX

      *    *** WRITE POT1 (HTML 前データ出力)
           PERFORM S050-10     THRU    S050-EX



      *    *** READ PIN2
           PERFORM S030-10     THRU    S030-EX

           PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE
                   IF      WK-PIN2-LEN =       ZERO
      *    *** ＊＊＊
                        OR PIN2-REC (1:9) =    X"EFBC8AEFBC8AEFBC8A"
                        OR PIN2-REC (1:1) =    SPACE
                        OR PIN2-REC (1:1) =    "*"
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



      *    *** #NN link 出力
           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
                   EVALUATE PIN1-REC (1:1)
                       WHEN "%"
                           CONTINUE
                       WHEN "#"
      *    *** #NN レコード編集3
                           PERFORM S130-10     THRU    S130-EX
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE
      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト２一覧
      *    *** 49=中国系アーティスト３一覧
           IF      WK-FILE     =       "047" OR "048" OR "049"
                   MOVE    "</p>"      TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

      *    *** CLOSE,OPEN PIN1
           PERFORM S060-10     THRU    S060-EX



      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
                   EVALUATE TRUE
                       WHEN PIN1-REC (1:1) = "$"
                           CONTINUE
                       WHEN PIN1-REC (1:1) = "%"
                           CONTINUE
                       WHEN PIN1-REC (1:1) = "#"
                           IF      PIN1-REC (1:5) =    "#0001"
      *    *** #NN レコード編集1
                                   PERFORM S110-10     THRU    S110-EX
                           ELSE
                               IF      PIN1-REC (10:10) =   "#aduxvi-br"
                                                         OR "#aduDMM-br"
                                                         OR "#MissAV-br"
                                                         OR "#Minnan-br"
                                   CONTINUE
                               ELSE
      *    *** #NN レコード編集2
                                   PERFORM S120-10     THRU    S120-EX
                               END-IF
                           END-IF
      *    *** (1:1) = SPACE はカット
                       WHEN PIN1-REC (1:1) = " " AND 
      *    *** 32=Youtube 動画サムネイル拡大
      *    *** 34=ＤＭＭ 動画サムネイル拡大
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大

                            (WK-FILE NOT = "032" AND "034"
                                       AND "062"
                            )
                           CONTINUE
                       WHEN OTHER
      *    *** <td> データ出力
                           IF      WK-TITLE     =      SPACE
                               OR( WK-ACCEPT2   =      "N05"
                              AND WK-TITLE (WK-TITLE-LEN - 2:3) = " 05")
                                   CONTINUE
                           ELSE
                                   PERFORM S100-10     THRU    S100-EX
                           END-IF
                   END-EVALUATE
      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

      *    *** WRITE POT1 (HTML 後データ出力)
           PERFORM S070-10     THRU    S070-EX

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
                               PRM1-F

           MOVE    "O"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           MOVE    "OPEN  "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       POT1-REC

           MOVE    "OPEN  "    TO      WDE08-ID
           CALL    "DECODE08"  USING   WDE08-DECODE08-AREA

           SET     TBL01-IDX   TO      1

           ACCEPT  WK-ARGUMENT-NUMBER FROM ARGUMENT-NUMBER

           EVALUATE WK-ARGUMENT-NUMBER
               WHEN ZERO
                   CONTINUE

               WHEN 1
                   ACCEPT  WK-ACCEPT FROM ARGUMENT-VALUE

               WHEN 2
                   ACCEPT  WK-ACCEPT  FROM ARGUMENT-VALUE
                   ACCEPT  WK-ACCEPT2 FROM ARGUMENT-VALUE

               WHEN OTHER
                   DISPLAY WK-PGM-NAME " WK-ARGUMENT-NUMBER ERROR="
                           WK-ARGUMENT-NUMBER
                   DISPLAY WK-PGM-NAME 
                           " 指定無しか、１個か２個まで指定可"
                   DISPLAY WK-PGM-NAME 
                           " TEST54 S <=例 スマホ用にimg編集"
                   DISPLAY WK-PGM-NAME 
                           " TEST54 S N05 <=例 スマホ用にimg編集"
                           " 05の表示削除"
                   STOP    RUN
           END-EVALUATE

      *    *** MISSAV 用 スマホ、タブレット用にimg指定 image/XXX.jpg にする
           IF      WK-ARGUMENT-NUMBER =   ZERO
                   CONTINUE
           ELSE
                   IF      WK-ACCEPT1  =       "S"
                           DISPLAY WK-PGM-NAME 
                                   " MISSAV 用 スマホ用index 作成"
                                   " >TEST54 S WK-ACCEPT1=" WK-ACCEPT1
                       IF  WK-ARGUMENT-NUMBER =   2
                           IF      WK-ACCEPT2  =       "N05"
                               DISPLAY WK-PGM-NAME 
                                   " >TEST54 S N05"
                                   " WK-ACCEPT1=" WK-ACCEPT1
                                   " WK-ACCEPT2=" WK-ACCEPT2
                           ELSE
                               DISPLAY WK-PGM-NAME 
                                   " MISSAV 用 スマホ用index 作成"
                                   " 第２ARGUMENT-VALUEはN05のみ指定可"
                                   " 05のタイトルを削除して出力"
                                   " WK-ACCEPT2=" WK-ACCEPT2
                               STOP    RUN
                           END-IF
                       ELSE
                           CONTINUE
                   ELSE
                           DISPLAY WK-PGM-NAME 
                                   "  MISSAV 用 スマホ用index 作成"
                                   " >TEST54 S WK-ACCEPT1=" WK-ACCEPT1
                                   " 第１ARGUMENT-VALUEはSのみ指定可"
                                   " スマホ用html作成"
                          STOP    RUN
                   END-IF
           END-IF

      *****     CALL "COBDUMP" USING  WK-DATA
           .
       S010-EX.
           EXIT.

      *    *** OPEN 2
       S012-10.

           EVALUATE TRUE
      *    *** XVI
               WHEN WK-FILE = "021"
      *    *** 世界の女優一覧
                           OR "018"
      *    *** XVI2
                           OR "025"
      *    *** XVIS
                           OR "030"
                   MOVE    "ＡＩ" TO  WK-POT1-F-NAME22

      *    *** DMM
               WHEN WK-FILE = "022"
      *    *** DMM 検索 渚みつき
                           OR "029"
      *    *** 34=DMM 動画サムネイル拡大
                                    OR "034"
                   MOVE    "ＡＤ" TO  WK-POT1-F-NAME22

      *    *** 50=MissAV
               WHEN WK-FILE = "050"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                           OR "062"
      *    *** 66 MissAV 女優リスト ランク順
                                    OR "066"
                   MOVE    "ＡＸ" TO  WK-POT1-F-NAME22

      *    *** 65 みんなのAV.com 検索結果 画像拡大
               WHEN WK-FILE = "065"
                   MOVE    "ＡＭ" TO  WK-POT1-F-NAME22
           END-EVALUATE

           DISPLAY WK-PGM-NAME " OPEN POT1=" WK-POT1-F-NAME

           OPEN    OUTPUT      POT1-F
           .
       S012-EX.
           EXIT.

      *    *** READ PIN1
       S020-10.

           READ    PIN1-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT  AT  END
                   IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                   ELSE
                           MOVE    ",,,,,,,,"     TO
                                   PIN1-REC (WK-PIN1-LEN + 1:8)
                           ADD     8           TO      WK-PIN1-LEN
                   END-IF

                   IF      SW-FIRST    =       "Y"
                       ADD     1           TO      WK-PIN1-CNT
                   ELSE
                       ADD     1           TO      WK-PIN1-CNT2
                   END-IF

                   MOVE    SPACE       TO      WK-TITLE
                                               WK-TITLE-A
                                               WK-ITEM3
                                               WK-ITEM4
                                               WK-ITEM5
                                               WK-ITEM6
                                               WK-ITEM7
                                               WK-ITEM8

                   MOVE    ZERO        TO      WK-TITLE-LEN
                                               WK-TITLE-A-LEN
                                               WK-ITEM3-LEN
                                               WK-ITEM4-LEN
                                               WK-ITEM5-LEN
                                               WK-ITEM6-LEN
                                               WK-ITEM7-LEN
                                               WK-ITEM8-LEN

                   UNSTRING PIN1-REC
                           DELIMITED BY ","
                           INTO
                           WK-TITLE    COUNT WK-TITLE-LEN
                           WK-TITLE-A  COUNT WK-TITLE-A-LEN
                           WK-ITEM3    COUNT WK-ITEM3-LEN
                           WK-ITEM4    COUNT WK-ITEM4-LEN
                           WK-ITEM5    COUNT WK-ITEM5-LEN
                           WK-ITEM6    COUNT WK-ITEM6-LEN
                           WK-ITEM7    COUNT WK-ITEM7-LEN
                           WK-ITEM8    COUNT WK-ITEM8-LEN

                   IF      WK-FILE     =       "001"
                       IF      WK-ITEM3-LEN >     500
      *    *** 500 を超える部分カッJ2
                               MOVE    500       TO      WK-ITEM3-LEN
                       END-IF
                   END-IF

                   IF      WK-TITLE-LEN >     1000
                       IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                       ELSE
                           DISPLAY WK-PGM-NAME
                           " PIN1 WK-TITLE レングスオーバー" 
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-TITLE-LEN=" WK-TITLE-LEN
                           STOP    RUN
                       END-IF
                   END-IF

                   IF      WK-TITLE-A-LEN >     1000
                       IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                       ELSE
                           DISPLAY WK-PGM-NAME
                           " PIN1 WK-TITLE-A レングスオーバー" 
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-TITLE-A-LEN=" WK-TITLE-A-LEN
                           STOP    RUN
                       END-IF
                   END-IF

                   IF      WK-ITEM3-LEN >     500
                       IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                       ELSE
                           DISPLAY WK-PGM-NAME
                           " PIN1 WK-ITEM3 レングスオーバー" 
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-ITEM3-LEN=" WK-ITEM3-LEN
                           STOP    RUN
                       END-IF
                   END-IF

                   IF      WK-ITEM4-LEN >     500
                       IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                       ELSE
                           DISPLAY WK-PGM-NAME
                           " PIN1 WK-ITEM4 レングスオーバー" 
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-ITEM4-LEN=" WK-ITEM4-LEN
                           STOP    RUN
                       END-IF
                   END-IF

                   IF      WK-ITEM5-LEN >     500
                       IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                       ELSE
                           DISPLAY WK-PGM-NAME
                           " PIN1 WK-ITEM5 レングスオーバー" 
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-ITEM5-LEN=" WK-ITEM5-LEN
                           STOP    RUN
                       END-IF
                   END-IF

                   IF      WK-ITEM6-LEN >     300
                       IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                       ELSE
                           DISPLAY WK-PGM-NAME
                           " PIN1 WK-ITEM6 レングスオーバー" 
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-ITEM6-LEN=" WK-ITEM6-LEN
                           STOP    RUN
                       END-IF
                   END-IF

                   IF      WK-ITEM7-LEN >     300
                       IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                       ELSE
                           DISPLAY WK-PGM-NAME
                           " PIN1 WK-ITEM7 レングスオーバー" 
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-ITEM7-LEN=" WK-ITEM7-LEN
                           STOP    RUN
                       END-IF
                   END-IF

                   IF      WK-ITEM8-LEN >     300
                       IF      PIN1-REC (1:1) = "%" OR "#" OR "$"
                           CONTINUE
                       ELSE
                           DISPLAY WK-PGM-NAME
                           " PIN1 WK-ITEM8 レングスオーバー" 
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                           " WK-ITEM8-LEN=" WK-ITEM8-LEN
                           STOP    RUN
                       END-IF
                   END-IF

      *    *** 後ろスペースカット
                   IF      WK-TITLE (WK-TITLE-LEN:1) = SPACE
                       AND WK-TITLE-LEN > 1
                           ADD     -1          TO      WK-TITLE-LEN
                       IF      WK-TITLE (WK-TITLE-LEN:1) = SPACE
                           AND WK-TITLE-LEN > 1
                             ADD     -1          TO      WK-TITLE-LEN
                       END-IF
                   END-IF
                   IF      WK-TITLE-A (WK-TITLE-A-LEN:1) = SPACE
                       AND WK-TITLE-A-LEN > 1
                           ADD     -1          TO      WK-TITLE-A-LEN
                       IF      WK-TITLE-A (WK-TITLE-A-LEN:1) = SPACE
                           AND WK-TITLE-A-LEN > 1
                           ADD     -1          TO      WK-TITLE-A-LEN
                       END-IF
                   END-IF

                   IF      WK-PIN1-CNT =       1
                           MOVE    PIN1-REC (2:2) TO     WK-WIDTH
                           MOVE    PIN1-REC (4:2) TO     SW-YOUTUBE
                           MOVE    PIN1-REC (6:3) TO     WK-FILE
      *    *** 21=XVI,22=DMM,30=XVIS
      *    *** 50=MissAV
      *    *** 上記のWK-FILEの時でtag-aより前は、横８列にする
                           IF      WK-FILE     =       "021" OR "022"
                                                    OR "030"
                                                    OR "050"
                                   MOVE    "08"        TO      WK-WIDTH
                           END-IF
                           MOVE    WK-TITLE (9:) TO      WK-TITLE-HEAD
                           IF      WK-TITLE-HEAD (1:27) =
      *    *** アイドル大図鑑（グ
               X"E382A2E382A4E38389E383ABE5A4A7E59BB3E99191EFBC88E382B0"
      *    *** 日本の女優一覧2000年代生まれ（誕生日順）
                               OR  WK-TITLE-HEAD (1:58) =  WK-2000JYOYU
                               OR  WK-TITLE-HEAD (1:07) =  "E-girls"
      *    *** 楽器分類別一覧
                               OR  ( PIN1-REC (6:3)       =  "019"
      *    *** XVI , DMM
                               OR  "021" OR "022"
      *    *** MissAV
                               OR  "050"
      *    *** 20=クラッシク作曲家
                               OR  "020"
      *    *** 23=お菓子系．ｃｏｍ
                               OR  "023"
      *    *** Qosmio
                               OR  "024"
      *    *** XVI2
                               OR  "025"
      *    *** 26=お菓子系２
                               OR  "026"
      *    *** XVIS
                               OR  "030"
      *    *** 31=YoutubeChannel
                               OR  "031"
      *    *** 32=Youtube 動画サムネイル拡大
                               OR  "032"
      *    *** 34=ＤＭＭ 動画サムネイル拡大
                               OR  "034"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                               OR  "062"
      *    *** WK-FILE=35-40 香港、中国、台湾 女性歌手、男性歌手
                               OR  "035" OR "036" OR "037"
                               OR  "038" OR "039" OR "040"
      *    *** 41=中国大陸女性アーティスト一覧
      *    *** 42=中国大陸男性アーティスト一覧
      *    *** 43=中国大陸グループ性アーティスト一覧
      *    *** 44=香港台湾女性アーティスト一覧
      *    *** 45=香港台湾男性アーティスト一覧
      *    *** 46=香港台湾グループアーティスト一覧
      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト２一覧
      *    *** 49=中国系アーティスト３一覧
                                OR "041" OR "042"
                                OR "043" OR "044" OR "045" 
                                OR "046" OR "047"
                                OR "048" OR "049"
      *    *** 01=ポピュラー音楽の音楽家一覧 (日本・グループ)
      *    *** 02=ポピュラー音楽の音楽家一覧 (日本・個人)
      *    *** 03=ポピュラー音楽の音楽家一覧 (日本以外・グループ)
      *    *** 04=ポピュラー音楽の音楽家一覧 (日本以外・個人)
      *    *** 05=韓国のガール・グループ
      *    *** 06=日本の女性アイドルグループ
      *    *** 07=日本の女性アイドル
                                OR "001" OR "002" OR "003" OR "004"
                                OR "005" OR "006" OR "007"
      *    *** 13=芸能人 名前順（女性・男性、女性、男性）
      *    *** 16=日本の女優一覧1990年代生まれ
      *    *** 17=日本の女優一覧
      *    *** 27=韓国女優
      *    *** 14=日本の女優一覧2000年代生まれ（名前順）
      *    *** 15=アイドル大図鑑 名前順、グループ順
      *    *** 52=Netflix
      *    *** 58=世界の国一覧
      *    *** 59=日本の観光地一覧
      *    *** 63=昭和アイドル
                                OR "013" OR "016" OR "017" OR "027"
                                OR "014" OR "015" OR "052" OR "058"
                                OR "059"
                                OR "063"
      *    *** 65 みんなのAV.com 検索結果 画像拡大
                                OR "065"
      *    *** 66 MissAV 女優リスト ランク順
                                OR "066"
      *    *** 67 美韓、韓国女優
                                OR "067"
                               )
                               MOVE    "Y"         TO      SW-IDOLZUKAN
                           END-IF

                           IF      WK-ACCEPT1 = "S"
                               IF      WK-FILE   =    "050" OR "062"
                                   CONTINUE
                               ELSE
                                   DISPLAY WK-PGM-NAME
                                           " ACCEPT 指定エラー"
                                           " 050,062(032) のみ指定可"
                               END-IF
                           END-IF
      *    *** 50=MissAV
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                   END-IF

                   IF      WK-ACCEPT1 = "S"
      *                 IF      WK-FILE   =    "050" OR "062"
                       IF      WK-FILE   =    "050"
                           IF  WK-TITLE-A (1:8) = "file:///"

                               MOVE WK-TITLE-A (70:) TO WK-TITLE-A3
                               MOVE WK-TITLE-A3 TO WK-TITLE-A
                               COMPUTE WK-TITLE-A-LEN
                                     = WK-TITLE-A-LEN - 69
                               IF    WK-TITLE-A (6:10) = "Minnano-av"
      *    *** 女優リスト 動画ランク順
                                OR ( WK-TITLE-A (27:16) =
                                X"E5A5B3E584AAE383AAE382B9E3838820"
                                 AND WK-TITLE-A (43:18) =
                               X"E58B95E794BBE383A9E383B3E382AFE9A086" )
                                OR   WK-TITLE-A (01:12) = "indexMissAV_"
                                     CONTINUE
                                ELSE
      *    *** TBL02 SEARCH 1
                                    PERFORM S022-10     THRU    S022-EX
                                END-IF
                           END-IF
                       END-IF
                   END-IF

                   IF      PIN1-REC (1:1) =      "#"
      *    *** 21=XVI,22=DMM,30=XVIS
      *    *** 50=MissAV
      *    *** 上記のWK-FILEの時でtag-a以降は、横６列にする
                       IF  (( WK-FILE     =       "021" 
      *    *** aduxvi　女優名あ
                          AND  PIN1-REC (10:21) = 
                         X"616475787669E38080E5A5B3E584AAE5908DE38182" )
                        OR  ( WK-FILE     =       "030"
      *    *** aduxvi　可愛いRED
                          AND  PIN1-REC (10:21) = 
                         X"616475787669E38080E58FAFE6849BE38184524544" )
                        OR    ( WK-FILE     =       "022"
      *    *** aduDMM　女優名あ
                          AND  PIN1-REC (10:21) = 
                         X"616475444D4DE38080E5A5B3E584AAE5908DE38182" )
      *                  OR    ( WK-FILE     =       "050"
      *    *** MissAV　女優名あ
      *                    AND  PIN1-REC (10:21) = 
      *                  X"4D6973734156E38080E5A5B3E584AAE5908DE38182" )
      *                  OR    ( WK-FILE     =       "050"
      *    *** MissAV　単体・巨乳　あ
      *                    AND  PIN1-REC (10:30) = 
      * X"4D6973734156E38080E58D98E4BD93E383BBE5B7A8E4B9B3E38080E38182" )
                                                           )
                         AND ( SW-FIRST    =       "N" )
                               MOVE    "06"        TO      WK-WIDTH
                       END-IF

                       IF      WK-FILE     =       "050"
      *    *** 50=MissAV
                         AND   SW-FIRST    =       "N"

                           EVALUATE TRUE
                               WHEN PIN1-REC (10:27) = 
      *    *** MissAV　女優　拡大　
       X"4D6973734156E38080E5A5B3E584AAE38080E68BA1E5A4A7E38080"
      *    *** あ
                               AND PIN1-REC (37:3) >= X"E38182"
      *    *** わ
                               AND PIN1-REC (37:3) <= X"E3828F"
                                   MOVE    "06"        TO      WK-WIDTH
                               WHEN PIN1-REC (10:27) = 
      *    *** MissAV　頁無　拡大　
       X"4D6973734156E38080E9A081E784A1E38080E68BA1E5A4A7E38080"
      *    *** あ
                               AND PIN1-REC (37:3) >= X"E38182"
      *    *** わ
                               AND PIN1-REC (37:3) <= X"E3828F"
                                   MOVE    "06"        TO      WK-WIDTH
                               WHEN PIN1-REC (10:18) = 
      *    *** MissAV　頁無　拡大　その他
       X"4D6973734156E38080E9A081E784A1E38080"
                                AND PIN1-REC (28:18) = 
       X"E68BA1E5A4A7E38080E3819DE381AEE4BB96"
                                   MOVE    "06"        TO      WK-WIDTH
                               WHEN PIN1-REC (10:27) = 
      *    *** MissAV　単体・巨乳　
       X"4D6973734156E38080E58D98E4BD93E383BBE5B7A8E4B9B3E38080" 
      *    *** あ
                               AND PIN1-REC (37:3) >= X"E38182"
      *    *** わ
                               AND PIN1-REC (37:3) <= X"E3828F"
                                   MOVE    "06"        TO      WK-WIDTH
                               WHEN PIN1-REC (10:21) = 
      *    *** MissAV　女優名あ
       X"4D6973734156E38080E5A5B3E584AAE5908DE38182"
                                  MOVE    "06"        TO      WK-WIDTH
                                  MOVE    "Y"         TO     SW-JYOYU-A
                               WHEN PIN1-REC (10:24) = 
      *    *** MissAV　男優　拡大
       X"4D6973734156E38080E794B7E584AAE38080E68BA1E5A4A7"
                                   MOVE    "08"        TO      WK-WIDTH
                               WHEN PIN1-REC (10:18) = 
      *    *** MissAV　女優名
       X"4D6973734156E38080E5A5B3E584AAE5908D"
                                   MOVE    "06"        TO      WK-WIDTH
                               WHEN PIN1-REC (10:21) = 
      *    *** MissAV　元ＡＫＢ
       X"4D6973734156E38080E58583EFBCA1EFBCABEFBCA2"
                                   MOVE    "06"        TO      WK-WIDTH
                               WHEN PIN1-REC (10:27) = 
      *    *** MissAV　男優名あーを
       X"4D6973734156E38080E794B7E584AAE5908DE38182E383BCE38292"
                                   MOVE    "08"        TO      WK-WIDTH
                               WHEN PIN1-REC (10:15) = 
      *    *** TEST74 で強制追加
      *    *** お気に入り
       X"E3818AE6B097E381ABE585A5E3828A"
                                   MOVE    "02"        TO      WK-WIDTH
                               WHEN WK-PIN1-LEN = 12
      *    *** あ
                               AND PIN1-REC (10:3) >= X"E38182"
      *    *** わ
                               AND PIN1-REC (10:3) <= X"E3828F"
                               AND SW-JYOYU-A = "Y"
                                       MOVE    "06"    TO      WK-WIDTH
                               WHEN OTHER
                                   IF      SW-JYOYU-A  =       "N"
                                       MOVE    "10"    TO      WK-WIDTH
      *                                 MOVE    "08"    TO      WK-WIDTH
      *                                 MOVE    "02"    TO      WK-WIDTH
                                   ELSE
      *    *** ビデオのサムネイル大きさ、ここを変更する
      *                                 MOVE    "01"    TO      WK-WIDTH
      *                                 MOVE    "06"    TO      WK-WIDTH
                                       MOVE    "04"    TO      WK-WIDTH
                                   END-IF
                           END-EVALUATE
                       END-IF

      *    *** シングル
                       IF PIN1-REC (9:12) = X"E382B7E383B3E382B0E383AB" 

      *    *** オリジナルアルバム
                       OR PIN1-REC (9:27) =
               X"E382AAE383AAE382B8E3838AE383ABE382A2E383ABE38390E383A0"

      *    *** ベストアルバム
                       OR PIN1-REC (9:21) =
               X"E38399E382B9E38388E382A2E383ABE38390E383A0"
                           MOVE    "Y"           TO      SW-CHANGE
                       ELSE
                           MOVE    "N"           TO      SW-CHANGE
                       END-IF
                   END-IF

                   IF      SW-CHANGE   =       "Y"
      *    *** 曲名を先頭にする
                       MOVE    WK-ITEM3    TO      WK-TITLE
                       MOVE    WK-ITEM3-LEN TO     WK-TITLE-LEN
                   END-IF

                   IF      PIN1-REC (1:1) =      "#"
      *    *** タイアップ
                           IF      PIN1-REC (9:15) =
                                   X"E382BFE382A4E382A2E38383E38397"
                           MOVE    "Y"           TO      SW-TIE-UP
                       ELSE
                           MOVE    "N"           TO      SW-TIE-UP
                       END-IF
                   END-IF

                   IF      SW-TIE-UP =       "Y"
      *    *** タイアップ、２項目無い時、曲名ないので、SPACEにする
                           IF      WK-TITLE-A (1:1) =      SPACE
                               MOVE    SPACE       TO      WK-TITLE
                           END-IF
                   END-IF

      *    *** ジャパリど　有
                   IF      PIN1-REC (1:5) =    "$DO=Y"
                           MOVE    "Y"         TO      SW-DO
                   END-IF

      *    *** ジャパリを　有
                   IF      PIN1-REC (1:5) =    "$WO=Y"
                           MOVE    "Y"         TO      SW-WO
                   END-IF

      *    *** 21=XVI,30=XVIS
      *    *** aduxvi女優名あーおRED
                   IF    ( WK-FILE     =        "021" OR "030" )
                       AND SW-FIRST    =        "N"
                       AND PIN1-REC (10:6) =    "aduxvi"
                       AND PIN1-REC (16:18) =
                           X"E5A5B3E584AAE5908DE38182E383BCE3818A"
                       AND PIN1-REC (34:3) =    "RED"
                           MOVE    "Y"         TO      SW-XVI
                   END-IF

      *    *** 22=DMM
      *    *** aduDMM女優名あーお
                   IF      WK-FILE     =        "022"
                       AND SW-FIRST    =        "N"
                       AND PIN1-REC (10:6) =    "aduDMM"
                       AND PIN1-REC (16:18) =
                           X"E5A5B3E584AAE5908DE38182E383BCE3818A"
                           MOVE    "Y"         TO      SW-DMM
                   END-IF

      *    *** 52=NETFLIX
                   IF      WK-FILE     =        "052"
      *    *** ジャパリあ
                       AND SW-FIRST    =        "N"
                       AND PIN1-REC (1:1) =     "#" 
                       AND PIN1-REC (10:3) =     X"E38182"
                       AND WK-PIN1-LEN  =       12
                           ADD     1            TO      WK-JYAPARI-CNT
                   END-IF
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** TBL02 SEARCH 1
       S022-10.

          MOVE    "N"         TO      SW-SEARCH
           PERFORM VARYING I4 FROM 1 BY 1
                   UNTIL I4 > I4-MAX
                      OR SW-SEARCH = "Y"
      *    *** WK-TITLE-A = indexＭｉｓｓＡＶ　あいださくら 02.html  ,
      *    *** " 02.html  " を取って比較する
      *    *** -TITLE-A の後ろのスペースカットしているので、-8にする
      *    *** INDEX=5+ 02.html=8=

      *    *** WK-TITLE-A にA0等あったら、優先してセットする
                   IF    ( WK-TITLE-A (WK-TITLE-A-LEN - 10:2) 
                                     = " A" OR " G" OR " K" OR " L"
                                    OR " M" OR " S" OR " T" OR " Y" )
                     AND ( WK-TITLE-A (WK-TITLE-A-LEN - 7:3)
                                     = " 02" OR " 05")
                           COMPUTE L5 = WK-TITLE-A-LEN - 16
                           MOVE    "Y"         TO      SW-SEARCH
      *    *** Ｍ(UTF8)漢字の所にセットするため、
                           MOVE    "index"    TO     WK-TITLE-A (1:5)
                           MOVE    WK-TITLE-A (WK-TITLE-A-LEN - 9:1) TO 
                                   WK-TITLE-A (6:1)
                           MOVE    WK-TITLE-A (WK-TITLE-A-LEN - 8:1) TO 
                                   WK-TITLE-A (7:1)
                           MOVE    "M"        TO     WK-TITLE-A (8:1)
                   ELSE
      *    *** その他はテーブルにあったら、セットする
                           COMPUTE L5 = WK-TITLE-A-LEN - 13
                           IF  TBL02-NAME (I4) (1:L5)= WK-TITLE-A (6:L5)
                               MOVE    "Y"         TO      SW-SEARCH
      *    *** Ｍ(UTF8)漢字の所にセットするため、
                               MOVE    "index"    TO   WK-TITLE-A (1:5)
                               MOVE    TBL02-ID (I4) (1:1) TO 
                                       WK-TITLE-A (6:1)
                               MOVE    TBL02-ID (I4) (4:1) TO 
                                       WK-TITLE-A (7:1)
                               MOVE    "M"        TO    WK-TITLE-A (8:1)
                           END-IF
                   END-IF
           END-PERFORM
           .
       S022-EX.
           EXIT.

      *    *** READ PIN2
       S030-10.

           MOVE    SPACE       TO      WK-TITLE2
                                       WK-SITE-TBL
           MOVE    ZERO        TO      WK-TITLE2-LEN
           PERFORM VARYING R FROM 1 BY 1
                   UNTIL R > 20
                   MOVE    ZERO        TO      WK-SITE-LEN (R)
           END-PERFORM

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
                           WK-SITE (001) COUNT WK-SITE-LEN (001)
                           WK-SITE (002) COUNT WK-SITE-LEN (002)
                           WK-SITE (003) COUNT WK-SITE-LEN (003)
                           WK-SITE (004) COUNT WK-SITE-LEN (004)
                           WK-SITE (005) COUNT WK-SITE-LEN (005)
                           WK-SITE (006) COUNT WK-SITE-LEN (006)
                           WK-SITE (007) COUNT WK-SITE-LEN (007)
                           WK-SITE (008) COUNT WK-SITE-LEN (008)
                           WK-SITE (009) COUNT WK-SITE-LEN (009)
                           WK-SITE (010) COUNT WK-SITE-LEN (010)
                           WK-SITE (011) COUNT WK-SITE-LEN (011)
                           WK-SITE (012) COUNT WK-SITE-LEN (012)
                           WK-SITE (013) COUNT WK-SITE-LEN (013)
                           WK-SITE (014) COUNT WK-SITE-LEN (014)
                           WK-SITE (015) COUNT WK-SITE-LEN (015)
                           WK-SITE (016) COUNT WK-SITE-LEN (016)
                           WK-SITE (017) COUNT WK-SITE-LEN (017)
                           WK-SITE (018) COUNT WK-SITE-LEN (018)
                           WK-SITE (019) COUNT WK-SITE-LEN (019)
                           WK-SITE (020) COUNT WK-SITE-LEN (020)

      *    *** スマホ対応
                   IF      WK-ACCEPT1  =       "S"
                       PERFORM VARYING I2 FROM 1 BY 1
                               UNTIL I2 > 20
      *    *** file:///C:/Users/koko/OneDrive/ドキュメント/html/YouTubeＡＸ/indexＭｉｓｓＡＶ　八掛うみ 02.html !八掛うみ 02
      *    *** =>
      *    ***  indexA0ｉｓｓＡＶ　八掛うみ 02.html !八掛うみ 02

                           EVALUATE TRUE
                             WHEN WK-SITE (I2) (1:8) = "file:///"
                                 MOVE SPACE TO WK-TITLE-A3
                                 MOVE ZERO  TO WK-TITLE-A3-LEN
                                 MOVE SPACE TO WK-TITLE-A3-2
                                 MOVE ZERO  TO WK-TITLE-A3-2-LEN
                                 UNSTRING WK-SITE (I2) (70:)
                                   DELIMITED BY " !" OR "  "
                                   INTO
                                     WK-TITLE-A3 COUNT WK-TITLE-A3-LEN
                                     WK-TITLE-A3-2 
                                               COUNT WK-TITLE-A3-2-LEN
                                 END-UNSTRING
      *    *** TBL02 SEARCH 2
                                 PERFORM S034-10     THRU    S034-EX

                                 MOVE WK-TITLE-A3-LEN TO L
                                 MOVE 1 TO P
                                 MOVE WK-TITLE-A3 (1:L) TO
                                      WK-SITE (I2) (P:)
                                 ADD  L TO P

                                 MOVE " !" TO WK-SITE (I2) (P:2)
                                 ADD  2 TO P

                                 MOVE WK-TITLE-A3-2-LEN TO L
                                 MOVE WK-TITLE-A3-2 (1:L) TO
                                      WK-SITE (I2) (P:L)

                                 COMPUTE WK-SITE-LEN (I2) =
                                         WK-TITLE-A3-LEN + 2 
                                       + WK-TITLE-A3-2-LEN

                             WHEN WK-SITE (I2) (1:2) = "./"
                                 MOVE SPACE TO WK-TITLE-A3
                                 MOVE ZERO  TO WK-TITLE-A3-LEN
                                 MOVE SPACE TO WK-TITLE-A3-2
                                 MOVE ZERO  TO WK-TITLE-A3-2-LEN
                                 UNSTRING WK-SITE (I2) (3:)
                                   DELIMITED BY " !" OR "  "
                                   INTO
                                     WK-TITLE-A3 COUNT WK-TITLE-A3-LEN
                                     WK-TITLE-A3-2 
                                               COUNT WK-TITLE-A3-2-LEN
                                 END-UNSTRING
      *    *** TBL02 SEARCH 2
                                 PERFORM S034-10     THRU    S034-EX

                                 MOVE WK-TITLE-A3-LEN TO L
                                 MOVE 1 TO P
                                 MOVE WK-TITLE-A3 (1:L) TO
                                      WK-SITE (I2) (P:)
                                 ADD  L TO P

                                 MOVE " !" TO WK-SITE (I2) (P:2)
                                 ADD  2 TO P

                                 MOVE WK-TITLE-A3-2-LEN TO L
                                 MOVE WK-TITLE-A3-2 (1:L) TO
                                      WK-SITE (I2) (P:L)

                                 COMPUTE WK-SITE-LEN (I2) =
                                         WK-TITLE-A3-LEN + 2 
                                       + WK-TITLE-A3-2-LEN

                             WHEN OTHER
                                 CONTINUE
                           END-EVALUATE
                       END-PERFORM
                   END-IF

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

           IF      WK-TITLE2-LEN >     200
                   DISPLAY WK-PGM-NAME
                           " PIN2 データレングスオーバー" 
                           " WK-PIN2-CNT=" WK-PIN2-CNT
                           " WK-TITLE2-LEN=" WK-TITLE2-LEN
                   STOP    RUN
           END-IF

           PERFORM VARYING R FROM 1 BY 1
                   UNTIL R > 20
                   IF      WK-SITE-LEN (R) >  200
                           DISPLAY WK-PGM-NAME
                                   " PIN2 SITE レングスオーバー" 
                                   " WK-PIN2-CNT=" WK-PIN2-CNT
                           DISPLAY WK-PGM-NAME
                                   " WK-SITE-LEN (" R ")="
                                   WK-SITE-LEN (R)
                           STOP    RUN
                   END-IF
           END-PERFORM

           MOVE    WK-TITLE2   TO      TBL01-TITLE2 (TBL01-IDX)
      *     MOVE    WK-TITLE2-LEN TO    TBL01-TITLE2-LEN (TBL01-IDX)

           IF      WK-TITLE2-LEN >     WK-TITLE2-LEN-MAX
                   MOVE    WK-TITLE2-LEN TO    WK-TITLE2-LEN-MAX
           END-IF

           IF      WK-SITE (01)(WK-SITE-LEN (1) - 4:5) = 
      *             ".jpg " OR ".svg "
                   ".jpg "
      *          OR WK-SITE (01)(WK-SITE-LEN (1) - 3:4) = 
      *            ".jpg" OR ".svg"
                OR WK-SITE (01)(WK-SITE-LEN (1) - 8:9) = ".jpg?new "
                OR WK-SITE (01)(WK-SITE-LEN (1) - 10:11) = ".jpg?newav "
                OR WK-SITE (01)(WK-SITE-LEN (1) - 9:10) = ".jpg?newav"
                OR WK-SITE (01)(WK-SITE-LEN (1) - 3:4) = ".png"
      *    *** XVI CHANNEL IMG 対応
                   INSPECT WK-SITE (01) REPLACING
                           ALL "==." BY "==,"
                   MOVE    WK-SITE (01) TO     TBL01-IMG  (TBL01-IDX)
                   MOVE    WK-SITE-LEN (01) TO TBL01-IMG-LEN (TBL01-IDX)

      *    *** WK-ACCEPT1  = "S" はWK-FILE=050,062 のみ指定可
      *    *** スマホ
                   IF      WK-ACCEPT1  = "S"
                      AND ( WK-SITE (01) (1:28) =
                           "https://fourhoi.com/actress/"
                         OR WK-SITE (01) (1:29) =
                           "https://d.surrit.com/actress/" )
                       IF  WK-SITE (01) (1:28) =
                           "https://fourhoi.com/actress/"
                           MOVE    28          TO      L3
                           MOVE    29          TO      L4
                       ELSE
                           MOVE    29          TO      L3
                           MOVE    30          TO      L4
                       END-IF
                       IF      WK-FILE     = "050"
                           MOVE    "image70/"   TO TBL01-IMG (TBL01-IDX)
                           COMPUTE L = 8 + WK-SITE-LEN (01) - L3
                           MOVE    L TO TBL01-IMG-LEN (TBL01-IDX)
                           MOVE     WK-SITE (01) (L4:L) TO
                                    TBL01-IMG  (TBL01-IDX) (9:L)
                       ELSE
                           MOVE    "image  /"   TO TBL01-IMG (TBL01-IDX)
                           COMPUTE L = 8 + WK-SITE-LEN (01) - L3
                           MOVE    L TO TBL01-IMG-LEN (TBL01-IDX)
      *    *** https://fourhoi.com/actress/1093673-t.jpg =>
      *    *** 29は1093673-t.jpg をセット
      *    *** https://d.surrit.com/actress/1099846-t.jpg が2026.11頃から増えた
                           MOVE    SW-YOUTUBE TO 
                                   TBL01-IMG  (TBL01-IDX) (6:2)
                           MOVE    WK-SITE (01) (L4:L) TO
                                   TBL01-IMG  (TBL01-IDX) (9:L)
                       END-IF
                   END-IF
                   MOVE    SPACE       TO  TBL01-SITE     (TBL01-IDX 1)
                   MOVE    ZERO        TO  TBL01-SITE-LEN (TBL01-IDX 1)
               ELSE
                   MOVE    SPACE       TO   TBL01-IMG     (TBL01-IDX)
                   MOVE    ZERO        TO   TBL01-IMG-LEN (TBL01-IDX)
                   MOVE    WK-SITE (01) TO  TBL01-SITE    (TBL01-IDX 1)
           END-IF

           MOVE    WK-SITE (02) TO     TBL01-SITE (TBL01-IDX 2)
           MOVE    WK-SITE (03) TO     TBL01-SITE (TBL01-IDX 3)
           MOVE    WK-SITE (04) TO     TBL01-SITE (TBL01-IDX 4)
           MOVE    WK-SITE (05) TO     TBL01-SITE (TBL01-IDX 5)
           MOVE    WK-SITE (06) TO     TBL01-SITE (TBL01-IDX 6)
           MOVE    WK-SITE (07) TO     TBL01-SITE (TBL01-IDX 7)
           MOVE    WK-SITE (08) TO     TBL01-SITE (TBL01-IDX 8)
           MOVE    WK-SITE (09) TO     TBL01-SITE (TBL01-IDX 9)
           MOVE    WK-SITE (10) TO     TBL01-SITE (TBL01-IDX 10)
           MOVE    WK-SITE (11) TO     TBL01-SITE (TBL01-IDX 11)
           MOVE    WK-SITE (12) TO     TBL01-SITE (TBL01-IDX 12)
           MOVE    WK-SITE (13) TO     TBL01-SITE (TBL01-IDX 13)
           MOVE    WK-SITE (14) TO     TBL01-SITE (TBL01-IDX 14)
           MOVE    WK-SITE (15) TO     TBL01-SITE (TBL01-IDX 15)
           MOVE    WK-SITE (16) TO     TBL01-SITE (TBL01-IDX 16)
           MOVE    WK-SITE (17) TO     TBL01-SITE (TBL01-IDX 17)
           MOVE    WK-SITE (18) TO     TBL01-SITE (TBL01-IDX 18)
           MOVE    WK-SITE (19) TO     TBL01-SITE (TBL01-IDX 19)
           MOVE    WK-SITE (20) TO     TBL01-SITE (TBL01-IDX 20)

      *     IF      WK-TITLE-MAX <      WK-TITLE2-LEN
      *         AND WK-PIN2-LEN NOT =   ZERO
      *         AND WK-TITLE2 (1:1) NOT = SPACE
      *             MOVE    WK-TITLE2-LEN TO    WK-TITLE-MAX
      *     END-IF

           PERFORM VARYING P FROM 1 BY 1
                   UNTIL P > 20
                   MOVE    WK-SITE-LEN (P) TO      TBL01-SITE-LEN
                                                   (TBL01-IDX P)
                   IF      WK-ACCEPT2  =       "N05"
                       IF      WK-SITE (P) (WK-SITE-LEN (P) - 2:3)
                             = " 05"
                           MOVE    SPACE       TO
                                   TBL01-SITE (TBL01-IDX P)
                           MOVE    ZERO        TO
                                   TBL01-SITE-LEN (TBL01-IDX P)
                       END-IF
                   END-IF

                   IF      WK-SITE-LEN-MAX <       WK-SITE-LEN (P)
                       AND WK-PIN2-LEN NOT =   ZERO
                       AND WK-SITE (P) (1:1) NOT = SPACE
                           MOVE    WK-SITE-LEN (P) TO  WK-SITE-LEN-MAX
                   END-IF
           END-PERFORM

           SET     TBL01-IDX   UP  BY  1
           .
       S032-EX.
           EXIT.

      *    *** TBL02 SEARCH 2
       S034-10.

           MOVE    "N"         TO      SW-SEARCH
           PERFORM VARYING I4 FROM 1 BY 1
                   UNTIL I4 > I4-MAX
                      OR SW-SEARCH = "Y"
      *    *** WK-SITE = indexＭｉｓｓＡＶ　あいださくら 02.html  ,
                   COMPUTE L5 = WK-TITLE-A3-LEN - 13

                   IF      TBL02-NAME (I4) (1:L5)= WK-TITLE-A3 (6:L5)
                           MOVE    "Y"         TO      SW-SEARCH
                           MOVE    "index"     TO      WK-TITLE-A3 (1:5)
                           MOVE    TBL02-ID (I4) (1:1) TO 
                                   WK-TITLE-A3 (6:1)
                           MOVE    TBL02-ID (I4) (4:1) TO 
                                   WK-TITLE-A3 (7:1)
                           MOVE    "M"         TO      WK-TITLE-A3 (8:1)
                   END-IF
           END-PERFORM
           .
       S034-EX.
           EXIT.

      *    *** コード変換 UTF8=>SJIS
       S040-10.

           MOVE    "CHANGE"    TO      WDE05-ID
           MOVE    WK-HENKAN   TO      WDE05-HENKAN
           MOVE    WK-MODE     TO      WDE05-MODE
           MOVE    200         TO      WDE05-BUF2-LEN
           COMPUTE WDE05-BUF1-LEN = 200 - 5
           MOVE    WK-PIN1-CNT TO      WDE05-BUF1-CNT

      *    *** ＭｉｓｓＡＶ => ＳｉｓｓＡＶ
           IF      WK-ACCEPT1  =       "S"
      *    *** スマホ用は1バイトずらす
                   CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                               WK-TITLE (9:)
                                               WK-POT1-F-NAME31
      *    *** 50=MISSAV
                   IF      WK-FILE     =       "050"
                           MOVE    WK-POT1-F-NAME31 TO
                                   WK-POT1-F-NAME21 (2:)
      *    *** index#MissAV.html
                           MOVE    "#"         TO
                                   WK-POT1-F-NAME21 (1:1)
                   ELSE
                           MOVE    WK-POT1-F-NAME31 TO 
                                   WK-POT1-F-NAME21 (2:)
      *    *** index.A0MｉｓｓＡＶ　白上咲花 02html
                           MOVE    SW-YOUTUBE TO
                                   WK-POT1-F-NAME21 (1:2)
                           MOVE    "M" TO
                                   WK-POT1-F-NAME21 (3:1)
                   END-IF
           ELSE
      *    *** indexMissAV.html
                   CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                               WK-TITLE (9:)
                                               WK-POT1-F-NAME21
           END-IF

           PERFORM VARYING I2 FROM 200 BY -1
                   UNTIL I2 < 2
                      OR WK-POT1-F-NAME21 (I2:1) NOT = SPACE
                   CONTINUE
           END-PERFORM

           MOVE    ".html"     TO      WK-POT1-F-NAME21 (I2 + 1:5)
          .
       S040-EX.
           EXIT.

      *    *** WRITE POT1 (HTML 前データ出力)
       S050-10.

           MOVE    "<!DOCTYPE html>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "<html lang='ja'>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "<head>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "<meta charset='utf-8'>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *     WRITE   POT1-REC    FROM    WK-META1
      *     ADD     1           TO      WK-POT1-CNT

      *     WRITE   POT1-REC    FROM    WK-META2
      *     ADD     1           TO      WK-POT1-CNT

      *     WRITE   POT1-REC    FROM    WK-META3
      *     ADD     1           TO      WK-POT1-CNT

      *    *** スマホの時、
      *    *** <meta name="viewport" content="width=device-width, initial-scale=1.0">
      *    *** を入れる
      *    *** 入れると表示おかしいので、コメントにする
      *     IF      WK-ACCEPT1  =       "S"
      *             WRITE   POT1-REC    FROM    WK-META4
      *             ADD     1           TO      WK-POT1-CNT
      *     END-IF

           MOVE    "<title>"   TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    WK-TITLE-HEAD TO    POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "</title>"  TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** 32=Youtube 動画サムネイル拡大
           IF      WK-FILE     =       "032"
               AND 
                 ( WK-TITLE-HEAD (1:09) = "NEC_EXCEL"
                OR WK-TITLE-HEAD (1:12) = "DEKIRU_EXCEL" )
               MOVE
           "<link rel='stylesheet' type='text/css' href='mystyle2.css'>"
                               TO      POT1-REC
           ELSE
               MOVE
           "<link rel='stylesheet' type='text/css' href='mystyle.css'>"
                               TO      POT1-REC
           END-IF
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "</head>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "<body>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "<h1>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    WK-TITLE-HEAD TO    POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "</h1>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S050-EX.
           EXIT.

      *    *** CLOSE,OPEN PIN1
       S060-10.

           CLOSE   PIN1-F

           OPEN    INPUT       PIN1-F

           MOVE    LOW-VALUE   TO      WK-PIN1-EOF
           MOVE    ZERO        TO      WK-PIN1-CNT
           MOVE    "N"         TO      SW-FIRST
           .
       S060-EX.
           EXIT.

      *    *** WRITE POT1 (HTML 後データ出力)
       S070-10.

      *    *** 50=MissAV
           IF      WK-FILE     =       "050"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                                    OR "062"
                   MOVE    WK-ENDHTML1 TO      POT1-REC
                   WRITE   POT1-REC
                   MOVE    WK-ENDHTML2 TO      POT1-REC
                   WRITE   POT1-REC
                   MOVE    WK-ENDHTML3 TO      POT1-REC
                   WRITE   POT1-REC
                   MOVE    WK-ENDHTML4 TO      POT1-REC
                   WRITE   POT1-REC
                   MOVE    WK-ENDHTML5 TO      POT1-REC
                   WRITE   POT1-REC
                   MOVE    WK-ENDHTML6 TO      POT1-REC
                   WRITE   POT1-REC
                   MOVE    WK-ENDHTML7 TO      POT1-REC
                   WRITE   POT1-REC
                   MOVE    WK-ENDHTML8 TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     8           TO      WK-POT1-CNT
           ELSE
                   MOVE    
                   "</tr></table><a href='#top'>TOP</a></body></html>"
                                       TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF
          .
       S070-EX.
           EXIT.

      *    *** READ PRM1
       S080-10.

           READ    PRM1-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PRM1-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PRM1-CNT
           END-READ
           .
       S080-EX.
           EXIT.

      *    *** PRM1 TBL02 SET
       S082-10.

           ADD     1           TO      I4
           IF      I4          >       1000
                   DISPLAY WK-PGM-NAME " PRM1 TBL02 OVER I4=" I4
                   STOP    RUN
           END-IF
           MOVE    PRM1-ID     TO      TBL02-ID   (I4)
           MOVE    PRM1-NAME   TO      TBL02-NAME (I4)
           MOVE    I4          TO      I4-MAX
           .
       S082-EX.
           EXIT.

      *    *** <td> データ出力
       S100-10.

      *    *** WK-FILE=23 お菓子系．ｃｏｍ GO TO でSEARCH SKIP の為
      *    *** １件前の情報が残っている為クリアー
           MOVE    "N"         TO      SW-SEARCH
      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"
                   IF      WK-ITEM3    =       "OF "
                       IF      L2           =       ZERO
                           ADD     1           TO      I
                       ELSE
                           CONTINUE
                       END-IF
                   ELSE
                           ADD     1           TO      I
                   END-IF
           ELSE
                   ADD     1           TO      I
           END-IF

           IF      I           >       WK-WIDTH
                   MOVE    1           TO      I
                   MOVE    "</tr>"     TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   MOVE    "<tr>"      TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
      *    *** 29=DMM 検索 渚みつき
      *    *** 34=ＤＭＭ 動画サムネイル拡大
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
      *    *** 18=世界の女優一覧
      *    *** 65 みんなのAV.com 検索結果 画像拡大
      *    *** 66 MissAV 女優リスト ランク順
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "018"
                                    OR "029" OR "034"
                                    OR "050"
                                    OR "062"
                                    OR "065"
                                    OR "066"
                   IF      WK-ITEM3    =       "OF "
                       IF      L2           =       ZERO
      *                     MOVE    "<td valign='top'>" TO      POT1-REC
                           MOVE    "<td>"      TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT

      *                     IF      WK-FILE     =       "025"
      *                         MOVE    "<p class='welcome8'>"
      *                                         TO      POT1-REC
      *                     ELSE
      *                         MOVE    "<p class='welcome6'>"
      *                                         TO      POT1-REC
      *                     END-IF

                           EVALUATE TRUE
                               WHEN WK-WIDTH = 10
                                   MOVE    "<p class='welcomeA'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 8
                                   MOVE    "<p class='welcome8'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 7
                                   MOVE    "<p class='welcome7'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 5
                                   MOVE    "<p class='welcome5'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 4
                                   MOVE    "<p class='welcome4'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 3
                                   MOVE    "<p class='welcome3'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 2
                                   MOVE    "<p class='welcome2'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 1
                                   MOVE    "<p class='welcome1'>"
                                               TO      POT1-REC
                               WHEN OTHER
                                   MOVE    "<p class='welcome6'>"
                                               TO      POT1-REC
                           END-EVALUATE
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                       ELSE
                           CONTINUE
                       END-IF
                   ELSE
      *                     MOVE    "<td valign='top'>" TO      POT1-REC
                           MOVE    "<td>"      TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT

                           EVALUATE TRUE
                               WHEN WK-WIDTH = 10
                                   MOVE    "<p class='welcome1A'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 8
                                   MOVE    "<p class='welcome8'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 7
                                   MOVE    "<p class='welcome7'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 5
                                   MOVE    "<p class='welcome5'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 4
                                   MOVE    "<p class='welcome4'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 3
                                   MOVE    "<p class='welcome3'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 2
                                   MOVE    "<p class='welcome2'>"
                                               TO      POT1-REC
                               WHEN WK-WIDTH = 1
                                   MOVE    "<p class='welcome1'>"
                                               TO      POT1-REC
                               WHEN OTHER
                                   MOVE    "<p class='welcome6'>"
                                               TO      POT1-REC
                           END-EVALUATE
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                   END-IF
           ELSE
      *             MOVE    "<td valign='top'>" TO      POT1-REC
                   MOVE    "<td>"      TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

      *    *** 26=お菓子系２,23=お菓子系．ｃｏｍ
                   EVALUATE TRUE
                       WHEN WK-FILE     =      "023"
                           MOVE    "<p class='welcome3'>"
                                       TO      POT1-REC
      *    *** 
      *    *** WIDTH TEST53 SET を優先する
      *    *** 35-49 welcome6 SET止める

      *                 WHEN WK-FILE     =      "026"
      *    *** 28=expo_jam_2018
      *                                      OR "028"
      *    *** 29=DMM 検索
      *                                      OR "029"
      *    *** 34=DMM 動画サムネイル拡大
      *                                      OR "034"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
      *                                      OR "062"
      *    *** 35=香港の女性歌手
      *    *** 36=香港の男性歌手
      *    *** 37=中国の女性歌手
      *    *** 38=中国の男性歌手
      *    *** 39=台湾の女性歌手
      *    *** 40=台湾の男性歌手
      *    *** 41=中国大陸女性アーティスト一覧
      *    *** 42=中国大陸男性アーティスト一覧
      *    *** 43=中国大陸グループアーティスト一覧
      *    *** 44=香港台湾女性アーティスト一覧
      *    *** 45=香港台湾男性アーティスト一覧
      *    *** 46=香港台湾グループアーティスト一覧
      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト２一覧
      *    *** 49=中国系アーティスト３一覧
      *                            OR "035" OR "036" OR "037" OR "038"
      *                            OR "039" OR "040" OR "041" OR "042"
      *                            OR "043" OR "044" OR "045" OR "046"
      *                            OR "047" OR "048" OR "049"

      *                     MOVE    "<p class='welcome6'>"
      *                                 TO      POT1-REC
      *    *** 56=neko
                       WHEN WK-FILE     =      "056"
      *    *** 32=Youtube 動画サムネイル拡大
                                            OR "032"
                           IF      WK-WIDTH     =       2
                                   MOVE    "<p class='welcome2'>"
                                             TO      POT1-REC
                           ELSE
                                   MOVE    "<p class='welcome5'>"
                                             TO      POT1-REC
                           END-IF

                       WHEN WK-WIDTH = 10
      *                     MOVE    "<p class='welcomeA'>"
      *                                 TO      POT1-REC
      *    *** CSS 修正したためスマホ側、表示おかしいため、PCと別のCSS使う為
      *                     IF      WK-ACCEPT1  =       "S"
                                MOVE    "<p class='welcome1A'>"
                                            TO      POT1-REC
      *                     ELSE
      *                          MOVE    "<p class='welcomeA'>"
      *                                      TO      POT1-REC
      *                     END-IF
      *                 WHEN WK-WIDTH = 8
      *                      MOVE    "<p class='welcome8'>"
      *                                 TO      POT1-REC
                       WHEN WK-WIDTH = 7
                            MOVE    "<p class='welcome7'>"
                                       TO      POT1-REC
                       WHEN WK-WIDTH = 6
                            MOVE    "<p class='welcome6'>"
                                       TO      POT1-REC
                       WHEN WK-WIDTH = 5
                            MOVE    "<p class='welcome5'>"
                                       TO      POT1-REC
                       WHEN WK-WIDTH = 4
                            MOVE    "<p class='welcome4'>"
                                       TO      POT1-REC
                       WHEN WK-WIDTH = 3
                            MOVE    "<p class='welcome3'>"
                                       TO      POT1-REC
                       WHEN WK-WIDTH = 2
                            MOVE    "<p class='welcome2'>"
                                       TO      POT1-REC
                       WHEN WK-WIDTH = 1
                            MOVE    "<p class='welcome1'>"
                                       TO      POT1-REC
                       WHEN OTHER
      *    *** CSS 修正したためスマホ側、表示おかしいため、PCと別のCSS使う為
      *                     IF      WK-ACCEPT1  =       "S"
                                MOVE    "<p class='welcome18'>"
                                            TO      POT1-REC
      *                     ELSE
      *                          MOVE    "<p class='welcome8'>"
      *                                      TO      POT1-REC
      *                     END-IF
                   END-EVALUATE
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF



      *    *** 50=MissAV
           IF      WK-FILE     =       "050"
      *    *** 66 MissAV 女優リスト ランク順
                                    OR "066"
                   MOVE    ZERO        TO      WK-COUNT-1
                                               WK-COUNT-2
                                               WK-COUNT-3
                                               WK-COUNT-4
                                               WK-COUNT-5
                                               WK-COUNT-6
                                               WK-COUNT-7
                                               WK-COUNT-8
                                               WK-COUNT-9
                   INSPECT WK-TITLE-A TALLYING
                           WK-COUNT-1 FOR ALL "actresses"
                           WK-COUNT-2 FOR ALL "search"
                           WK-COUNT-3 FOR ALL "makers"
                           WK-COUNT-4 FOR ALL "series"
                           WK-COUNT-5 FOR ALL "genres"
                           WK-COUNT-6 FOR ALL "tags"
                           WK-COUNT-7 FOR ALL "labels"
                           WK-COUNT-8 FOR ALL "actors"
                           WK-COUNT-9 FOR ALL "directors"

      *    *** 画像出力をスキップする
      *    *** MissAV　検索のurl
                   IF   WK-TITLE-A (1:25) = "https://missav.ai/dm10/ja"
      *               OR WK-TITLE-A (1:21) = "https://missav.com/ja"
      *               OR WK-TITLE-A (1:25) = "https://missav.ws/dm10/ja"
                    OR WK-TITLE-A (1:27) = "https://njavtv.com/dm221/ja"
                    OR WK-TITLE-A (1:21) = "https://jable.tv/hot/"
                    OR WK-TITLE-A (1:27) = "https://www.minnano-av.com/"
                    OR WK-TITLE-A (1:17) = "file:///C:/Users/"
                    OR WK-TITLE-A (1:25) = "https://mizugispocos.com/"
                    OR WK-TITLE-A (1:45) = 
                       "https://xn--vr-ig4a2erb1o.tokyo/bijin-av-joyu"
      *    *** 最近の更新 AVをオンラインで見る
                 OR WK-TITLE-A (1:30) = "https://missav.ai/dm539/ja/new"
      *    *** 新作 AVをオンラインで見る
             OR WK-TITLE-A (1:34) = "https://missav.ai/dm634/ja/release"
      *    *** 無修正リーク AVをオンラインで見る
                    OR WK-TITLE-A (1:42) 
                    = "https://missav.ai/dm817/ja/uncensored-leak"
      *    *** index
                    OR WK-TITLE-A (1:5)  = "index"

                        OR WK-COUNT-1 NOT = ZERO
                        OR WK-COUNT-2 NOT = ZERO
                        OR WK-COUNT-3 NOT = ZERO
                        OR WK-COUNT-4 NOT = ZERO
                        OR WK-COUNT-5 NOT = ZERO
                        OR WK-COUNT-6 NOT = ZERO
                        OR WK-COUNT-7 NOT = ZERO
                        OR WK-COUNT-8 NOT = ZERO
                        OR WK-COUNT-9 NOT = ZERO

                           MOVE    "N"         TO      SW-MISSAV
                   ELSE
                           MOVE    "Y"         TO      SW-MISSAV
                   END-IF
           END-IF

      *    *** 32 => 62 (TEST53 で変更)
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
           IF      WK-FILE     =       "062"
                   MOVE    "Y"         TO      SW-MISSAV
           END-IF

      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"
      *    *** 29=DMM 検索
                                    OR "029"
      *    *** 32=Youtube 動画サムネイル拡大
                                    OR "032"
      *    *** 34=DMM 動画サムネイル拡大
                                    OR "034"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                                    OR "062"
      *    *** 65 みんなのAV.com 検索結果 画像拡大
      *    *** 66 MissAV 女優リスト ランク順
                                    OR "065"
                                    OR "066"
             IF  WK-ITEM3      =       "OF "
                 CONTINUE
             ELSE
      *    ***ここで指定した、アドレスは、単体でこのアドレスのみ表示
               IF    WK-TITLE-A (1:29) = "https://www.xvideos.com/video"
                  OR WK-TITLE-A (1:28) = "http://www.xvideos.com/video"
                  OR WK-TITLE-A (1:29) = "https://www.xvideos.red/video"
                  OR WK-TITLE-A (1:28) = 
      *    *** TAG
                     "https://www.xvideos.com/tags"
      *            OR WK-TITLE-A (1:27) = 
      *    *** 検索
      *               "https://www.xvideos.com/?k="
                  OR WK-TITLE-A (1:39) = 
      *    *** グローバルポルノ俳優
                     "https://www.xvideos.com/pornstars-index"
                  OR WK-TITLE-A (1:44) = 
      *    *** アダルト女優
                     "https://www.xvideos.com/porn-actresses-index"
                  OR WK-TITLE-A (1:38) = 
      *    *** 素人
                     "https://www.xvideos.com/amateurs-index"
      *            OR WK-TITLE-A (1:41) = 
      *    *** 素人とチャンネルのページ
      *               "https://www.xvideos.com/amateurs-channels"
                  OR WK-TITLE-A (1:43) = 
      *    *** チャットレディ
                     "https://www.xvideos.com/webcam-models-index"
                  OR WK-TITLE-A (1:43) = 
      *    *** アダルトモデル
                     "https://www.xvideos.com/erotic-models-index"
      *            OR WK-TITLE-A (1:32) = 
      *    *** プロファイル
      *               "https://www.xvideos.com/profiles"
      *            OR WK-TITLE-A (1:33) = 
      *    *** チャンネル
      *               "https://www.xvideos.com/channels/"
                  OR WK-TITLE-A (1:42) = 
      *    *** 素人チャンネル
                     "https://www.xvideos.com/amateur-channels/"

                  OR ( WK-TITLE-A (1:24) = 
      *    *** ＸＸチャンネル
                     "https://www.xvideos.com/"
                     AND 
                     WK-TITLE-A (WK-TITLE-A-LEN - 17:18) = 
                     "#_tabVideos,rating" )
                  OR WK-TITLE-A (1:26) = 
      *    *** c/
                     "https://www.xvideos.com/c/"



      *    *** DMM
      *    *** https://www.dmm.co.jp/
                  OR ( WK-TITLE-A (1:22) = 
                     "https://www.dmm.co.jp/" 
                      AND 
                     ( WK-TITLE-A (23:7) NOT = "search/"
      *    *** 動画
                   AND WK-TITLE-A (23:22) NOT = 
                       "digital/-/list/search/" 
      *    *** -ビデオ、単体作品
                   AND WK-TITLE-A (23:31) NOT = 
                       "digital/videoa/-/list/?keyword=" 
      *    *** -ビデオ
                   AND WK-TITLE-A (23:29) NOT = 
                       "digital/videoa/-/list/search/" 
      *    *** -素人
                   AND WK-TITLE-A (23:29) NOT = 
                       "digital/videoc/-/list/search/"
      *    *** -アニメ
                   AND WK-TITLE-A (23:28) NOT = 
                       "digital/anime/-/list/search/"
      *    *** -成人映画
                   AND WK-TITLE-A (23:31) NOT = 
                       "digital/nikkatsu/-/list/search/"
      *    *** -月額動画
                   AND WK-TITLE-A (23:22) NOT = 
                       "monthly/-/list/search/"
      *    *** -単体作品、 - 無料エロ動画
                   AND WK-TITLE-A (23:17) NOT = 
                       "litevideo/-/list/"
      *    *** -エロ動画・アダルトビデオ
                   AND WK-TITLE-A (23:24) NOT = 
                       "digital/videoa/-/list/=/"
      *    *** エロ動画一覧・アダルトビデオ
                   AND WK-TITLE-A (23:23) NOT = 
                       "digital/videoa/-/list/?"
      *    *** 女優・サムネイル
      *             AND WK-TITLE-A (23:9) NOT = 
      *                 "litevideo"
                       ))

      *    *** YOUTUBE
      *    *** https://www.youtube.com/watch?v=
                  OR   WK-TITLE-A (1:32) = 
                     "https://www.youtube.com/watch?v="
      *    *** MissAV
                  OR  ( WK-TITLE-A (1:19) = "https://missav.com/"
                    AND SW-MISSAV = "Y" )
      *    *** MissAV
                  OR  ( WK-TITLE-A (1:22) = "https://missav123.com/"
                    AND SW-MISSAV = "Y" )
      *    *** MissAV
                  OR  ( WK-TITLE-A (1:18) = "https://missav.ws/"
                    AND SW-MISSAV = "Y" )
      *    *** MissAV
                  OR  ( WK-TITLE-A (1:18) = "https://missav.ai/"
                    AND SW-MISSAV = "Y" )

      *    ***
                  OR   WK-TITLE-A (1:27) = "https://www.minnano-av.com/"

      *    *** NEC
                  OR   WK-TITLE-A (1:24) = "https://faq.nec-lavie.jp"

      *    *** DEKIRU
                  OR   WK-TITLE-A (1:18) = "https://dekiru.net"

                       MOVE    "<a href='" TO      POT1-REC (1:)
                       MOVE    10          TO      P

      *    *** 32=Youtube 動画サムネイル拡大
                       IF      WK-FILE     =       "032"
                           IF      WK-ITEM4 (1:32) = 
                                   "https://www.youtube.com/playlist"
                               MOVE    WK-ITEM4-LEN TO     L
                               MOVE    WK-ITEM4    TO     POT1-REC (P:L)
                               ADD     L           TO      P
                           ELSE
                               MOVE    WK-TITLE-A-LEN TO   L
                               MOVE    WK-TITLE-A  TO     POT1-REC (P:L)
                               ADD     L           TO      P
                           END-IF
                       ELSE
                           MOVE    WK-TITLE-A-LEN TO   L
                           MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                           ADD     L           TO      P
                       END-IF

      *    ***WK-FILE 21=XVI,30=XVIS
                       IF      WK-FILE     =       "021" OR "030"
                         IF  WK-ITEM3 (1:11) =   "videos-best"
                          OR WK-ITEM3 (1:13) =   "videos-rating"
                           MOVE    ","         TO      POT1-REC (P:1)
                           ADD     1           TO      P

                           MOVE    WK-ITEM3-LEN TO     L
                           MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    WK-ITEM4    TO      WK-ITEM3
                           MOVE    WK-ITEM4-LEN TO     WK-ITEM3-LEN
                           MOVE    SPACE       TO      WK-ITEM4
                           MOVE    ZERO        TO      WK-ITEM4-LEN
                         ELSE
                           IF  WK-ITEM3 (1:7) =   "premium"
                           AND WK-ITEM4 (1:6) =   "rating"
                             MOVE    ",premium,rating" 
                                                 TO      POT1-REC (P:15)
                             ADD     15          TO      P

                             MOVE    SPACE       TO      WK-ITEM3
                             MOVE    ZERO        TO      WK-ITEM3-LEN
                           ELSE
                             CONTINUE
                           END-IF
                         END-IF
                       END-IF

                       MOVE    "'>"        TO      POT1-REC (P:2)
                       ADD     2           TO      P

                     IF  WK-ITEM3 (1:1) NOT = SPACE
                       MOVE    "<img src='" TO     POT1-REC (P:10)
                       ADD     10           TO     P

                       IF      WK-ACCEPT1 = "S"
                           MOVE SPACE TO WK-ITEM21
                                         WK-ITEM22
                                         WK-ITEM23
                                         WK-ITEM24
                                         WK-ITEM25
                           MOVE ZERO  TO WK-ITEM21-LEN
                                         WK-ITEM22-LEN
                                         WK-ITEM23-LEN
                                         WK-ITEM24-LEN
                                         WK-ITEM25-LEN
                           UNSTRING WK-ITEM3
                           DELIMITED BY "/" OR "-uncensored-leak"
                                            OR "-chinese-subtitle"
                                            OR "-english-subtitle"
                             INTO
                             WK-ITEM21 COUNT WK-ITEM21-LEN
                             WK-ITEM22 COUNT WK-ITEM22-LEN
                             WK-ITEM23 COUNT WK-ITEM23-LEN
                             WK-ITEM24 COUNT WK-ITEM24-LEN
                             WK-ITEM25 COUNT WK-ITEM25-LEN
                           IF  WK-ITEM23 (1:11) = "fourhoi.com"
                             MOVE "image" TO POT1-REC (P:5)
                             ADD   5      TO P
                             IF  WK-FILE = "050"
                                 MOVE "70/" TO POT1-REC (P:3)
                                 ADD  3     TO P
                             ELSE
                                 MOVE SW-YOUTUBE TO POT1-REC (P:2)
                                 ADD  2          TO P

                                 MOVE "/"  TO POT1-REC (P:1)
                                 ADD  1          TO P
                             END-IF

                             MOVE WK-ITEM24 TO POT1-REC(P:WK-ITEM24-LEN)
                             ADD  WK-ITEM24-LEN TO P

                             MOVE ".jpg" TO POT1-REC (P:4)
                             ADD  4      TO P
                           ELSE
                             MOVE    WK-ITEM3-LEN TO     L
                             MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                             ADD     L           TO      P
                           END-IF
                       ELSE
                           MOVE    WK-ITEM3-LEN TO     L
                           MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                           ADD     L           TO      P
                       END-IF

      *    *** loading="lazy" は、ｉｍｇ読み込みを遅らせる
      *    *** スクロールで画像のところに来てはじめて読み込みが行われます。
                       MOVE    "' loading='lazy' alt=''"
                                           TO      POT1-REC (P:23)
                       ADD     23          TO      P

                       MOVE    "><br><br>" TO      POT1-REC (P:9)
                       ADD     9           TO      P
                     ELSE
                        CONTINUE
                     END-IF

                       MOVE    WK-TITLE-LEN TO     L
                       MOVE    WK-TITLE    TO      POT1-REC (P:L)
                       ADD     L           TO      P

                       MOVE    "</a>"      TO      POT1-REC (P:4)

                       WRITE   POT1-REC
                       ADD     1           TO      WK-POT1-CNT

      *    *** 34=DMM 動画サムネイル拡大
                       IF      WK-FILE     =       "034"
      *    *** 29=DMM 検索
                                                OR "029"
      *    *** 65 みんなのAV.com 検索結果 画像拡大
                                                OR "065"

                               MOVE    "<a href='" TO      POT1-REC (1:)
                               MOVE    10          TO      P

                               MOVE    "https://missav.ai/ja/search/" TO
      *                         MOVE    "https://NjavTV.com/ja/search/" TO

                                                         POT1-REC (P:28)
                               ADD     28          TO      P

                               MOVE    SPACE       TO      WK-TITLE-A3
                               MOVE    ZERO        TO      Q1
                               PERFORM VARYING Q FROM 1 BY 1
                                       UNTIL Q > WK-TITLE-LEN
                                   EVALUATE TRUE
                                       WHEN WK-TITLE (Q:4) = "<br>"
                                           ADD     3           TO      Q
      *    *** 再生回数
                                       WHEN WK-TITLE (Q:12) =
                                            X"E5868DE7949FE59B9EE695B0"
                                           MOVE    WK-TITLE-LEN TO     Q
                                       WHEN OTHER
                                           ADD     1           TO     Q1
                                           MOVE    WK-TITLE (Q:1) TO
                                                   WK-TITLE-A3 (Q1:1)
                                   END-EVALUATE
                               END-PERFORM

                               MOVE    Q1          TO      L
                               MOVE    WK-TITLE-A3 TO     POT1-REC (P:L)
                               ADD     L           TO      P

                               MOVE    "'><br><br>" TO   POT1-REC (P:10)
                               ADD     10          TO      P

                               MOVE    "MISSAV"    TO     POT1-REC (P:6)
                               ADD     6            TO      P
      *                         MOVE    "NjavTV"    TO      POT1-REC

      *    *** 65 みんなのAV.com 検索結果 画像拡大
                               IF      WK-FILE = "065"

                                   MOVE    "<br><br>" TO  POT1-REC (P:8)
                                   ADD     8           TO    P

                                   MOVE    WK-ITEM4-LEN TO   L
                                   MOVE    WK-ITEM4    TO POT1-REC (P:L)
                                   ADD     L           TO    P

                                   MOVE    "<br><br>"  TO POT1-REC (P:8)
                                   ADD     8           TO    P

                                   MOVE    WK-ITEM5-LEN TO   L
                                   MOVE    WK-ITEM5    TO POT1-REC (P:L)
                                   ADD     L           TO    P
                               END-IF

                               MOVE    "</a>"      TO    POT1-REC (P:4)

                               WRITE   POT1-REC
                               ADD     1           TO      WK-POT1-CNT
                       END-IF

      *    *** 62(32)=Youtube 動画サムネイル拡大
                   IF      WK-FILE     =       "062"
                           AND WK-ITEM5    NOT =   SPACE
                           AND WK-ITEM5-9  NOT =   ZERO

                               MOVE    "<br><br>"  TO      POT1-REC (1:)
                               MOVE    8           TO      P
      *    *** 順位セット
                               MOVE    WK-ITEM5-9  TO      WK-ITEM5-E-9
                               MOVE    WK-ITEM5-E  TO    POT1-REC (P:12)

                               WRITE   POT1-REC
                               ADD     1           TO      WK-POT1-CNT
                   END-IF

                       GO  TO  S100-30
               ELSE
                       CONTINUE
               END-IF
             END-IF
           END-IF

      *    *** WK-FILE=26 お菓子系 IMG有り,23=お菓子系．ｃｏｍ
           IF      WK-FILE     =       "023" OR "026"
      *    *** 28=expo_jam_2018
                                    OR "028"
      *    *** 29=DMM 検索
                                    OR "029"
      *    *** 31=YoutubeChannel
                                    OR "031"
      *    *** 32=Youtube 動画サムネイル拡大
                                    OR "032"
      *    *** 34=DMM 動画サムネイル拡大
                                    OR "034"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                                    OR "062"
      *    *** 64=音韓、女性韓国アイドルグループ
                                    OR "064"
      *    *** 65=みんなのAV.com 検索結果 画像拡大
                                    OR "065"
      *    *** 67=美韓、韓国女優
                                    OR "067"
                   IF      WK-TITLE-A (1:1) =  SPACE
                           CONTINUE
                   ELSE
                           GO  TO  S100-20
                   END-IF
           ELSE
                   CONTINUE
           END-IF

      *    *** 15=アイドル大図鑑 名前順、グループ順
           IF      WK-FILE     =       "015"
                   IF      WK-TITLE-A (1:1)  = SPACE
                       AND WK-ITEM3 (1:1) =    SPACE
                           CONTINUE
                   ELSE
                           GO  TO  S100-20
                   END-IF
           ELSE
                   CONTINUE
           END-IF

      *    *** IMG 表示しない
      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"
                   IF      WK-ITEM3    =       "OF "
                           GO  TO  S100-20
                   ELSE
                           PERFORM VARYING M FROM 1 BY 1
                                   UNTIL M > WK-TITLE-LEN
                               OR  WK-TITLE (M:15) =
      *    *** の検索結果
                                    X"E381AEE6A49CE7B4A2E7B590E69E9C"
                               OR  WK-TITLE (M:15) =
      *    *** を検索する
                                    X"E38292E6A49CE7B4A2E38199E3828B"
                               OR  WK-TITLE (M:15) =
      *    *** の単体作品
                                    X"E381AEE58D98E4BD93E4BD9CE59381"
                               OR  WK-TITLE (M:14) =
      *    *** (単体作品)
                                    X"28E58D98E4BD93E4BD9CE5938129"
                               OR  WK-TITLE (M:24) =
      *    *** のモデルのページ
                   X"E381AEE383A2E38387E383ABE381AEE3839AE383BCE382B8"
                               OR  WK-TITLE (M:39) =
      *    ***  - 素人とチャンネルのページ
                                                     WK-SHIROUTO
                               OR  WK-TITLE (M:42) =
      *    *** のモデル・チャンネルのページ
                                                     WK-MODEL-CHANNELS
                               OR  WK-TITLE (M:21) =
      *    *** のアダルト女優
                           X"E381AEE382A2E38380E383ABE38388E5A5B3E584AA"

      *    *** 以下、DMMはTEST72でも、タイトルの編集をやめる

      *    *** - エロ動画・
                              OR WK-TITLE (M:18) = 
                                 X"202D20E382A8E383ADE58B95E794BBE383BB"
      *    *** のエロ動画
                              OR WK-TITLE (M:15) = 
                                 X"E381AEE382A8E383ADE58B95E794BB"
      *    *** - 無料エロ
                              OR WK-TITLE (M:15) = 
                                 X"202D20E784A1E69699E382A8E383AD"
      *    *** - FANZA
                              OR WK-TITLE (M:08) = 
                                 " - FANZA"
      *    ***  - ソフト・
                              OR WK-TITLE (M:15) = 
                                 X"202D20E382BDE38395E38388E383BB"
      *    *** 出演のAV映画を
                              OR WK-TITLE (M:20) = 
                             X"E587BAE6BC94E381AE4156E698A0E794BBE38292"
      *    *** 50=MissAV
      *    *** TEST140 で作成したGoogleクロームのブックマークに登録した、
      *    *** 頁無分の女優名のみ抜き出すため
      *    *** Y00001ＭｉｓｓＡＶ　白上咲花_FC2-PPV-3259498
      *    *** 白上咲花 を取り出す

                              OR ( WK-FILE = "050"
                               AND WK-TITLE (M:1) = "_"
                               AND WK-TITLE-A (1:8) = "file:///" )

                                   CONTINUE
                           END-PERFORM

                           IF      M           >       WK-TITLE-LEN
                               MOVE    WK-TITLE-LEN TO     K2
                               MOVE    WK-TITLE (1:K2)   TO   WK-TITLE-X
                           ELSE
                               ADD     -1 M         GIVING K2
                               MOVE    WK-TITLE (1:K2)   TO   WK-TITLE-X
                           END-IF
                   END-IF
           ELSE
                   MOVE    WK-TITLE-LEN      TO    K2
                   MOVE    WK-TITLE (1:K2)   TO    WK-TITLE-X
           END-IF

      *     PERFORM VARYING K FROM 1 BY 1
      *             UNTIL K > WK-TITLE-LEN
      *                OR WK-TITLE (K:1) = SPACE
      *             MOVE    K           TO      K2
      *     END-PERFORM
      *     SET     TBL01-IDX    TO     1
           SEARCH  ALL TBL01-AREA
      *     SEARCH  TBL01-AREA
               AT END
                   MOVE    "N"         TO      SW-SEARCH

      *         WHEN TBL01-TITLE2 (TBL01-IDX) (1:K2) =  WK-TITLE (1:K2)
      *          AND TBL01-TITLE2-LEN (TBL01-IDX) = K2
               WHEN TBL01-TITLE2 (TBL01-IDX) (1:WK-TITLE2-LEN-MAX)
                 =  WK-TITLE-X (1:WK-TITLE2-LEN-MAX)
                   MOVE    "Y"         TO      SW-SEARCH
           END-SEARCH

      *     MOVE    K2          TO      WK-K2
      *     MOVE    "X"         TO      WFD-ID
      *     MOVE    WK-PIN1-CNT TO      WFD-SEQ
      *     MOVE    "K2"        TO      WFD-ITEM
      *     MOVE    "UTF8"      TO      WFD-KANJI
      *     CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                 WK-TITLE-X (1:WK-TITLE2-LEN-MAX)

      *    *** SAYAKA = Sayaka Tsutsumi が有る為、別人と判定する
      *     IF      SW-SEARCH   =       "Y"
      *             IF      TBL01-TITLE2-LEN (TBL01-IDX) =  K2
      *                     CONTINUE
      *             ELSE
      *                     MOVE    "N"         TO      SW-SEARCH
      *             END-IF
      *     END-IF
           .
       S100-20.

      *    *** 26=お菓子系２,23=お菓子系．ｃｏｍ
           IF      WK-FILE     =       "026" OR "023" 
      *    *** 28=expo_jam_2018
                                    OR "028"
      *    *** 29=DMM 検索
                                    OR "029"
      *    *** 32=Youtube 動画サムネイル拡大
                                    OR "032"
      *    *** 34=DMM 動画サムネイル拡大
                                    OR "034"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                                    OR "062"
      *    *** 15=アイドル大図鑑 名前順、グループ順
      *    *** 15 は、グループ名順、
      *    *** グループ名、ＨＴＴＰ、ＩＭＧ、または
      *    *** グループ名、ＳＰＡＣＥ、ＳＰＡＣＥ、または
      *    *** タレント名、ＩＭＧ、または
      *    *** タレント名、ＳＰＡＣＥ
      *    *** 名前順は
      *    *** タレント名、ＩＭＧ、または
      *    *** タレント名、ＳＰＡＣＥ

                                    OR "015"
      *    *** 65 みんなのAV.com 検索結果 画像拡大
                                    OR "065"
               IF      WK-TITLE-A (1:1) NOT =  SPACE
                   AND WK-ITEM3 (1:1) NOT = SPACE
                   MOVE    "<a href='" TO      POT1-REC (1:)
                   MOVE    10          TO      P

                   MOVE    WK-TITLE-A-LEN TO   L
                   MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br>"    TO      POT1-REC (P:6)
                   ADD     6           TO      P

                   MOVE    "<img src='" TO     POT1-REC (P:10)
                   ADD     10          TO      P

                   MOVE    WK-ITEM3-LEN TO     L
                   MOVE    WK-ITEM3    TO  POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "' loading='lazy' alt=''><br><br>"
                                       TO      POT1-REC (P:32)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   GO  TO  S100-20-1
               END-IF
           ELSE
               CONTINUE
           END-IF

           IF      WK-FILE     = 
      *    *** 66 MissAV 女優リスト ランク順
                                       "066"
                   MOVE    "<a href='" TO      POT1-REC (1:)
                   MOVE    10          TO      P

                   MOVE    WK-TITLE-A-LEN TO   L
                   MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br>"    TO      POT1-REC (P:6)
                   ADD     6           TO      P

                   IF      WK-ITEM3 (1:1) NOT = SPACE

                       MOVE    "<img src='" TO     POT1-REC (P:10)
                       ADD     10          TO      P

                       MOVE    WK-ITEM3-LEN TO     L
                       MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                       ADD     L           TO      P

                       MOVE    "' loading='lazy' alt=''><br><br>"
                                           TO      POT1-REC (P:32)
                       ADD     32          TO      P

                   ELSE
                     IF      SW-SEARCH   =       "Y"
                       MOVE    "<img src='" TO      POT1-REC (P:10)
                       ADD     10           TO      P

                       IF      TBL01-IMG (TBL01-IDX) = SPACE
                           MOVE    "image/"    TO      POT1-REC (P:6)
                           ADD     6           TO      P

                           MOVE    K2          TO      L
                           MOVE    WK-TITLE (1:K2) TO  POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE   ".jpg' loading='lazy' alt=''><br><br>"
                                               TO      POT1-REC (P:27)
                           ADD     36          TO      P
                       ELSE
                           MOVE    TBL01-IMG-LEN (TBL01-IDX) TO  L
                           MOVE    TBL01-IMG (TBL01-IDX) 
                                               TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    "' loading='lazy' alt=''><br><br>"
                                               TO      POT1-REC (P:32)
                           ADD     32          TO      P
                       END-IF
                     END-IF
                   END-IF

                   MOVE    WK-TITLE-LEN TO     L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "<br><br>"  TO      POT1-REC (P:8)
                   ADD     8           TO      P

                   MOVE    WK-ITEM6-LEN TO     L
                   MOVE    WK-ITEM6    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "<br><br>"  TO      POT1-REC (P:8)
                   ADD     8           TO      P

                   MOVE    WK-ITEM4-LEN TO     L
                   MOVE    WK-ITEM4    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "<br><br>"  TO      POT1-REC (P:8)
                   ADD     8           TO      P

                   MOVE    WK-ITEM5-LEN TO     L
                   MOVE    WK-ITEM5    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   IF      WK-ITEM7 (1:1) NOT = SPACE

                       MOVE    "<br><br>"  TO      POT1-REC (P:8)
                       ADD     8           TO      P

                       MOVE    "<a href='" TO      POT1-REC (P:9)
                       ADD     9           TO      P

                       MOVE    WK-ITEM7-LEN TO     L
                       MOVE    WK-ITEM7    TO      POT1-REC (P:L)
                       ADD     L           TO      P

                       MOVE    "'>MinnanoAV.com" TO POT1-REC (P:15)
                       ADD     15          TO      P
                   END-IF

                   MOVE    "<br><br>"  TO      POT1-REC (P:8)
                   ADD     8           TO      P

                   MOVE    WK-ITEM8-LEN TO     L
                   MOVE    WK-ITEM8    TO      POT1-REC (P:L)

                   WRITE   POT1-REC
                   ADD     1           TO    WK-POT1-CNT

                   GO  TO  S100-20-1
           ELSE
               CONTINUE
           END-IF

      *    *** 31=YoutubeChannel
           IF      WK-FILE     =       "031"
               IF      WK-TITLE-A (1:1) NOT = SPACE
                   AND WK-ITEM3 (1:1) NOT = SPACE
                   MOVE    "<a href='" TO      POT1-REC (1:)
                   MOVE    10          TO      P

                   MOVE    WK-TITLE-A-LEN TO   L
                   MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br>"    TO      POT1-REC (P:6)
                   ADD     6           TO      P

                   MOVE    "<img src='" TO     POT1-REC (P:10)
                   ADD     10          TO      P

                   MOVE    WK-ITEM3-LEN TO     L
                   MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "' loading='lazy' alt=''><br><br>"
                                       TO      POT1-REC (P:32)
                   ADD     32          TO      P

                   MOVE    WK-TITLE-LEN TO     L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   GO  TO  S100-30
               END-IF
           ELSE
               CONTINUE
           END-IF

      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"
                   MOVE    "<a href='" TO      POT1-REC (1:)
                   MOVE    10          TO      P

                   MOVE    WK-TITLE-A-LEN TO   L
                   MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                   ADD     L           TO      P
      *    *** 50=MissAV
      *    *** 単体の?filters=individualをつける
      *    *** すでに単体?filters=individual がある時、並び替え：総視聴回数
      *    *** &sort=views をつける
                   IF      WK-FILE     =       "050"
                       AND WK-TITLE-A (1:17) NOT = "file:///C:/Users/"
                       AND WK-TITLE-A (1:05) NOT = "index"
                       AND WK-TITLE-A (1:06) NOT = " index"
                       AND WK-TITLE-A (1:27) NOT = 
                           "https://www.minnano-av.com/"
                       AND SW-MISSAV = "N"

                       IF  WK-TITLE-A (WK-TITLE-A-LEN - 18:19)
                         = "?filters=individual"
                           MOVE    "&sort=views"
                                               TO      POT1-REC (P:11)
                           ADD     11          TO      P
                       ELSE
                           MOVE    "?filters=individual&sort=views"
                                               TO      POT1-REC (P:30)
                           ADD     30          TO      P
                       END-IF
                   END-IF

      *             IF  WK-ITEM3 = "OF "
      *               MOVE    "'><br>" 
      *                                 TO      POT1-REC
      *             ELSE
                     MOVE    "'>"      TO      POT1-REC (P:2)
                     ADD     2         TO      P
      *             END-IF

      *    *** IF SW-SEARCH = "Y" の時は、
      *    *** C:/Users/koko/OneDrive/ドキュメント/HTML/YouTube汎用/IMAGE に
      *    *** 女優名.JPG が指定されているか、
      *    *** TEST54.PIN2 に女優名,女優画像(dmmの画像アドレスをコピー),...
      *    ***  が指定されている
      *    *** 女優画像 はimageに指定しなくても可とする
      *    *** 
                   IF      SW-SEARCH   =       "Y"
                       MOVE    "<img src='" TO     POT1-REC (P:10)
                       ADD     10           TO     P

                       IF      TBL01-IMG (TBL01-IDX) = SPACE
                         IF  WK-ACCEPT1 = "S"
                           IF  WK-FILE = "050"
                             MOVE    "image70/"  TO      POT1-REC (P:8)
                             ADD     8           TO      P
                           ELSE
      *    *** WK-FILE=62 の時、5:1 に A,M 等セット
                             MOVE    "image  /"  TO      POT1-REC (P:8)
                             ADD     8           TO      P
                             MOVE    SW-YOUTUBE  TO      POT1-REC
                                                        (P - 3:2)
                           END-IF
                         ELSE
                           MOVE    "image/"    TO      POT1-REC (P:6)
                           ADD     6           TO      P
                         END-IF
                           MOVE    K2          TO      L
                           MOVE    WK-TITLE (1:K2) TO  POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE   ".jpg' loading='lazy' alt=''><br><br>"
                                               TO      POT1-REC (P:36)
                           ADD     36          TO      P
                       ELSE
                           MOVE    TBL01-IMG-LEN (TBL01-IDX) TO L
                           MOVE    TBL01-IMG (TBL01-IDX)
                                               TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    "' loading='lazy' alt=''><br><br>"
                                               TO      POT1-REC (P:32)
                           ADD     32          TO      P
                      END-IF
                   END-IF

      *    *** 21=XVI,25=XVI2,30=XVIS
      *    *** 50=MissAV
                   IF      WK-FILE     =       "021"
                                            OR "025"
                                            OR "030"
                                            OR "050"
                       IF      WK-ITEM3    =       "OF "
                               CONTINUE
                       ELSE
                               MOVE    WK-TITLE-LEN TO    L
                               MOVE    WK-TITLE    TO     POT1-REC (P:L)
                               ADD     L           TO     P

                               MOVE    "<br><br>"  TO     POT1-REC (P:8)
                               ADD     8           TO     P
                       END-IF
                   END-IF

                   EVALUATE TRUE
      *    *** 22=DMM
                       WHEN WK-FILE   = "022"
                           MOVE    WK-TITLE-LEN TO     L
                           MOVE    WK-TITLE    TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    "<br><br>"  TO      POT1-REC (P:8)
                           ADD     8           TO      P
      *    *** 21=XVI,25=XVI2,30=XVIS
      *    *** 50=MissAV
                       WHEN ( WK-FILE   = "021"
                                       OR "025" OR "030" 
                                       OR "050")
                        AND WK-ITEM3  = "OF"

                           MOVE    WK-TITLE-LEN TO     L
                           MOVE    WK-TITLE    TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           IF      WK-FILE     =       "025"
                               MOVE    "<br>"      TO     POT1-REC (P:4)
                               ADD     4           TO      P

                               MOVE    NUMVAL (WK-ITEM4) TO WK-SU
                               MOVE    WK-SU       TO    POT1-REC (P:11)
                               ADD     11          TO      P
                           END-IF

                           MOVE    "<br><br>"  TO      POT1-REC (P:8)
                           ADD     8           TO      P
                       WHEN WK-TITLE-A (1:27) = 
                            "https://www.xvideos.com/?k="
                           MOVE    "SEARCH"    TO      POT1-REC (P:6)
                           ADD     6           TO      P
                       WHEN WK-TITLE-A (1:31) = 
                            "https://www.xvideos.com/models/"
                           MOVE    "MODELS"    TO      POT1-REC (P:6)
                           ADD     6           TO      P
                       WHEN WK-TITLE-A (1:33) = 
                            "https://www.xvideos.com/pornstars"
                           MOVE    "PORNSTARS" TO      POT1-REC (P:9)
                           ADD     9           TO      P
      *    *** https://www.xvideos.com/model-channels/gina-gerson =>
      *    *** https://www.xvideos.com/pornstar-channels/gina-gerson
      *    *** に変換してる
                       WHEN WK-TITLE-A (1:34) = 
                            "https://www.xvideos.com/model-channels/"
                           MOVE    "MODEL-CHANNELS" TO POT1-REC (P:14)
                           ADD     14          TO      P
                       WHEN SW-MISSAV = "N"
                           CONTINUE
      *    *** この下の処理不明、不具合出たら修正する
                       WHEN OTHER
                           MOVE    WK-TITLE-A (25:30) TO POT1-REC (P:30)
                           ADD     30          TO      P
                   END-EVALUATE

                   MOVE    "</a>"      TO      POT1-REC (P:4)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   IF      WK-ITEM3    =       "OF "
                           GO  TO  S100-40
                   ELSE
                           CONTINUE
                   END-IF
           END-IF

      *    *** 女性、男性
           IF      WK-TITLE    =       X"E5A5B3E680A7"
                                    OR X"E794B7E680A7"
                   MOVE    WK-TITLE    TO      POT1-REC (1:)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
                   GO  TO  S100-40
           END-IF
           .

       S100-20-1.

      *    *** 21=XVI,30=XVIS
           IF      WK-FILE     =       "021" OR "030"
                   IF      SW-XVI      =       "Y"
                           CONTINUE
                   ELSE
      *    *** SW-XVI = "N" は
      *    *** YOUTUBE,WIKI 表示させないため
                           GO  TO  S100-30
                   END-IF
           ELSE
                   CONTINUE
           END-IF

      *    *** 22=DMM
           IF      WK-FILE     =       "022"
                   IF      SW-DMM      =       "Y"
                           CONTINUE
                   ELSE
      *    *** SW-DMM = "N" は
      *    *** YOUTUBE,WIKI 表示させないため
                           GO  TO  S100-30
                   END-IF
           ELSE
                   CONTINUE
           END-IF

      *    *** 50=MissAV
           IF      WK-FILE     =       "050"
                   IF      WK-COUNT-1   NOT =      ZERO
                        OR WK-COUNT-2   NOT =      ZERO
                        OR WK-COUNT-3   NOT =      ZERO
                        OR WK-COUNT-4   NOT =      ZERO
                        OR WK-COUNT-5   NOT =      ZERO
                        OR WK-COUNT-6   NOT =      ZERO
                        OR WK-COUNT-7   NOT =      ZERO
                        OR WK-COUNT-8   NOT =      ZERO
                        OR WK-COUNT-9   NOT =      ZERO
      *    *** 女優、男優のみ、ＹｏｕＴｕｂｅ出力
                     IF      WK-COUNT-1   NOT =      ZERO
                          OR WK-COUNT-8   NOT =      ZERO
                           CONTINUE
                     ELSE
                         GO  TO  S100-30
                     END-IF
                   ELSE
                           IF      SW-MISSAV   =       "N"
      *    *** SW-MISSAV = "N" は
      *    *** YOUTUBE,WIKI 表示させないため
                                   GO  TO  S100-30
                           ELSE
                                   CONTINUE
                           END-IF
                   END-IF
           ELSE
                   CONTINUE
           END-IF

      *    *** 29=DMM 検索
           IF      WK-FILE     =       "029"
      *    *** 32=Youtube 動画サムネイル拡大
                                    OR "032"
      *    *** 34=DMM 動画サムネイル拡大
                                    OR "034"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                                    OR "062"
      *    *** 65 みんなのAV.com 検索結果 画像拡大
      *    *** 66 MissAV 女優リスト ランク順
                                    OR "065"
                                    OR "066"
                   GO  TO  S100-30
           END-IF



      *    *** 上の段
      *    *** 18=XVI 国別
           IF      WK-FILE     =       "018"
                   MOVE    "<a href='https://www.xvideos.com/?k="
                                       TO      POT1-REC (1:)
                   MOVE    37          TO      P
           ELSE
      *    *** YouTube %23=#
      *    *** %23=# やめる
                   MOVE
           "<a href='https://www.youtube.com/results?search_query="
                                       TO      POT1-REC (1:)
                   MOVE    55          TO      P
           END-IF

      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"
                   MOVE    K2          TO      WK-TITLE-LEN
           END-IF

      *    *** % セット止める
      *     MOVE    WK-TITLE-LEN TO     WDE03-BUF1-LEN
      *     CALL    "DECODE03"  USING   WK-TITLE
      *                                 WDE03-BUF1-LEN
      *                                 WDE03-BUF2

      *     MOVE    SPACE       TO      POT1-REC
      *     MOVE    ZERO        TO      J2

      *     PERFORM VARYING J FROM 1 BY 1
      *             UNTIL J > WK-TITLE-LEN

      *         EVALUATE TRUE
      *             WHEN WK-TITLE (J:1) = SPACE
      *                 ADD     1           TO      J2
      *                 MOVE    "+"         TO      POT1-REC (J2:1)

      *    *** & はセットしない
      *             WHEN WK-TITLE (J:1) = "&"
      *                 CONTINUE

      *             WHEN WK-TITLE (J:1) = "#" OR "$" OR "%" OR "&" OR "'"
      *                 OR "=" OR "|" OR "^" OR "\" 
      *           OR "@" OR "[" OR ";" OR ":" OR "]" OR "." OR "/" 
      *                 OR "`" OR "{" OR "+" OR "}" OR "?" 
      *                 OR '"' OR "<" OR ">"
      *                 ADD     1           TO      J2
      *                 MOVE    "%"         TO      POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)

      *    *** 1ﾊﾞｲﾄ記号、英字、数字、ｶﾀｶﾅ そのままセット
      *             WHEN  ( WK-TITLE (J:1) >= "!" 
      *                 AND WK-TITLE (J:1) <= "~" )
      *                OR ( WK-TITLE (J:1) >= "｡"
      *                 AND WK-TITLE (J:1) <= "ﾟ" )
      *                 ADD     1           TO      J2
      *                 MOVE    WK-TITLE (J:1) TO   POT1-REC (J2:1)

      *    *** 3文字一度に変換 UTF8 ３文字体系のみ対応
      *             WHEN OTHER
      *                 ADD     1           TO      J2
      *                 MOVE    "%"         TO      POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)

      *                 ADD     1           TO      J
      *                 ADD     1           TO      J2
      *                 MOVE    "%"         TO      POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)

      *                 ADD     1           TO      J
      *                 ADD     1           TO      J2
      *                 MOVE    "%"         TO      POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)
      *         END-EVALUATE

      *         IF      J2          >       500
      *                 DISPLAY WK-PGM-NAME "WK-PIN1-CNT2=" WK-PIN1-CNT2
      *                         " WK-TITLE-LEN ERROR=" WK-TITLE-LEN
      *                         " J2=" J2 " S100-20"
      *                 STOP    RUN
      *         ELSE
      *    *** キーワード ２０文字までとする
      *                     IF      J2          >=      60
      *                             MOVE    WK-TITLE-A-LEN TO   J
      *                     END-IF
      *                 CONTINUE
      *         END-IF
      *     END-PERFORM



      *    *** 上の段
           MOVE    SPACE       TO      WK-KENSAKU2
           MOVE    ZERO        TO      J2

           PERFORM VARYING J FROM 1 BY 1
                   UNTIL J > WK-TITLE-LEN
                     OR J2 >= 200

               EVALUATE TRUE
      *    *** SPACE,記号 はセットしない
                   WHEN WK-TITLE (J:1) = SPACE
                       OR "!" OR '"' OR "#" OR "$"
                       OR "%" OR "&" OR "'" OR "(" 
                       OR ")" OR "=" OR "~" OR "|" OR "`" OR "{" OR "+"
                       OR "*" OR "}" OR "<" OR ">" OR "?" OR "_"
                       OR "," OR "." OR "/" 
                       OR ";" OR ":" OR "]" 
                       OR "@" OR "[" 
                       OR "-" OR "^" OR "\"
                       CONTINUE

      *    *** ・  はセットしない
                   WHEN WK-TITLE (J:3) = X"E383BB"
      *    *** ！  はセットしない
                     OR WK-TITLE (J:3) = X"EFBC81"
      *    *** ＆  はセットしない
                     OR WK-TITLE (J:3) = X"EFBC86"
      *    *** ’  はセットしない
                     OR WK-TITLE (J:3) = X"E28099"
                       ADD     2           TO      J

      *    *** 
                   WHEN OTHER
                       ADD     1           TO      J2
                       MOVE    WK-TITLE (J:1) TO   WK-KENSAKU2 (J2:1)

               END-EVALUATE
 
               IF      J2          >       200
                       DISPLAY WK-PGM-NAME "WK-PIN1-CNT2=" WK-PIN1-CNT2
                               " WK-TITLE-LEN ERROR=" WK-TITLE-LEN
                               " J2=" J2 " S100-20-KENSAKU2"
                       STOP    RUN
               ELSE
                       CONTINUE
               END-IF
           END-PERFORM
           MOVE    J2          TO      WK-KENSAKU2-LEN

           .
       S100-21.

           MOVE    WK-TITLE-LEN TO     L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'>"        TO      POT1-REC (P:2)
           ADD     2           TO      P

      *    *** 15=アイドル大図鑑 名前順、グループ順
      *    *** FILE=15 WK-ITEM3=IMG
           IF      WK-FILE     =       "015"
               IF      WK-TITLE-A (1:1) =  SPACE
                   IF  WK-ITEM3 (1:1) =    SPACE
                       CONTINUE
                   ELSE
                       MOVE    "<img src='" TO     POT1-REC (P:10)
                       ADD     10          TO      P

                       MOVE    WK-ITEM3-LEN TO     L
                       MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                       ADD     L           TO      P

                       MOVE    "' loading='lazy' alt=''><br><br>"
                                           TO      POT1-REC (P:32)
                       ADD     32          TO      P
                       GO  TO  S100-21-10
                   END-IF
               ELSE
      *    *** WK-TITLE-A NOT = SPACE AND WK-ITEM3 (1:1) NOT = SPACE は
      *    *** グループ名、ＨＴＴＰ、ＩＭＧ　前のステップで記述済
      *    *** WK-TITLE-A NOT = SPACE AND WK-ITEM3 (1:1) = SPACE はない
                   GO  TO  S100-21-10
               END-IF
           END-IF

      *    *** FILE=27 韓国女優,WK-TITLE-A=IMG
      *    *** FILE=61 中国女優
           IF      WK-FILE     =       "027" OR "061"
               IF      WK-ITEM3    =       SPACE
                       CONTINUE
               ELSE
                   MOVE    "<img src='" TO     POT1-REC (P:10)
                   ADD     10          TO      P

                   MOVE    WK-ITEM3-LEN TO     L
                   MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "' loading='lazy' alt=''><br><br>"
                                       TO      POT1-REC (P:32)
                   ADD     32          TO      P
                   GO  TO  S100-21-10
               END-IF
           END-IF

      *    *** 64=音韓、女性韓国アイドルグループ,WK-TITLE-A=IMG
           IF      WK-FILE     =       "064"

                   IF      WK-ITEM3 (1:1) NOT = SPACE
      *    *** WK-ITEM3 順位
                           MOVE    WK-ITEM3    TO      WK-JYUNI1
                           MOVE    WK-JYUNI    TO      POT1-REC (P:13)
                           ADD     13          TO      P

                           MOVE    "<br><br>"  TO      POT1-REC (P:8)
                           ADD     8           TO      P
                   END-IF

      *    *** WK-TITLE-A = IMG 入れてたを止め、TEST54.PIN2 からの
      *    *** セットに変える
                   IF      WK-TITLE-A (1:1) NOT = SPACE

                       MOVE    "<img src='" TO     POT1-REC (P:10)
                       ADD     10          TO      P

                       MOVE    WK-TITLE-A-LEN TO   L
                       MOVE    WK-TITLE-A    TO    POT1-REC (P:L)
                       ADD     L           TO      P

                       MOVE    "' loading='lazy' alt=''><br><br>"
                                           TO      POT1-REC (P:32)
                       ADD     32          TO      P
                   ELSE
                     IF      SW-SEARCH   =       "Y"
                       MOVE    "<img src='" TO      POT1-REC (P:10)
                       ADD     10           TO      P

                       IF      TBL01-IMG (TBL01-IDX) = SPACE
                           MOVE    "image/"    TO      POT1-REC (P:6)
                           ADD     6           TO      P

                           MOVE    K2          TO      L
                           MOVE    WK-TITLE (1:K2) TO  POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE   ".jpg' loading='lazy' alt=''><br><br>"
                                               TO      POT1-REC (P:27)
                           ADD     36          TO      P
                       ELSE
                           MOVE    TBL01-IMG-LEN (TBL01-IDX) TO  L
                           MOVE    TBL01-IMG (TBL01-IDX) 
                                               TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    "' loading='lazy' alt=''><br><br>"
                                               TO      POT1-REC (P:32)
                           ADD     32          TO      P
                       END-IF
                     END-IF
                   END-IF

                   GO  TO  S100-21-10
           END-IF

      *    *** 67=美韓、韓国女優
           IF      WK-FILE     =       "067"

                   IF      WK-ITEM3 (1:1) NOT = SPACE
      *    *** WK-ITEM3 順位
                           MOVE    WK-ITEM3    TO      WK-JYUNI1
                           MOVE    WK-JYUNI    TO      POT1-REC (P:13)
                           ADD     13          TO      P

                           MOVE    "<br><br>"  TO      POT1-REC (P:8)
                           ADD     8           TO      P
                   END-IF

                   MOVE    "<img src='" TO     POT1-REC (P:10)
                   ADD     10          TO      P

                   MOVE    WK-TITLE-A-LEN TO   L
                   MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "' loading='lazy' alt=''><br><br>"
                                       TO      POT1-REC (P:32)
                   ADD     32          TO      P

                   GO  TO  S100-21-10
           END-IF

      *    *** IMG データ声優は//YouTube声優/image/から、全部画像が登録
      *    *** されている事としてhtml作成する
      *    *** 女優データは//YouTube汎用/image から

      *    *** 52=NETFLIX
           IF      WK-FILE     =       "052"
                   IF       WK-JYAPARI-CNT =       1
      *                     MOVE    "<img src='../YouTube"
      *                                         TO      POT1-REC
      *    *** 声優
      *                     MOVE    X"E5A3B0E584AA"
      *                                         TO      POT1-REC (21:6)
      *                     MOVE    "/image/"
      *    *** 声優の画像データスマホでフォルダー間読み込め無いため、
      *    *** YouTube汎用/image にもコピーした
                           MOVE    "<img src='image/"
                                               TO      POT1-REC (P:16)
                           ADD     16          TO      P

                           MOVE    WK-TITLE-LEN TO     L
                           MOVE    WK-TITLE    TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE   ".jpg' loading='lazy' alt=''><br><br>"
                                               TO      POT1-REC (P:36)
                           ADD     36          TO      P
                   ELSE
                           MOVE    "<img src='" TO     POT1-REC (P:10)
                           ADD     10          TO      P

      *    *** 52=NETFLIX の時、女優はTEST53.NETFLIX.PIN1 でIMGセットすること
                           MOVE    WK-ITEM3-LEN TO     L
                           MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    "' loading='lazy' alt=''><br><br>"
                                               TO      POT1-REC (P:32)
                           ADD     32          TO      P
                   END-IF
                   GO  TO  S100-21-10
           END-IF

           IF      SW-SEARCH   =       "Y"
      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
               IF      WK-FILE     =       "021" OR "022"
                                        OR "025" OR "030"
                                        OR "050"

                   CONTINUE
               ELSE
                 IF      TBL01-IMG (TBL01-IDX) = SPACE
                   MOVE    "<img src='image/"
                                       TO      POT1-REC (P:16)
                   ADD     16          TO      P

                   MOVE    WK-TITLE-LEN TO     L
                   MOVE    WK-TITLE     TO     POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    ".jpg' loading='lazy' alt=''><br><br>"
                                       TO      POT1-REC (P:36)
                   ADD     36          TO      P
                 ELSE
                       MOVE    "<img src='"
                                           TO      POT1-REC (P:10)
                       ADD     10          TO      P

                       MOVE    TBL01-IMG-LEN (TBL01-IDX) TO L
                       MOVE    TBL01-IMG (TBL01-IDX) TO  POT1-REC (P:L)
                       ADD     L           TO      P

                       MOVE    "' loading='lazy' alt=''><br><br>"
                                           TO      POT1-REC (P:32)
                       ADD     32          TO      P
                 END-IF
               END-IF
           END-IF

           .
       S100-21-10.

      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"
                   MOVE    "YouTube"   TO      POT1-REC (P:7)
                   ADD     7           TO      P
           ELSE
                   IF      WK-ITEM4 (1:3) =     "<b>"
                        OR WK-ITEM5 (1:3) =     "<b>"
                           MOVE    "<b>"       TO      POT1-REC (P:3)
                           ADD     3           TO      P

                           MOVE    WK-TITLE-LEN TO     L
                           MOVE    WK-TITLE    TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    "</b>"      TO      POT1-REC (P:4)
                           ADD     4           TO      P
                   ELSE
                           MOVE    WK-TITLE-LEN TO     L
                           MOVE    WK-TITLE    TO      POT1-REC (P:L)
                           ADD     L           TO      P
                   END-IF
           END-IF

           MOVE    "<br></a>"  TO      POT1-REC (P:8)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT



      *    *** 上の段

      *    *** ハッシュタグ追加

      *    *** 18=XVI 国別
           IF      WK-FILE     =       "018"
                OR WK-TITLE-A (1:27) = "https://www.minnano-av.com/"
                   GO  TO  S100-20-20
           ELSE
                   MOVE    "<a href='https://www.youtube.com/hashtag/"
                                       TO      POT1-REC (1:)
                   MOVE    42          TO      P
           END-IF

           MOVE    WK-KENSAKU2-LEN TO  L
           MOVE    WK-KENSAKU2 TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br>#"   TO      POT1-REC (P:7)
           ADD     7           TO      P

           MOVE    WK-TITLE-LEN TO     L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "</a>"      TO      POT1-REC (P:4)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT



      *    *** YOUTUBE MUSIC

      *    *** 01=ポピュラー音楽の音楽家一覧 (日本・グループ)
      *    *** 02=ポピュラー音楽の音楽家一覧 (日本・個人)
      *    *** 03=ポピュラー音楽の音楽家一覧 (日本以外・グループ)
      *    *** 04=ポピュラー音楽の音楽家一覧 (日本以外・個人)
      *    *** 05=韓国のガール・グループ
      *    *** 06=日本の女性アイドルグループ
      *    *** 08=E-girls
      *    *** 10=アイカツ主題歌・挿入歌
      *    *** 11=芸能人・誕生日順　（女性・男性）
      *    *** 12=芸能人・誕生日順　（女性）
      *    *** 13=芸能人 名前順（女性・男性、女性、男性）
      *    *** 14=日本の女優一覧2000年代生まれ 名前順、誕生日順
      *    *** 15=アイドル大図鑑 名前順、グループ順
      *    *** 16=日本の女優一覧1990年代生まれ"
      *    *** 17=日本の女優一覧
      *    *** 20=クラシック作曲家一覧
      *    *** 
      *    *** 35=香港の女性歌手
      *    *** 36=香港の男性歌手
      *    *** 37=中国の女性歌手
      *    *** 38=中国の男性歌手
      *    *** 39=台湾の女性歌手
      *    *** 40=台湾の男性歌手
      *    *** 41=中国大陸女性アーティスト一覧
      *    *** 42=中国大陸男性アーティスト一覧
      *    *** 43=中国大陸グループ性アーティスト一覧
      *    *** 44=香港台湾女性アーティスト一覧
      *    *** 45=香港台湾男性アーティスト一覧
      *    *** 46=香港台湾グループアーティスト一覧
      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト２一覧
      *    *** 49=中国系アーティスト３一覧
      *    *** 63=昭和アイドル
      *    *** 64=音韓、女性韓国アイドルグループ
      *    *** 67=美韓、韓国女優
           IF      WK-FILE     =       "001" OR "002" OR "003" OR "004"
                                    OR "005" OR "006" OR "008"
                                    OR "010" OR "011" OR "012"
                                    OR "013" OR "014" OR "015" OR "016"
                                    OR "017" OR "020"
                                    OR "035" OR "036" OR "037" OR "038"
                                    OR "039" OR "040" OR "041" OR "042"
                                    OR "043" OR "044" OR "045" OR "046"
                                    OR "047" OR "048" OR "049"
                                    OR "063" OR "064"
                                    OR "067"

                   MOVE   "<a href='https://music.youtube.com/search?q="
                                       TO      POT1-REC (1:)
                   MOVE    45          TO      P

                   MOVE    WK-KENSAKU2-LEN TO  L
                   MOVE    WK-KENSAKU2 TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br>YouTube Music"
                                       TO      POT1-REC (P:23)
                   ADD     23          TO      P

                   MOVE    "</a>"      TO      POT1-REC (P:4)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF



           .
       S100-20-20.
           IF      SW-YOUTUBE1  =       "Y"
                   GO  TO  S100-22
           END-IF

      *    *** 35=香港の女性歌手
      *    *** 36=香港の男性歌手
      *    *** 37=中国の女性歌手
      *    *** 38=中国の男性歌手
      *    *** 39=台湾の女性歌手
      *    *** 40=台湾の男性歌手
      *    *** 41=中国大陸女性アーティスト一覧
      *    *** 42=中国大陸男性アーティスト一覧
      *    *** 43=中国大陸グループ性アーティスト一覧
      *    *** 44=香港台湾女性アーティスト一覧
      *    *** 45=香港台湾男性アーティスト一覧
      *    *** 46=香港台湾グループアーティスト一覧
      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト２一覧
      *    *** 49=中国系アーティスト３一覧

           IF     WK-FILE      =       "035" OR "036" OR "037" OR "038"
                                    OR "039" OR "040" OR "041" OR "042"
                                    OR "043" OR "044" OR "045" OR "046"
                                    OR "047" OR "048" OR "049"

      *    *** bilibili
                   MOVE
                   "<a href='https://search.bilibili.com/all?keyword="
                                       TO      POT1-REC (1:)
                   MOVE    50          TO      P

                   MOVE    WK-TITLE-LEN TO     L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br>bilibili</a>" 
                                       TO      POT1-REC (P:22)
                   ADD     22          TO      P

      *    *** baidu
                   MOVE
                   "<a href='https://m.baidu.com/from=844b/s?word="
                                       TO      POT1-REC (P:47)
                   ADD     47          TO      P

                   MOVE    WK-TITLE-LEN TO     L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     L           TO      P

      *    *** 歌曲
                   MOVE    "%E6%AD%8C%E6%9B%B2"
                                       TO      POT1-REC (P:18)
                   ADD     18          TO      P

                   MOVE    "'><br><br>baidu</a>"
                                       TO      POT1-REC (P:19)
                   ADD     19          TO      P

                   GO  TO  S100-21-20
           END-IF

      *    *** x

           MOVE    "<a href='https://x.com/search?q="
                               TO      POT1-REC (1:)
           MOVE    33          TO      P

           MOVE    WK-TITLE-LEN TO     L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>X</a>" 
                               TO      POT1-REC (P:15)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** instagram

           MOVE
         "<a href='https://www.instagram.com/explore/search/keyword/?q="
                               TO      POT1-REC (1:)
           MOVE    62          TO      P

           MOVE    WK-TITLE-LEN TO     L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>instagram</a>"
                               TO      POT1-REC (P:23)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** 上の段

      *    *** google
           MOVE    "<a href='https://www.google.co.jp/search?q="
                               TO      POT1-REC (1:)
           MOVE    44          TO      P

           MOVE    WK-TITLE-LEN TO     L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>google</a>"
                               TO      POT1-REC (P:20)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** wiki
           MOVE    "<a href='https://ja.wikipedia.org/wiki/"
                               TO      POT1-REC
           MOVE    40          TO      P

           MOVE    WK-TITLE-LEN TO     L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>wiki</a>"
                               TO      POT1-REC (P:18)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S100-21-20.

      *    *** 07=日本の女性アイドル
      *    *** 11=芸能人・誕生日順　（女性・男性）
      *    *** 12=芸能人・誕生日順　（女性）
      *    *** 13=芸能人 名前順（女性・男性、女性、男性）
      *    *** 14=日本の女優一覧2000年代生まれ 名前順、誕生日順
      *    *** 15=アイドル大図鑑 名前順、グループ順 は除く
      *    *** 16=日本の女優一覧1990年代生まれ
      *    *** 17=日本の女優一覧
      *    *** 27=韓国女優
      *    *** 61=中国女優
           IF      WK-FILE     =       "007" OR "011" OR "012" OR "013"
                                    OR "014" OR "015"
                                    OR "016" OR "017" OR "027"
                                    OR "061"
      *    *** netflix
                   MOVE
                   "<a href='https://www.netflix.com/search?q="
                                       TO      POT1-REC (1:)
                   MOVE    43          TO      P

                   MOVE    WK-TITLE-LEN TO     L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br>netflix 1</a>"
                                       TO      POT1-REC (P:23)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

      *    *** DECODE08 で対応に変更
      *    *** 14=日本の女優一覧2000年代生まれ 名前順、誕生日順
      *     IF      WK-FILE     =       "014"
      *         AND WK-ITEM4 (1:1) NOT = SPACE
      *    *** netflix
      *             MOVE    "<a href='" TO      POT1-REC (1:)
      *             MOVE    10          TO      P

      *             MOVE    WK-ITEM4-LEN TO     L
      *             MOVE    WK-ITEM4    TO      POT1-REC (P:L)
      *             ADD     L           TO      P

      *             MOVE    "'><br><br>netflix 2</a>"
      *                                 TO      POT1-REC (P:23)

      *             WRITE   POT1-REC
      *             ADD     1           TO      WK-POT1-CNT
      *     END-IF

      *    *** 07=日本の女性アイドル
      *    *** 11=芸能人・誕生日順　（女性・男性）
      *    *** 12=芸能人・誕生日順　（女性）
      *    *** 13=芸能人 名前順（女性・男性、女性、男性）
      *    *** 14=日本の女優一覧2000年代生まれ 名前順、誕生日順 は除く
      *    *** 15=アイドル大図鑑 名前順、グループ順
      *    *** 16=日本の女優一覧1990年代生まれ
      *    *** 17=日本の女優一覧
      *    *** 27=韓国女優
      *    *** 61=中国女優

           IF      WK-FILE     =       "007" OR "011" OR "012" OR "013"
                                    OR "014"
                                    OR "015" OR "016" OR "017" OR "027"
                                    OR "061"

                   MOVE    "SEARCH"    TO      WDE08-ID
      *    *** 該当女優名のNETFLIX データ取得する
                   MOVE    WK-TITLE    TO      WDE08-NAME
                   MOVE    WK-TITLE-LEN TO     WDE08-NAME-LEN
                   CALL    "DECODE08"  USING   WDE08-DECODE08-AREA

                   IF      WDE08-SEARCH =      "Y"
      *    *** netflix
                           MOVE    "<a href='" TO      POT1-REC (1:)
                           MOVE    10          TO      P

                           MOVE    WDE08-NFADDR-LEN TO L
                           MOVE    WDE08-NFADDR TO     POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    "'><br><br>netflix 2</a>"
                                       TO      POT1-REC (P:23)

                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                   END-IF
           END-IF

      *    *** 14=日本の女優一覧2000年代生まれ 名前順、誕生日順
           IF      WK-FILE     =       "014"
               AND WK-TITLE-A (1:1) NOT = SPACE

                   MOVE    "<br><br>"  TO      POT1-REC (P:8)
                   ADD     8           TO      P

      *    *** 誕生日
                   MOVE    WK-TITLE-A-LEN TO   L
                   MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                   ADD     L           TO      P
           END-IF

      *    *** 13=芸能人 名前順（女性・男性、女性、男性）
           IF      WK-FILE     =       "013"

                   MOVE    "<br><br>"  TO      POT1-REC (P:8)
                   ADD     8           TO      P

      *    *** 誕生日<br>NN歳
                   MOVE    WK-TITLE-A-LEN TO   L
                   MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                   ADD     L           TO      P
           END-IF

      *    *** 27=韓国女優
      *    *** 27 TEST53_actress_kr.PIN1 にNETFLIX データ持つのをやめる
      *    *** TEST53_NETFLIX.PIN1 にデータ持たせ、DECODE08 で対応する
      *     IF      WK-FILE     =       "027"
      *         AND WK-TITLE-A NOT =   SPACE
      *    *** netflix
      *             MOVE    "<a href='" TO      POT1-REC (1:)
      *             MOVE    10          TO      P

      *             MOVE    WK-TITLE-A-LEN TO   L
      *             MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
      *             ADD     L           TO      P

      *             MOVE    "'><br><br>netflix 2</a>"
      *                                 TO      POT1-REC (P:23)

      *             WRITE   POT1-REC
      *             ADD     1           TO      WK-POT1-CNT
      *     END-IF

      *    *** 52=NETFLIX
           IF      WK-FILE     =       "052"
      *    *** netflix
                   MOVE
                   "<a href='https://www.netflix.com/search?q="
                                       TO      POT1-REC (1:)
                   MOVE    43          TO      P

                   MOVE    WK-TITLE-LEN TO     L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br>netflix 1</a>"
                                       TO      POT1-REC (P:23)

                   IF      WK-TITLE-A (1:1) NOT = SPACE
      *    *** 伊藤美来,https://www.netflix.com/browse/m/person/40025430 ,,
      *    *** ID=40025430 等有り

                           MOVE    "<a href='" TO      POT1-REC (P:9)
                           ADD     1           TO      P

                           MOVE    WK-TITLE-A-LEN TO   L
                           MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
                           ADD     L           TO      P

                           MOVE    "'><br><br>netflix 2</a>"
                                       TO      POT1-REC (P:23)
                   END-IF

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

      *    *** 64=音韓、女性韓国アイドルグループ,WK-TITLE-A=IMG
      *    *** 67=美韓、韓国女優
      *    *** 
           IF      WK-FILE     =       "064"
                                    OR "067"
                   GO  TO  S100-30
           END-IF

           .
       S100-22.
      *    *** WK-FILE=21 XVI, 22 DMM, 25 XVI2, 30 XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"

      *    *** 26=お菓子系２
                                    OR "026"

      *    *** 23=お菓子系．ｃｏｍ
                                    OR "023"

      *    *** 28=expo_jam_2018
                                    OR "028"

      *    *** 52=NETFLIX
                                    OR "052"
                   GO  TO  S100-30
           END-IF

           IF      WK-TITLE-A  =       SPACE
                   GO  TO  S100-30
           ELSE
      *    *** 15=アイドル大図鑑 名前順、グループ順
               IF      WK-FILE  = "015"
                   AND SW-YOUTUBE2 = "G"
                       GO  TO  S100-30
               ELSE
                       CONTINUE
               END-IF
           END-IF

      *    *** FILE=27 韓国女優,WK-TITLE-A=IMG
           IF      WK-FILE     =       "027"
                   GO  TO  S100-30
           END-IF


      *    *** 18=XVI 国別
           IF      WK-FILE     =       "018"
                   CONTINUE
           ELSE
                   MOVE    "<br><br><br>" TO   POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

      *    *** 41=中国大陸女性アーティスト一覧
      *    *** 42=中国大陸男性アーティスト一覧
      *    *** 43=中国大陸グループ性アーティスト一覧
      *    *** 44=香港台湾女性アーティスト一覧
      *    *** 45=香港台湾男性アーティスト一覧
      *    *** 46=香港台湾グループアーティスト一覧
      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト２一覧
      *    *** 49=中国系アーティスト３一覧
                   IF  ( WK-FILE      = "041" OR "042" OR "043"
                                     OR "044" OR "045" OR "046" OR "047" 
                                     OR "048" OR "049" )
                     IF WK-ITEM4    NOT =   SPACE

                       MOVE    "<a href='" TO      POT1-REC (1:)
                       MOVE    10          TO      WK-POT1-CNT

                       MOVE    WK-ITEM4-LEN TO     L
                       MOVE    WK-ITEM4    TO      POT1-REC (P:L)
                       ADD     L           TO      P

                       MOVE    "'><br>"    TO      POT1-REC (P:6)

                       IF  WK-ITEM3 NOT = SPACE 

                         MOVE    "<img src='" TO     POT1-REC (P:10)
                         ADD     10          TO      P

                         MOVE    WK-ITEM3-LEN TO     L
                         MOVE    WK-ITEM3    TO      POT1-REC (P:L)
                         ADD     L           TO      P

                         MOVE    "' loading='lazy' alt=''><br><br>"
                                             TO      POT1-REC (P:32)
                         ADD     32          TO      P
                       END-IF

                       MOVE    "</a>"      TO      POT1-REC (P:4)

                       WRITE   POT1-REC
                       ADD     1           TO      WK-POT1-CNT
                     END-IF
                   END-IF
           END-IF

      *    *** 11=芸能人・誕生日順　（女性・男性）
      *    *** 12=芸能人・誕生日順　（女性）
           IF      WK-FILE     =       "011" OR "012"
                   MOVE    SPACE       TO      WK-TITLE-A1
                                               WK-TITLE-A2
                   MOVE    ZERO        TO      WK-TITLE-A1-LEN
                                               WK-TITLE-A2-LEN
                   UNSTRING WK-TITLE-A DELIMITED BY "<br>"
                            INTO
                            WK-TITLE-A1 COUNT WK-TITLE-A1-LEN
                            WK-TITLE-A2 COUNT WK-TITLE-A2-LEN

                   IF      WK-TITLE-A2-LEN =   ZERO

                           MOVE    "<br><br>"  TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT

                           MOVE    WK-TITLE-A1 TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                           GO  TO  S100-30
                   ELSE

                           MOVE    "<br><br>"  TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT

                           MOVE    WK-TITLE-A2 TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT

                           MOVE    WK-TITLE-A1 TO      WK-TITLE-A
                           MOVE    WK-TITLE-A1-LEN TO  WK-TITLE-A-LEN
                           GO  TO  S100-23
                   END-IF
           END-IF

      *    *** 月
           IF    ( WK-TITLE-A (2:3) =  X"E69C88"
                OR WK-TITLE-A (3:3) =  X"E69C88" )
              AND
      *    *** 日
                 ( WK-TITLE-A (6:3) =  X"E697A5"
                OR WK-TITLE-A (7:3) =  X"E697A5"
                OR WK-TITLE-A (8:3) =  X"E697A5" )
                   GO  TO  S100-30
           END-IF

      *    *** YYYY年MM月DD日
      *    *** 月
           IF    ( WK-TITLE-A (09:3) =  X"E69C88"
                OR WK-TITLE-A (10:3) =  X"E69C88" )
              AND
      *    *** 日
                 ( WK-TITLE-A (13:3) =  X"E697A5"
                OR WK-TITLE-A (14:3) =  X"E697A5"
                OR WK-TITLE-A (15:3) =  X"E697A5" )
                   GO  TO  S100-30
           END-IF

      *    *** YYYY-MM-DD
           IF      WK-TITLE-A (01:4) IS  NUMERIC
               AND WK-TITLE-A (05:1) =   "-"
               AND WK-TITLE-A (06:2) IS  NUMERIC
               AND WK-TITLE-A (08:1) =   "-"
               AND WK-TITLE-A (09:2) IS  NUMERIC
                   GO  TO  S100-30
           END-IF

      *    *** YYYY-??-??
           IF      WK-TITLE-A (01:4) IS  NUMERIC
               AND WK-TITLE-A (05:1) =   "-"
               AND WK-TITLE-A (06:2) =   "??"
               AND WK-TITLE-A (08:1) =   "-"
               AND WK-TITLE-A (09:2) =   "??"
                   GO  TO  S100-30
           END-IF

      *    *** OPテーマ,EDテーマ
           IF    ( WK-TITLE-A (01:2) =   "OP" OR "ED" )
               AND WK-TITLE-A (03:9) =   X"E38386E383BCE3839E"
                   GO  TO  S100-30
           END-IF
           .
       S100-23.

      *    *** 18=XVI 国別
           IF      WK-FILE     =       "018"
                   MOVE    "<a href='https://www.xvideos.com/?k="
                               TO      POT1-REC (1:)
                   MOVE    37          TO      P
           ELSE

      *    *** YouTube %23=#
      *    *** %23=# やめる
                   MOVE
           "<a href='https://www.youtube.com/results?search_query="
                               TO      POT1-REC (1:)
                   MOVE    55          TO      P
           END-IF

      *    *** WK-TITLE-A < 100 の時、カンマ有なので、その長さで処理
      *    *** 超える時、最初のSPACEか・手前までとする
      *     IF      WK-TITLE-A-LEN <    100
      *             MOVE    WK-TITLE-A-LEN TO   WDE03-BUF1-LEN
      *     ELSE
      *             MOVE    ZERO        TO      WDE03-BUF1-LEN
      *             PERFORM VARYING J FROM 1 BY 1
      *                     UNTIL J > WK-TITLE-A-LEN
      *                  OR WK-TITLE-A (J:1) = SPACE
      *    *** ・
      *                  OR WK-TITLE-A (J:3) = X"E383BB"
      *                     ADD     1           TO      WDE03-BUF1-LEN
      *             END-PERFORM
      *     END-IF

      *     CALL    "DECODE03"  USING   WK-TITLE-A
      *                                 WDE03-BUF1-LEN
      *                                 WDE03-BUF2



      *    *** 下の段
      *    *** % セット止める
      *     MOVE    SPACE       TO      POT1-REC
      *     MOVE    ZERO        TO      J2
      *     PERFORM VARYING J FROM 1 BY 1
      **             UNTIL J > WK-TITLE-A-LEN
      *             UNTIL J > WDE03-BUF1-LEN

      *         EVALUATE TRUE
      *             WHEN WK-TITLE-A (J:1) = SPACE
      *                 ADD     1           TO      J2
      *                 MOVE    "+"         TO      POT1-REC (J2:1)

      *    *** & はセットしない
      *           WHEN WK-TITLE-A (J:1) = "&" 
      *                 CONTINUE
      *           WHEN WK-TITLE-A (J:1) = "#" OR "$" OR "%" OR "'"
      *                 OR "=" OR "|" OR "^" OR "\" 
      *           OR "@" OR "[" OR ";" OR ":" OR "]" OR "." OR "/"
      *                 OR "`" OR "{" OR "+" OR "}" OR "?" 
      *                 OR '"' OR "<" OR ">"
      *                 ADD     1           TO      J2
      *                 MOVE    "%"         TO      POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)

      *    *** 1ﾊﾞｲﾄ記号、英字、数字、ｶﾀｶﾅ そのままセット
      *             WHEN  ( WK-TITLE-A (J:1) >= "!" 
      *                 AND WK-TITLE-A (J:1) <= "~" )
      *                OR ( WK-TITLE-A (J:1) >= "｡"
      *                 AND WK-TITLE-A (J:1) <= "ﾟ" )
      *                 ADD     1           TO      J2
      *                 MOVE    WK-TITLE-A (J:1) TO POT1-REC (J2:1)

      *    *** 3文字一度に変換 UTF8 ３文字体系のみ対応
      *             WHEN OTHER

      *                 ADD     1           TO      J2
      *                 MOVE    "%"         TO      POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)***

      *                 ADD     1           TO      J
      *                 ADD     1           TO      J2
      *                 MOVE    "%"         TO      POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)

      *                 ADD     1           TO      J
      *                 ADD     1           TO      J2
      *                 MOVE    "%"         TO      POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *                 ADD     1           TO      J2
      *                 MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)
      *         END-EVALUATE

      *         IF      J2          >       500
      *                 DISPLAY WK-PGM-NAME "WK-PIN1-CNT2=" WK-PIN1-CNT2
      *                         " WK-TITLE-A-LEN ERROR=" WK-TITLE-A-LEN
      *                         " J2=" J2 " S100-22-KENSAKU2-2"
      *                 STOP    RUN
      *         ELSE
      *    *** キーワード ２０文字までとする
      *                     IF      J2          >=      60
      *                             MOVE    WK-TITLE-A-LEN TO   J
      *                     END-IF
      *                 CONTINUE
      *         END-IF
      *     END-PERFORM

           MOVE    SPACE       TO      WK-KENSAKU2
           MOVE    ZERO        TO      J2

           PERFORM VARYING J FROM 1 BY 1
      *             UNTIL J > WDE03-BUF1-LEN
                   UNTIL J > WK-TITLE-A-LEN
                      OR J2 >= 200

               EVALUATE TRUE
      *    *** SPACE,記号 はセットしない
                   WHEN WK-TITLE-A (J:1) = SPACE
                       OR "!" OR '"' OR "#" OR "$"
                       OR "%" OR "&" OR "'" OR "(" 
                       OR ")" OR "=" OR "~" OR "|" OR "`" OR "{" OR "+"
                       OR "*" OR "}" OR "<" OR ">" OR "?" OR "_"
                       OR "," OR "." OR "/" 
                       OR ";" OR ":" OR "]" 
                       OR "@" OR "[" 
                       OR "-" OR "^" OR "\"
                       CONTINUE

      *    *** ・  はセットしない
                   WHEN WK-TITLE-A (J:3) = X"E383BB"
      *    *** ！  はセットしない
                     OR WK-TITLE-A (J:3) = X"EFBC81"
      *    *** ＆  はセットしない
                     OR WK-TITLE-A (J:3) = X"EFBC86"
      *    *** ’  はセットしない
                     OR WK-TITLE-A (J:3) = X"E28099"
                       ADD     2           TO      J

      *    *** 
                   WHEN OTHER
                       ADD     1           TO      J2
                       MOVE    WK-TITLE-A (J:1) TO   WK-KENSAKU2 (J2:1)

               END-EVALUATE

               IF      J2          >       200
                       DISPLAY WK-PGM-NAME "WK-PIN1-CNT2=" WK-PIN1-CNT2
                               " WK-TITLE-LEN ERROR=" WK-TITLE-LEN
                               " J2=" J2 " S100-20-KENSAKU2"
                       STOP    RUN
               ELSE
                       CONTINUE
               END-IF
           END-PERFORM
           MOVE    J2          TO      WK-KENSAKU2-LEN

           .
       S100-24.

           MOVE    WK-TITLE-LEN TO     L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>" TO     POT1-REC (P:10)
           ADD     10          TO      P

           MOVE    WK-TITLE-A-LEN TO   L
           MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "</a>"      TO      POT1-REC (P:4)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** 18=XVI 国別
           IF     WK-FILE      =       "018"
                   GO  TO  S100-40
           END-IF



      *    *** 下の段

      *    *** ハッシュタグ追加

           MOVE    "<a href='https://www.youtube.com/hashtag/"
                               TO      POT1-REC (1:)
           MOVE    42          TO      P

           MOVE    WK-KENSAKU2-LEN TO  L
           MOVE    WK-KENSAKU2 TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>#" TO    POT1-REC (P:11)
           ADD     11          TO      P

           MOVE    WK-TITLE-A-LEN TO   L
           MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "</a>"      TO      POT1-REC (P:4)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT



      *    *** YOUTUBE MUSIC

      *    *** 01=ポピュラー音楽の音楽家一覧 (日本・グループ)
      *    *** 02=ポピュラー音楽の音楽家一覧 (日本・個人)
      *    *** 03=ポピュラー音楽の音楽家一覧 (日本以外・グループ)
      *    *** 04=ポピュラー音楽の音楽家一覧 (日本以外・個人)
      *    *** 05=韓国のガール・グループ
      *    *** 06=日本の女性アイドルグループ
      *    *** 08=E-girls
      *    *** 10=アイカツ主題歌・挿入歌
      *    *** 11=芸能人・誕生日順　（女性・男性）
      *    *** 12=芸能人・誕生日順　（女性）
      *    *** 13=芸能人 名前順（女性・男性、女性、男性）
      *    *** 14=日本の女優一覧2000年代生まれ 名前順、誕生日順
      *    *** 15=アイドル大図鑑 名前順、グループ順
      *    *** 16=日本の女優一覧1990年代生まれ"
      *    *** 17=日本の女優一覧
      *    *** 20=クラシック作曲家一覧
      *    *** 
      *    *** 35=香港の女性歌手
      *    *** 36=香港の男性歌手
      *    *** 37=中国の女性歌手
      *    *** 38=中国の男性歌手
      *    *** 39=台湾の女性歌手
      *    *** 40=台湾の男性歌手
      *    *** 41=中国大陸女性アーティスト一覧
      *    *** 42=中国大陸男性アーティスト一覧
      *    *** 43=中国大陸グループ性アーティスト一覧
      *    *** 44=香港台湾女性アーティスト一覧
      *    *** 45=香港台湾男性アーティスト一覧
      *    *** 46=香港台湾グループアーティスト一覧
      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト２一覧
      *    *** 49=中国系アーティスト３一覧
           IF      WK-FILE     =       "001" OR "002" OR "003" OR "004"
                                    OR "005" OR "006" OR "008" 
                                    OR "010" OR "011" OR "012"
                                    OR "013" OR "014" OR "015" OR "016"
                                    OR "017" OR "020"
                                    OR "035" OR "036" OR "037" OR "038"
                                    OR "039" OR "040" OR "041" OR "042"
                                    OR "043" OR "044" OR "045" OR "046"
                                    OR "047" OR "048" OR "049"

                   MOVE   "<a href='https://music.youtube.com/search?q="
                                       TO      POT1-REC (1:)
                   MOVE    45          TO      P

                   MOVE    WK-KENSAKU2-LEN TO  L
                   MOVE    WK-KENSAKU2 TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br>YouTube Music</a>"
                                       TO      POT1-REC (P:27)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF
           .



       S100-24-10.
      *    *** 35=香港の女性歌手
      *    *** 36=香港の男性歌手
      *    *** 37=中国の女性歌手
      *    *** 38=中国の男性歌手
      *    *** 39=台湾の女性歌手
      *    *** 40=台湾の男性歌手
      *    *** 41=中国大陸女性アーティスト一覧
      *    *** 42=中国大陸男性アーティスト一覧
      *    *** 43=中国大陸グループアーティスト一覧
      *    *** 44=香港台湾女性アーティスト一覧
      *    *** 45=香港台湾男性アーティスト一覧
      *    *** 46=香港台湾グループアーティスト一覧
      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト３一覧

           IF     WK-FILE      =       "035" OR "036" OR "037" OR "038"
                                    OR "039" OR "040" OR "041" OR "042"
                                    OR "043" OR "044" OR "045" OR "046"
                                    OR "047" OR "048" OR "049"

      *    *** bilibili
                   MOVE
                   "<a href='https://search.bilibili.com/all?keyword="
                                       TO      POT1-REC (1:)
                   MOVE    50          TO      P

                   MOVE    WK-TITLE-LEN  TO    L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     P           TO      P

                   MOVE    "'><br><br>bilibili</a>" 
                                       TO      POT1-REC (P:22)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

      *    *** baidu
                   MOVE
                   "<a href='https://m.baidu.com/from=844b/s?word="
                                       TO      POT1-REC (1:)
                   MOVE    47          TO      P

                   MOVE    WK-TITLE-LEN  TO    L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     L           TO      P

      *    *** 歌曲
                   MOVE    "%E6%AD%8C%E6%9B%B2"
                                       TO      POT1-REC (P:18)
                   ADD     18          TO      P

                   MOVE    "'><br><br>baidu</a>"
                                       TO      POT1-REC (P:19)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   GO  TO  S100-24-20
           END-IF

      *    *** X

           MOVE    "<a href='https://x.com/search?q="
                               TO      POT1-REC (1:)
           MOVE    33          TO      P

           MOVE    WK-TITLE-LEN  TO    L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>X</a>"
                               TO      POT1-REC (P:15)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** instagram

           MOVE
         "<a href='https://www.instagram.com/explore/search/keyword/?q="
                               TO      POT1-REC (1:)
           MOVE    62          TO      P

           MOVE    WK-TITLE-LEN  TO    L
           MOVE    WK-TITLE    TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>instagram</a>"
                               TO      POT1-REC (P:23)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** google
           MOVE    "<a href='https://www.google.co.jp/search?q="
                               TO      POT1-REC (1:)
           MOVE    44          TO      P

           MOVE    WK-TITLE-A-LEN TO   L
           MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>google</a>" 
                               TO      POT1-REC (P:20)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** wiki
           MOVE    "<a href='https://ja.wikipedia.org/wiki/"
                               TO      POT1-REC (1:)
           MOVE    40          TO      P

           MOVE    WK-TITLE-A-LEN TO   L
           MOVE    WK-TITLE-A  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>wiki</a>"
                               TO      POT1-REC (P:18)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S100-24-20.

      *    *** 07=日本の女性アイドル
      *    *** 11=芸能人・誕生日順　（女性・男性）
      *    *** 12=芸能人・誕生日順　（女性）
      *    *** 13=芸能人 名前順（女性・男性、女性、男性）
      *    *** 14=日本の女優一覧2000年代生まれ 名前順、誕生日順
      *    *** 17=日本の女優一覧
      *    *** 27=韓国女優

           IF      WK-FILE     =       "007" OR "011" OR "012" OR "013"
                                    OR "014" OR "017" OR "027"
      *    *** netflix
                   MOVE
                   "<a href='https://www.netflix.com/search?q="
                                       TO      POT1-REC (1:)
                   MOVE    43          TO      P

                   MOVE    WK-TITLE-LEN  TO    L
                   MOVE    WK-TITLE    TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br>netflix</a>"
                                       TO      POT1-REC (P:21)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

           .
       S100-30.

      *     PERFORM VARYING K FROM 1 BY 1
      *             UNTIL K > WK-TITLE-LEN
      *                OR WK-TITLE (K:1) = SPACE
      *             MOVE    K           TO      K2
      *     END-PERFORM
           MOVE     WK-TITLE-LEN TO    K2

      *     SET     TBL01-IDX    TO     1
           SEARCH  ALL TBL01-AREA
      *     SEARCH  TBL01-AREA
               AT END
                   MOVE    "N"         TO      SW-SEARCH

      *         WHEN TBL01-TITLE2 (TBL01-IDX) (1:K2) =  WK-TITLE (1:K2)
      *          AND TBL01-TITLE2-LEN (TBL01-IDX) = K2
               WHEN TBL01-TITLE2 (TBL01-IDX) (1:WK-TITLE2-LEN-MAX)
                 =  WK-TITLE (1:WK-TITLE2-LEN-MAX)
                   MOVE    "Y"         TO      SW-SEARCH
           END-SEARCH

      *     IF      SW-SEARCH   =       "Y"
      *             IF      TBL01-TITLE2-LEN (TBL01-IDX) =  K2
      *                     CONTINUE
      *             ELSE
      *                     MOVE    "N"         TO      SW-SEARCH
      *             END-IF
      *     END-IF

           IF      WK-TITLE-A (1:1) =  SPACE
               AND SW-SEARCH   =       "Y"
                   MOVE    "<br><br><br>" TO   POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

           IF      SW-SEARCH   =       "Y"

               PERFORM VARYING K FROM 1 BY 1
                       UNTIL K > 20
                 IF      TBL01-SITE (TBL01-IDX K) (1:1) NOT = SPACE

                   MOVE    "<a href='" TO      POT1-REC (1:)
                   MOVE    10          TO      P

                   MOVE    SPACE       TO      WK-URL
                                               WK-SITE-NAME
                   MOVE    ZERO        TO      WK-URL-LEN
                                               WK-SITE-NAME-LEN
                   UNSTRING TBL01-SITE (TBL01-IDX K)
                           DELIMITED BY " !" OR "  "
                           INTO
                           WK-URL       COUNT WK-URL-LEN
                           WK-SITE-NAME COUNT WK-SITE-NAME-LEN

                   MOVE    WK-URL-LEN  TO      L
                   MOVE    WK-URL      TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br>"  TO    POT1-REC (P:10)
                   ADD     10          TO      P

                   IF      WK-SITE-NAME = SPACE
                     IF      TBL01-SITE (TBL01-IDX K) (1:14) = 
                           "https://x.com/"
                           MOVE    "X"         TO      POT1-REC (P:1)
                           ADD     1           TO      P
                     ELSE
                       IF      TBL01-SITE (TBL01-IDX K) (1:26) = 
                           "https://www.instagram.com/"
                           MOVE    "instagram" TO      POT1-REC (P:9)
                           ADD     9           TO      P
                       ELSE
                           EVALUATE TRUE
                               WHEN TBL01-SITE (TBL01-IDX K) (1:11) =
                                    "http://www."
                                   COMPUTE L = TBL01-SITE-LEN
                                              (TBL01-IDX K) - 11
                                   MOVE TBL01-SITE (TBL01-IDX K) (12:L)
                                                TO      POT1-REC (P:L)
                                   ADD     L            TO     P
                               WHEN TBL01-SITE (TBL01-IDX K) (1:7) =
                                    "http://"
                                   COMPUTE L = TBL01-SITE-LEN
                                              (TBL01-IDX K) - 7
                                   MOVE TBL01-SITE (TBL01-IDX K) (8:L)
                                               TO      POT1-REC (P:L)
                                   ADD     L            TO     P
                               WHEN TBL01-SITE (TBL01-IDX K) (1:12) =
                                    "https://www."
                                   COMPUTE L = TBL01-SITE-LEN
                                              (TBL01-IDX K) - 12
                                   MOVE TBL01-SITE (TBL01-IDX K) (13:L)
                                               TO      POT1-REC (P:L)
                                   ADD     L            TO     P
                               WHEN TBL01-SITE (TBL01-IDX K) (1:8) =
                                    "https://"
                                   COMPUTE L = TBL01-SITE-LEN
                                              (TBL01-IDX K) - 8
                                   MOVE TBL01-SITE (TBL01-IDX K) (9:L)
                                               TO      POT1-REC (P:L)
                                   ADD     L            TO     P
                               WHEN OTHER
                                   COMPUTE L = TBL01-SITE-LEN
                                              (TBL01-IDX K)
                                   MOVE TBL01-SITE (TBL01-IDX K) (1:L)
                                               TO      POT1-REC (P:L)
                                   ADD     L            TO     P
                           END-EVALUATE        
                       END-IF
                     END-IF
                   ELSE
                     MOVE    WK-SITE-NAME-LEN TO L
                     MOVE    WK-SITE-NAME TO     POT1-REC (P:L)
                     ADD     L           TO      P
                   END-IF

                   MOVE    "</a>"      TO      POT1-REC (P:4)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                 END-IF
               END-PERFORM
           END-IF
           .

       S100-40.

      *    *** 21=XVI , 22=DMM , 25=XVI2, 30=XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"
      *    *** aduxvi.search WK-ITEM = "OF"
                   IF      WK-ITEM3    =       "OF "
                           ADD     1           TO      L2
                       IF      L2           >       9
                           MOVE    "</p></td>" TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                           MOVE    ZERO        TO      L2
                       ELSE
                           CONTINUE
                       END-IF
                   ELSE
                           MOVE    "</p></td>" TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                   END-IF
           ELSE
                   MOVE    "</p></td>" TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

           .
       S100-EX.
           EXIT.

      *    *** #NNNN レコード編集1
       S110-10.

           MOVE    "<h2><br><a name='    '>"
                               TO      POT1-REC (1:)
           MOVE    24          TO      P

           MOVE    PIN1-REC (2:4) TO   POT1-REC (18:4)
                                       WK-PREV-X
                                       WK-NEXT-X
           ADD     -1          TO      WK-PREV
           IF      WK-PREV     =       ZERO
                   MOVE    1           TO      WK-PREV
           END-IF
           ADD     1           TO      WK-NEXT

           COMPUTE L = WK-PIN1-LEN - 9
           MOVE    PIN1-REC (10:) TO   POT1-REC (P:L)
           ADD     L           TO      P

      *     IF      WK-WIDTH    =       "02"
      *             MOVE    
      *    *** CSSで文字大きさコントロールに変更
      *         "</a></h2><table border='1' style='font-size: 30px'><tr>"
      *                     "</a></h2><table border='1'><tr>"
      *                                 TO      POT1-REC
      *     ELSE
      *             MOVE    "</a></h2><table border='1'><tr>"
      *                                 TO      POT1-REC
      *     END-IF

           MOVE    "</a>"      TO      POT1-REC (P:4)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "&nbsp;&nbsp;&nbsp;<a href='#    '>PREV</a>"
                               TO      POT1-REC
           MOVE    WK-PREV-X   TO      POT1-REC (29:4)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "&nbsp;&nbsp;&nbsp;<a href='#    '>NEXT</a>"
                               TO      POT1-REC
           MOVE    WK-NEXT-X   TO      POT1-REC (29:4)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "</h2><table border='1'><tr>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    ZERO        TO      I
           .
       S110-EX.
           EXIT.

      *    *** #NNNN レコード編集2
       S120-10.

      *    *** 21=XVI,22=DMM,25=XVI2,30=XVIS
      *    *** 50=MissAV
           IF      WK-FILE     =       "021" OR "022"
                                    OR "025" OR "030"
                                    OR "050"
                   IF      L2           =       ZERO
                           CONTINUE
                   ELSE
                           MOVE    "</p></td>" TO      POT1-REC
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                           MOVE    ZERO        TO      L2
                   END-IF
           ELSE
                   CONTINUE
           END-IF

           MOVE    "</tr></table><a href='#top'>TOP</a>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** <br> １つだと、自動的に連番が段落に入る 入らない時もある
      *    *** <br> ２つだと、自動的に連番が段落に入らない
           MOVE    "<h2><br><a name='    '>"
                               TO      POT1-REC (1:)
           MOVE    24          TO      P
           MOVE    PIN1-REC (2:4) TO   POT1-REC (18:4)
                                       WK-PREV-X
                                       WK-NEXT-X
           ADD     -1          TO      WK-PREV
           IF      WK-PREV     =       ZERO
                   MOVE    1           TO      WK-PREV
           END-IF
           ADD     1           TO      WK-NEXT

           COMPUTE L = WK-PIN1-LEN - 9
           MOVE    PIN1-REC (10:) TO   POT1-REC (P:L)
           ADD     L           TO      P

      *     IF      WK-WIDTH    =       "02"
      *             MOVE

      *    *** CSSで文字大きさコントロールに変更
      *         "</a></h2><table border='1' style='font-size: 30px'><tr>"
      *                    "</a></h2><table border='1'><tr>"
      *                                 TO      POT1-REC
      *     ELSE
      *             MOVE    "</a></h2><table border='1'><tr>"
      *                                 TO      POT1-REC
      *     END-IF

           MOVE    "</a>"      TO      POT1-REC (P:4)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "&nbsp;&nbsp;&nbsp;<a href='#    '>PREV</a>"
                               TO      POT1-REC
           MOVE    WK-PREV-X   TO      POT1-REC (29:4)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "&nbsp;&nbsp;&nbsp;<a href='#    '>NEXT</a>"
                               TO      POT1-REC
           MOVE    WK-NEXT-X   TO      POT1-REC (29:4)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "</h2><table border='1'><tr>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    ZERO        TO      I

           .
       S120-EX.
           EXIT.

      *    *** #NN レコード編集3
       S130-10.

           IF      PIN1-REC (1:5) =    "#0001"



           EVALUATE TRUE
      *    *** XVI
               WHEN WK-FILE = "021"
      *    *** 世界の女優一覧
                           OR "018"
      *    *** XVI2
                           OR "025"
      *    *** XVIS
                           OR "030"
      *    *** DMM
                           OR "022"
      *    *** DMM 検索 渚みつき
                           OR "029"
      *    *** 34=DMM 動画サムネイル拡大
                           OR "034"
      *    *** 50=MissAV
                           OR "050"
      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                           OR "062"
      *    *** 66 MissAV 女優リスト ランク順
                           OR "066"
      *    *** 65 みんなのAV.com 検索結果 画像拡大
                           OR "065"
                   CONTINUE

               WHEN OTHER
                   MOVE    "<a href='https://x.com/'>"
                                       TO      POT1-REC (1:)
                   MOVE    26          TO      P

      *    *** x.com
                   MOVE    "X"         TO      POT1-REC (P:1)
                   ADD     1           TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='https://www.instagram.com/'>"
                                       TO      POT1-REC (1:)
                   MOVE    38          TO      P

      *    *** Instagram.com
                   MOVE    "Instagram" TO      POT1-REC (P:9)
                   ADD     9           TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='../YouTube" 
                                       TO      POT1-REC (1:)
                   MOVE    20          TO      P

      *    *** 声優
                   MOVE    X"E5A3B0E584AA"
                                       TO      POT1-REC (P:6)
                   ADD     6           TO      P

                   MOVE    "/index.html'>"
                                       TO      POT1-REC (P:13)
                   ADD     13          TO      P
                   MOVE
              "<img src='image/icon136.gif' alt='icon136.gif' width=20>"
                                       TO      POT1-REC (P:56)
                   ADD     56          TO      P

      *    *** 声優
                   MOVE    X"20E5A3B0E584AA"
                                       TO      POT1-REC (P:7)
                   ADD     7           TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-EVALUATE



      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
               IF      WK-FILE     =       "062"
                 IF WK-ACCEPT1 = "S"
                   MOVE    "<a href='" TO      POT1-REC (1:)
                   MOVE    10          TO      P

                   MOVE    "index#issAV.html'>"
                                       TO      POT1-REC (P:18)
                   ADD     18          TO      P

                   MOVE
            "<img src='image70/icon136.gif' alt='icon136.gif' width=20>"
                                       TO      POT1-REC (P:58)
                   ADD     58          TO      P

                 ELSE
                   MOVE    "<a href='" TO      POT1-REC (1:)
                   MOVE    10          TO      P

      *             MOVE    "'C:/Users/koko/OneDrive/"
      *                                 TO      POT1-REC (P:24)
      *             ADD     24          TO      P

      *             MOVE
      *    *** ドキュメント
      *                     "ドキュメント"
      *                                 TO      POT1-REC (P:12)
      *             ADD     12          TO      P

      *             MOVE
      *    *** YouTubeＡＸ
      *             "/HTML/YouTubeＡＸ/"
      *                                 TO      POT1-REC (P:18)
      *             ADD     18          TO      P

                   MOVE    "indexMissAV.html'>"
                                       TO      POT1-REC (P:18)
                   ADD     18          TO      P
                   MOVE    
              "<img src='image/icon136.gif' alt='icon136.gif' width=20>"
                                       TO      POT1-REC (P:56)
                   ADD     56          TO      P
                 END-IF  
      *    *** MissAV
                   MOVE    " MissAV"    TO      POT1-REC (P:6)
                   ADD     6           TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
               END-IF

           END-IF

      *    *** 47=中国系アーティスト一覧
      *    *** 48=中国系アーティスト２一覧
      *    *** 49=中国系アーティスト３一覧

      *    *** mystyle.css でコントロールに変更

      *     IF    ( WK-FILE     =       "047" OR "048" OR "049" )
      *         AND PIN1-REC (1:1) =    "#"
      *    *** 中国大陸
      *             IF  ( PIN1-REC (10:12) =  
      *                   X"E4B8ADE59BBDE5A4A7E999B8" 
      *    *** 香港台湾
      *                OR X"E9A699E6B8AFE58FB0E6B9BE" )
      *                     CONTINUE
      *             ELSE
      *                     ADD     1           TO      N
      *             END-IF

      *             IF      PIN1-REC (1:5) =    "#0001"
      *                     MOVE    "<p class='welcome6L'>"
      *                                         TO      POT1-REC
      *                     WRITE   POT1-REC
      *                     ADD     1           TO      WK-POT1-CNT
      *             ELSE
      *                     CONTINUE
      *             END-IF
      *     END-IF

           MOVE    "<a href='" TO      POT1-REC (1:)
           MOVE    10          TO      P

      *    *** #NNNN
           MOVE    PIN1-REC (1:5) TO   POT1-REC (P:5)
           ADD     5           TO      P


      *    *** タイトルの前にブレイク入れるか指定する

           EVALUATE TRUE

               WHEN SW-IDOLZUKAN = "Y"

               EVALUATE TRUE

      *    *** WK-FILE=20 クラッシク作曲家
                   WHEN  WK-FILE = "020"
      *    *** バロック派
                       IF  PIN1-REC (16:15) =
                           X"E38390E383ADE38383E382AFE6B4BE"
      *    *** 古典派
                        OR PIN1-REC (10:9) =
                           X"E58FA4E585B8E6B4BE"
      *    *** ロマン派音楽
                        OR PIN1-REC (10:18) =
                           X"E383ADE3839EE383B3E6B4BEE99FB3E6A5BD"
      *    *** 有名作曲家
                        OR PIN1-REC (10:15) =
                           X"E69C89E5908DE4BD9CE69BB2E5AEB6"
      *    *** １９，２０世紀音楽家
                        OR PIN1-REC (10:30) =
         X"EFBC91EFBC99EFBC8CEFBC92EFBC90E4B896E7B480E99FB3E6A5BDE5AEB6"
      *    *** ア
                        OR PIN1-REC (10:3) = X"E382A2"
      *    *** ハ
                        OR PIN1-REC (10:3) = X"E3838F"

                           MOVE    "'><br><br>" TO     POT1-REC (P:10)
                           ADD     10          TO      P
                       ELSE
                           MOVE    "'>"        TO      POT1-REC (P:2)
                           ADD     2           TO      P
                       END-IF

      *    *** WK-FILE=25 XVI2
                   WHEN  WK-FILE = "025"
                       IF  PIN1-REC (1:5) =   "#0003" OR "#0011"
                                           OR "#0019"
                           MOVE    "'><br><br>" TO     POT1-REC (P:10)
                           ADD     10          TO      P
                       ELSE
                           MOVE    "'>"        TO      POT1-REC (P:2)
                           ADD     2           TO      P
                       END-IF
      *    *** 47=中国系アーティスト一覧
      *    *** 49=中国系アーティスト３一覧
                   WHEN WK-FILE = "047" OR "049"
      *    *** 中国大陸
                         IF  ( PIN1-REC (10:12) =  
                               X"E4B8ADE59BBDE5A4A7E999B8" 
      *    *** 香港台湾
                            OR X"E9A699E6B8AFE58FB0E6B9BE" )
                               MOVE    "'><br><br><br>" 
                                                   TO    POT1-REC (P:14)
                               ADD     14          TO      P
                         ELSE
                             IF      WK-PIN1-LEN =       10
                                  OR PIN1-REC (13:1) =  SPACE

                               MOVE    "'><br><br>" TO   POT1-REC (P:10)
                               ADD     10          TO      P
                             ELSE
                               MOVE    "'>"        TO     POT1-REC (P:2)
                               ADD     2           TO      P
                             END-IF
                         END-IF

      *    *** 48=中国系アーティスト２一覧
                   WHEN WK-FILE = "048"
      *    *** 中国大陸
                         IF  ( PIN1-REC (10:12) =  
                               X"E4B8ADE59BBDE5A4A7E999B8" 
      *    *** 香港台湾
                            OR X"E9A699E6B8AFE58FB0E6B9BE" )
                               MOVE    "'><br><br><br>" 
                                                   TO    POT1-REC (P:14)
                               ADD     14          TO      P
                         ELSE
                             IF      WK-PIN1-LEN =       10
                                  OR PIN1-REC (13:1) =  SPACE

                               MOVE    "'><br><br>" TO   POT1-REC (P:10)
                               ADD     10          TO      P
                             ELSE
                               MOVE    "'>"        TO     POT1-REC (P:2)
                               ADD     2           TO      P
                             END-IF
                         END-IF

      *    *** 50=MissAV
                   WHEN WK-FILE = "050"

                           IF ( SW-MISSAV2 = "Y"
      *    *** #NNNN.　お
      *    *** あ、い、う、…、を
                           AND  WK-PIN1-LEN = 12 ) OR
      *    *** MissAV　女優名あ、…、ら
                              ( PIN1-REC (10:6) = "MissAV"
                           AND  PIN1-REC (19:9) = X"E5A5B3E584AAE5908D"
                           AND  WK-PIN1-LEN = 30 )

                               MOVE    "'><br><br>" TO   POT1-REC (P:10)
                               ADD     10          TO      P
                           ELSE
                               MOVE    "'>"        TO     POT1-REC (P:2)
                               ADD     2           TO      P
                           END-IF

      *    *** 67=美韓、韓国女優
                   WHEN WK-FILE = "067"
      *    *** ハ
                       IF  PIN1-REC (10:3) = X"E3838F"
      *    *** 順位順
                        OR PIN1-REC (10:9) = X"E9A086E4BD8DE9A086"

                               MOVE    "'><br><br>" TO   POT1-REC (P:10)
                               ADD     10          TO      P
                       ELSE
                               MOVE    "'>"        TO     POT1-REC (P:2)
                               ADD     2           TO      P
                       END-IF

                   WHEN OTHER
                       MOVE    "'>"        TO      POT1-REC (P:2)
                       ADD     2           TO      P
               END-EVALUATE

      *    *** あ、な、Ａ
      *    *** 文字の直前に、">を入れたい、文字を指定
               WHEN  ((PIN1-REC (10:3) = X"E38182" OR X"E381AA"
                      OR X"EFBCA1" )
      *    *** WK-FILE=35-40 香港、中国、台湾 女性歌手、男性歌手
      *    *** 54=動物園動物一覧
      *    *** 55=小動物図鑑
      *    *** 56=ネコ全種一覧
      *    *** 57=イヌ図鑑
                 AND ( WK-FILE NOT = "035" AND "036" AND "037" AND "038"
                       AND "039" AND "040" AND "054" AND "055" AND "056"
                       AND "057" )
                 AND WK-PIN1-LEN =     12)
                 OR SW-WA       =      "Y"

                    MOVE    "'>"        TO      POT1-REC (P:2)
                    ADD     2           TO      P

      *    *** あ、を
      *         WHEN PIN1-REC (10:3) >=  X"E38182" AND <= X"E38292"
      *    *** あ、ん
               WHEN ( PIN1-REC (10:3) >=  X"E38182" AND <= X"E38293" )
                 AND WK-PIN1-LEN = 12

                   MOVE "' style='position:relative; left:0000px;'>"
                                   TO      POT1-REC (P:42)
                   ADD     42      TO      P
                   ADD     16      TO      WK-LEFT-POS
                   MOVE    WK-LEFT-POS TO  POT1-REC (P - 9:4)

      *    *** Ａ、Ｚ
               WHEN ( PIN1-REC (10:3) >=  X"EFBCA1" AND <= X"EFBCBA" )
                 AND WK-PIN1-LEN = 12

                   MOVE "' style='position:relative; left:0000px;'>"
                                   TO      POT1-REC (P:42)
                   ADD     42      TO      P
                   ADD     16      TO      WK-LEFT-POS
                   MOVE    WK-LEFT-POS TO  POT1-REC (P - 9:4)

               WHEN OTHER

                   MOVE    "'>"        TO      POT1-REC (P:2)
                   ADD     2           TO      P
                   
           END-EVALUATE

      *    *** #NNNN ＸＸＸＸＸ => ＸＸＸＸＸ
           IF      PIN1-REC (10:10) =   "#aduxvi-br" OR "#aduDMM-br"
                                     OR "#MissAV-br"
                                     OR "#Minnan-br"
                   CONTINUE
           ELSE
                   COMPUTE L = WK-PIN1-LEN - 9
                   MOVE    PIN1-REC (10:) TO   POT1-REC (P:L)
                   ADD     L           TO      P
           END-IF



      *    *** タイトルの後にブレイク入れるか指定する

      *    *** 日本、一人プロジェクト対応
           EVALUATE TRUE

               WHEN SW-IDOLZUKAN = "Y"

                   EVALUATE TRUE

      *    *** 62=ＭｉｓｓＡＶ 動画サムネイル拡大
                   WHEN WK-FILE = "062"
      *    *** ブレイク用
                           IF    PIN1-REC (10:10) = "#MissAV-br"
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                           ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                           END-IF

      *    *** 66 MissAV 女優リスト ランク順
                   WHEN WK-FILE = "066"

      *    *** ランク  901-
               IF ( PIN1-REC (10:15) = X"E383A9E383B3E382AF20203930312D"
      *    *** ランク 1901-
                 OR PIN1-REC (10:15) = X"E383A9E383B3E382AF20313930312D"
      *    *** ランク 2901-
                 OR PIN1-REC (10:15) = X"E383A9E383B3E382AF20323930312D"
      *    *** ランク 3901-
                 OR PIN1-REC (10:15) = X"E383A9E383B3E382AF20333930312D"
      *    *** ランク 4901-
                 OR PIN1-REC (10:15) = X"E383A9E383B3E382AF20343930312D"
      *    *** ランク 5901-
                 OR PIN1-REC (10:15) = X"E383A9E383B3E382AF20353930312D"
      *    *** ランク 6901-
                 OR PIN1-REC (10:15) = X"E383A9E383B3E382AF20363930312D"
                                                             )
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                          ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                          END-IF

      *    *** 63=昭和アイドル
      *    *** 65 みんなのAV.com 検索結果 画像拡大

                   WHEN WK-FILE = "063" OR "065"
                          IF ( PIN1-REC (10:3) =
      *    *** と
                                                 X"E381A8"
                            OR PIN1-REC (10:10) = "#Minnan-br"
                                                             )
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                          ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                          END-IF

      *    *** 01=ポピュラー音楽の音楽家一覧 (日本・グループ)
      *    *** 02=ポピュラー音楽の音楽家一覧 (日本・個人)
      *    *** 03=ポピュラー音楽の音楽家一覧 (日本以外・グループ)
      *    *** 04=ポピュラー音楽の音楽家一覧 (日本以外・個人)
      *    *** 05=韓国のガール・グループ
      *    *** 06=日本の女性アイドルグループ
      *    *** 07=日本の女性アイドル
      *    *** 16=日本の女優一覧1990年代生まれ
      *    *** 17=日本の女優一覧
      *    *** 27=韓国女優
      *    *** 52=Netflix
                       WHEN WK-FILE = "001" OR "002" OR "003" OR "004"
                                   OR "005" OR "006" OR "007"
                                   OR "016" OR "017"
                                   OR "027" OR "052"
      *    *** #NNNN.　お
                           IF  (( PIN1-REC (10:3) =
      *    *** お
                                                   X"E3818A"
      *    *** こ
                                                OR X"E38193"
      *    *** そ
                                                OR X"E3819D"
      *    *** と
                                                OR X"E381A8"
      *    *** の
                                                OR X"E381AE"
      *    *** ほ
                                                OR X"E381BB"
      *    *** も
                                                OR X"E38282"
      *    *** よ
                                                OR X"E38288"
      *    *** わ
                                                OR X"E3828F"
                                                              )
                                AND WK-PIN1-LEN = 12          )
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                           ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                           END-IF

      *    *** 13=芸能人 名前順（女性・男性、女性、男性）
                       WHEN WK-FILE = "013"
      *    *** #NNNN.　お
                           IF  (( PIN1-REC (10:3) =
      *    *** お
                                                   X"E3818A"
      *    *** ご
                                                OR X"E38194"
      *    *** そ
                                                OR X"E3819D"
      *    *** ど
                                                OR X"E381A9"
      *    *** の
                                                OR X"E381AE"
      *    *** ぼ
                                                OR X"E381BC"
      *    *** も
                                                OR X"E38282"
      *    *** よ
                                                OR X"E38288"
      *    *** わ
                                                OR X"E3828F"
                                                              )
                                AND WK-PIN1-LEN = 12          )
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                           ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                           END-IF

      *    *** 14=日本の女優一覧2000年代生まれ（名前順）
      *    *** 15=アイドル大図鑑 名前順、グループ順
      *    *** 23=お菓子系．ｃｏｍ
      *    *** 26=お菓子系２


      *    *** 26=お菓子系２

                       WHEN WK-FILE = "014" OR "015"
                                   OR "023" OR "026"
      *    *** #NNNN.　お
                           IF  (( PIN1-REC (10:3) =
      *    *** お
                                                   X"E3818A"
      *    *** ご
                                                OR X"E38194"
      *    *** そ
                                                OR X"E3819D"
      *    *** と
                                                OR X"E381A8"
      *    *** の
                                                OR X"E381AE"
      *    *** ほ
                                                OR X"E381BB"
      *    *** も
                                                OR X"E38282"
      *    *** よ
                                                OR X"E38288"
      *    *** わ
                                                OR X"E3828F"
                                                              )
                                AND WK-PIN1-LEN = 12          )
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                           ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                           END-IF

      *    *** 47=中国系アーティスト一覧
      *    *** 49=中国系アーティスト３一覧
                       WHEN WK-FILE = "047" OR "049"
      *    *** 中国大陸
                         
                          IF ( PIN1-REC (10:12) =  
                               X"E4B8ADE59BBDE5A4A7E999B8" 
      *    *** 香港台湾
                            OR X"E9A699E6B8AFE58FB0E6B9BE" )
                               MOVE    "</a><br>" TO   POT1-REC (P:8)
                               ADD     8          TO   P
                          ELSE
      *                       IF  N > 7
      *                               MOVE    "</a><br><br>" TO  POT1-REC
      *                               MOVE    ZERO         TO     N
      *                       ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
      *                       END-IF
                          END-IF

      *    *** 48=中国系アーティスト２一覧
                       WHEN WK-FILE = "048"
      *    *** 中国大陸
                         
                          IF ( PIN1-REC (10:12) =  
                               X"E4B8ADE59BBDE5A4A7E999B8" 
      *    *** 香港台湾
                            OR X"E9A699E6B8AFE58FB0E6B9BE" )
                               MOVE    "</a><br>" TO   POT1-REC (P:8)
                               ADD     8          TO   P
                          ELSE
      *                       IF  N > 7
      *                               MOVE    "</a><br><br>" TO  POT1-REC
      *                               MOVE    ZERO         TO     N
      *                        ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
      *                        END-IF
                          END-IF

      *    *** WK-FILE=25 XVI2
                       WHEN WK-FILE = "025"
                          IF ( PIN1-REC (1:5) = "#0002" )
                                 MOVE    "</a>"    TO     POT1-REC
                          ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                          END-IF

      *    *** WK-FILE=35-40 香港、中国、台湾 女性歌手、男性歌手
                       WHEN WK-FILE = "035" OR "036" OR "037" OR "038"
                                   OR "039" OR "040"
      *    *** と
                           IF  PIN1-REC (10:3) = X"E381A8"
                           AND WK-PIN1-LEN = 12
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                           ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                           END-IF

      *    *** 21=XVI,22=DMM,30=XVIS
                       WHEN WK-FILE = "021" OR "022"
                                   OR "030"
      *    *** #003.　aduxvi-Search-Num-Alpha
                           IF    PIN1-REC (10:23) =
                                 "aduxvi-Search-Num-Alpha"
      *    *** #016.　tag-m
                              OR PIN1-REC (10:5) = "tag-m"
      *    *** #029.　tag-z
                              OR PIN1-REC (10:5) = "tag-z"
      *    *** #032.　aduxvi国別
                              OR PIN1-REC (10:12) = 
                                 X"616475787669E59BBDE588A5"
      *    *** aduxviチャンネル・イメージ <= チャンネルの最後変わったら変更する
                              OR PIN1-REC (10:36) = WK-CHANNEL-IMAGE
      *    *** aduxviプロフィール・アニメ <= プロフィールの最後変わったら変更する
                              OR PIN1-REC (10:36) = WK-PROFILE-ANIME
      *    *** aduDMM-Search-Actress-name
                              OR PIN1-REC (10:36) = 
                                 "aduDMM-Search-Actress-name"
      *    *** aduxvi-Search-Actress-name
                              OR PIN1-REC (10:26) = 
                                 "aduxvi-Search-Actress-name"
      *    *** #NNNN.　お
      *    *** お
                              OR ((PIN1-REC (10:3) = X"E3818A"
      *    *** ご
                                                OR X"E38194"
      *    *** ぞ
                                                OR X"E3819E"
      *    *** ど
                                                OR X"E381A9"
      *    *** の
                                                OR X"E381AE"
      *    *** ぽ
                                                OR X"E381BD"
      *    *** も
                                                OR X"E38282"
      *    *** よ
                                                OR X"E38288"
      *    *** うに”
                                                OR X"E38294"
      *    *** ９
                                                OR X"EFBC99"
      *    *** Ｍ
                                                OR X"EFBCAD"
      *    *** Ｚ
                                                OR X"EFBCBA" ) AND
                                   WK-PIN1-LEN = 12 )
      *    *** aduxvi　女優名あーお
      *    *** あー
                              OR (PIN1-REC (28:6) = X"E38182E383BC"
      *    *** か
                                                OR X"E3818BE383BC"
      *    *** さ
                                                OR X"E38195E383BC"
      *    *** た
                                                OR X"E3819FE383BC"
      *    *** な
                                                OR X"E381AAE383BC"
      *    *** は
                                                OR X"E381AFE383BC"
      *    *** ま
                                                OR X"E381BEE383BC"
      *    *** や
                                                OR X"E38284E383BC"
      *    *** ら
                                                OR X"E38289E383BC" )
      *    *** ブレイク用
                              OR PIN1-REC (10:10) = "#aduxvi-br"
      *    *** ブレイク用
                              OR PIN1-REC (10:10) = "#aduDMM-br"
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                           ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                           END-IF

      *    *** 50=MissAV
                       WHEN WK-FILE = "050"

                           IF    PIN1-REC (10:6) = "MissAV"
      *    *** 検索
      *    *** 漢字スペース入れたので、開始位置変えた
                             AND PIN1-REC (19:6) = X"E6A49CE7B4A2"
                                 MOVE    "Y"     TO    SW-MISSAV2
                           END-IF

      *                           IF    SW-MISSAV2 = "Y"
      *    *** #NNNN.　お
      *    *** お
      *                     AND (( PIN1-REC (10:3) = X"E3818A"
      *    *** こ
      *                                          OR X"E38193"
      *    *** そ
      *                                          OR X"E3819D"
      *    *** と
      *                                          OR X"E381A8"
      *    *** の
      *                                          OR X"E381AE"
      *    *** ほ
      *                                          OR X"E381BB"
      *    *** も
      *                                          OR X"E38282"
      *    *** よ
      *                                          OR X"E38288"
      *    *** わ
      *                                          OR X"E3828F"
      *                                                        )
      *                          AND WK-PIN1-LEN = 12          )
      *    *** aduxvi-Search-Actress-name
      *                        OR PIN1-REC (10:26) = 
                              IF PIN1-REC (10:26) = 
                                 "MissAV-Search-Actress-name"
                              OR ( SW-MISSAV2 = "N"
      *    *** #NNNN.　お
      *    *** お
                               AND ((PIN1-REC (10:3) = X"E3818A"
      *    *** ご
                                                OR X"E38194"
      *    *** ぞ
                                                OR X"E3819E"
      *    *** ど
                                                OR X"E381A9"
      *    *** の
                                                OR X"E381AE"
      *    *** ぽ
                                                OR X"E381BD"
      *    *** も
                                                OR X"E38282"
      *    *** よ
                                                OR X"E38288"
      *    *** うに”
                                                OR X"E38294"
      *    *** ９
                                                OR X"EFBC99"
      *    *** Ｍ
                                                OR X"EFBCAD"
      *    *** Ｚ
                                                OR X"EFBCBA" )
                                AND WK-PIN1-LEN = 12         ))
      *    *** ブレイク用
                              OR PIN1-REC (10:10) = "#MissAV-br"
                                 MOVE    "</a><br><br>" 
                                                 TO      POT1-REC (P:12)
                                 ADD     12      TO      P
                           ELSE
                                 MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                                 TO      POT1-REC (P:22)
                                 ADD     22      TO      P
                           END-IF

                       WHEN OTHER
                           MOVE    "</a>&nbsp;&nbsp;&nbsp;" 
                                             TO      POT1-REC (P:22)
                           ADD     22        TO      P
                   END-EVALUATE

               WHEN WK-PIN1-LEN > 12
                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   ADD     12          TO      P

      *    *** わ、を
               WHEN ( PIN1-REC (10:3) = X"E3828F" OR X"E38292")
                  AND WK-PIN1-LEN =     12
                   IF    SW-WO  =  "Y"
      *    *** を
                     IF PIN1-REC (10:3) = X"E38292"
                       MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                       ADD     12          TO      P
                       MOVE    ZERO        TO      WK-LEFT-POS
                       MOVE    "Y"         TO      SW-WA
                     ELSE
                       MOVE    "</a>"      TO      POT1-REC (P:4)
                       ADD     4           TO      P
                     END-IF
                   ELSE
                       MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                       ADD     12          TO      P
                       MOVE    ZERO        TO      WK-LEFT-POS
                       MOVE    "Y"         TO      SW-WA
                   END-IF

      *    *** と, ど
               WHEN ( PIN1-REC (10:3) = X"E381A8" OR X"E381A9" )
                  AND WK-PIN1-LEN =     12
                   IF    SW-DO  = "Y"
      *    *** ど
                     IF PIN1-REC (10:3) = X"E381A9"
                        MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                        ADD     12          TO      P
                        MOVE    ZERO        TO      WK-LEFT-POS
                     ELSE
                        MOVE    "</a>"      TO      POT1-REC (P:4)
                        ADD     4           TO      P
                     END-IF
                   ELSE
                       MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                       ADD     12          TO      P
                       MOVE    ZERO        TO      WK-LEFT-POS
                   END-IF

      *    *** あ、を
               WHEN ( PIN1-REC (10:3) >=  X"E38182" AND <= X"E38292" )
                  AND WK-PIN1-LEN =     12
                       MOVE    "</a>"      TO      POT1-REC (P:4)
                       ADD     4           TO      P

      *    *** Ｚ
               WHEN PIN1-REC (10:3) =   X"EFBCBA"
                  AND WK-PIN1-LEN =     12
                   MOVE "</a><br><br>" TO  POT1-REC (P:12)
                   ADD     12          TO      P

      *    *** Ａ、Ｚ
               WHEN ( PIN1-REC (10:3) >=  X"EFBCA1" AND <= X"EFBCBA" )
                  AND WK-PIN1-LEN =     12
                       MOVE    "</a>"      TO      POT1-REC (P:4)
                       ADD     4           TO      P
               WHEN OTHER
                        MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                        ADD     12          TO      P
           END-EVALUATE

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S130-EX.
           EXIT.

      *    *** CLOSE
       S900-10.

           CLOSE   PIN1-F
                   PIN2-F
                   PRM1-F
                   POT1-F

           MOVE    "CLOSE "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       POT1-REC

           MOVE    "CLOSE "    TO      WDE08-ID
           CALL    "DECODE08"  USING   WDE08-DECODE08-AREA

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           DISPLAY "WK-TITLE2-LEN-MAX=" WK-TITLE2-LEN-MAX
           DISPLAY "WK-SITE-LEN-MAX   " WK-SITE-LEN-MAX

           DISPLAY WK-PGM-NAME " END"
           MOVE    WK-PRM1-CNT TO      WK-PRM1-CNT-E
           DISPLAY WK-PGM-NAME " PRM1 件数 = " WK-PRM1-CNT-E
                   " (" WK-PRM1-F-NAME ")"
           MOVE    WK-PIN1-CNT2 TO     WK-PIN1-CNT2-E
           DISPLAY WK-PGM-NAME " PIN1 件数 = " WK-PIN1-CNT2-E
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
