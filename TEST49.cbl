      *    *** YouTube html 声優 作成

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST49.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** 声優データ　ＵＴＦ８
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** アニメイト声優データ　ＵＴＦ８
       SELECT PIN2-F           ASSIGN   WK-PIN2-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** X,instagram
       SELECT PIN3-F           ASSIGN   WK-PIN3-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** DIR
       SELECT PIN4-F           ASSIGN   WK-PIN4-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** HTMLデータ
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03  FILLER          PIC  X(1000).

       FD  PIN2-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN2-LEN.
       01  PIN2-REC.
           03  FILLER          PIC  X(500).

       FD  PIN3-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN3-LEN.
       01  PIN3-REC.
           03  FILLER          PIC  X(20000).

       FD  PIN4-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN4-LEN.
       01  PIN4-REC.
           03  FILLER          PIC  X(100).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03  FILLER          PIC  X(1000).

       WORKING-STORAGE         SECTION.

       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST49  ".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "TEST49.PIN1".
           03  WK-PIN2-F-NAME  PIC  X(032) VALUE "TEST47.POT1".
           03  WK-PIN3-F-NAME  PIC  X(032) VALUE "TEST49.PIN3".
           03  WK-PIN4-F-NAME  PIC  X(032) VALUE "TEST49.DIR.txt".
      *     03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST49.POT1".
      *     03  WK-POT1-F-NAME  PIC  X(032) VALUE "index.html".
           03  WK-POT1-F-NAME.
             05 PIC X(023) VALUE "C:/Users/koko/OneDrive/".
             05 PIC X(012) VALUE "ドキュメント".
             05 PIC X(013) VALUE "/HTML/YouTube".
             05 PIC X(004) VALUE "声優".
             05 PIC X(011) VALUE "/index.html".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN2-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN3-EOF     PIC  X(001) VALUE LOW-VALUE.
           03  WK-PIN4-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN3-LEN     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN4-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN2-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN3-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN4-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN2-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN3-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-PIN4-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

      *    *** YouTube 声優
           03  WK-TITLE.
             05                PIC  X(008) VALUE "YouTube ".
             05                PIC  X(006) VALUE X"E5A3B0E584AA".

           03  WK-SEIYU1       PIC  X(100) VALUE SPACE.
           03  WK-SEIYU2       PIC  X(100) VALUE SPACE.
           03  WK-SEIYU3       PIC  X(100) VALUE SPACE.
           03  WK-SEIYU3-UTF8  PIC  X(100) VALUE SPACE.
           03  WK-SITE-TBL.
             05  WK-SITE       OCCURS 50
                               PIC  X(500) VALUE SPACE.
             05  WK-SITE-LEN   OCCURS 50
                               BINARY-LONG SYNC VALUE ZERO.
           03  WK-IMGLINK      PIC  X(500) VALUE SPACE.
           03  WK-SITE1        PIC  X(500) VALUE SPACE.
           03  WK-SITE2        PIC  X(500) VALUE SPACE.
           03  WK-KENSAKU      PIC  X(200) VALUE SPACE.
           03  WK-NUM          PIC  9(004) VALUE ZERO.
           03  WK-NO           PIC  9(004) VALUE ZERO.
           03  WK-URL          PIC  X(200) VALUE SPACE.
           03  WK-SITE-NAME    PIC  X(200) VALUE SPACE.
           03  WK-DD-SHO       BINARY-LONG SYNC VALUE ZERO.
           03  WK-DD-AMARI     BINARY-LONG SYNC VALUE ZERO.
           03  WK-SEIYU1-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-SEIYU2-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-IMGLINK-LEN  BINARY-LONG SYNC VALUE ZERO.
           03  WK-SEIYU3-LEN   BINARY-LONG SYNC VALUE ZERO.
           03  WK-SITE1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-SITE2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-KENSAKU-LEN  BINARY-LONG SYNC VALUE ZERO.
           03  WK-URL-LEN      BINARY-LONG SYNC VALUE ZERO.
           03  WK-SITE-NAME-LEN BINARY-LONG SYNC VALUE ZERO.

           03  TBL01-IDX-MAX   BINARY-LONG SYNC VALUE ZERO.
           03  WK-REC          PIC  X(1000) VALUE SPACE.
           03  WK-REC2         PIC  X(1000) VALUE SPACE.

      *     *** "%E7%9F%B3%E5%8E%9F%E5%A4%8F%E7%B9%94".
           03  WK-UTF8-1.
             05  FILLER        PIC  X(003) VALUE SPACE. 
           03  WK-UTF8-2.
             05  FILLER        PIC  X(001) VALUE LOW-VALUE.
           03  WK-BUF1-L       USAGE BINARY-LONG VALUE 3.
           03  WK-BUF2-L       USAGE BINARY-LONG VALUE 1.
           03  WK-PREV-X.
             05  WK-PREV       PIC  9(004) VALUE ZERO.
           03  WK-NEXT-X.
             05  WK-NEXT       PIC  9(004) VALUE ZERO.

           03  WK-CHCP.
               05              PIC  X(010) VALUE 
                   "chcp 65001".

           03  WK-IMAGE.
               05              PIC  X(023) VALUE 
                   "C:/Users/koko/OneDrive/".
               05              PIC  X(035) VALUE 
                   "ドキュメント/html/YouTube声優/image".

           03  WK-COBOL.
               05              PIC  X(023) VALUE 
                   "C:/Users/koko/OneDrive/".
               05              PIC  X(018) VALUE 
                   "ドキュメント/COBOL".

           03  WK-DIR.
               05              PIC  X(026) VALUE 
                   "DIR *.jpg > TEST49.DIR.txt".

           03  WK-COPY.
               05              PIC  X(043) VALUE 
                   "COPY TEST49.DIR.txt C:\Users\koko\OneDrive\".
               05              PIC  X(019) VALUE 
                   "ドキュメント\COBOL\".

      *    *** 変換前 が入っているデータ
      * 01  WDE03-BUF1             PIC  X(001) ANY LENGTH.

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
               07  WDE03-BUF2-L2  PIC  X(001) VALUE SPACE.
               07  WDE03-BUF2-R2  PIC  X(001) VALUE SPACE.

      *    *** HACKADOLL FILE
       01  WDE06-AREA.
           03  WDE06-ID        PIC  X(001)  VALUE SPACE.
           03  WDE06-NUM       PIC  9(004)  VALUE ZERO.
           03  WDE06-FILE      PIC  X(012)  VALUE SPACE.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

           COPY    CPCOBRND    REPLACING ==:##:== BY ==WCR==.

           COPY    CPDECODE05  REPLACING ==:##:== BY ==WDE05==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I1              BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  J2              BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.
           03  L2              BINARY-LONG SYNC VALUE ZERO.
           03  P               BINARY-LONG SYNC VALUE ZERO.
           03  P2              BINARY-LONG SYNC VALUE ZERO.
           03  Z               BINARY-LONG SYNC VALUE ZERO.

       01  TBL-AREA.
           03  TBL01-AREA      OCCURS 3000
                               ASCENDING KEY IS TBL01-SEIYU
                               INDEXED BY TBL01-IDX.
             05  TBL01-SEIYU   PIC  X(100) VALUE HIGH-VALUE.
      *    *** PIN2
             05  TBL01-SITE1   PIC  X(100) VALUE SPACE.
             05  TBL01-SITE2   PIC  X(100) VALUE SPACE.
             05  TBL01-SEIYU-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-SITE1-LEN BINARY-LONG SYNC VALUE ZERO.
             05  TBL01-SITE2-LEN BINARY-LONG SYNC VALUE ZERO.
      *    *** PIN3 X,instagram 他
             05  TBL01-SITE    OCCURS 50
                               PIC  X(500) VALUE SPACE.
             05  TBL01-SITE-LEN OCCURS 50
                               BINARY-LONG SYNC VALUE ZERO.
       01  TBL-AREA2.
           03  TBL02-AREA      OCCURS 3000
                               ASCENDING KEY IS TBL02-SEIYU
                               INDEXED BY TBL02-IDX.
             05  TBL02-SEIYU   PIC  X(100) VALUE HIGH-VALUE.

       01  SW-AREA.
           03  SW-SEARCH       PIC  X(001) VALUE "N".
           03  SW-FIRST        PIC  X(001) VALUE "Y".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** CALL SYSTEM
           PERFORM S012-10     THRU    S012-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

      *    *** WRITE POT1 (HTML 前データ出力)
           PERFORM S050-10     THRU    S050-EX



      *    *** READ PIN2
           PERFORM S030-10     THRU    S030-EX

           PERFORM UNTIL WK-PIN2-EOF = HIGH-VALUE
      *    *** PIN2 TBL SET
                   PERFORM S032-10     THRU    S032-EX
      *    *** READ PIN2
                   PERFORM S030-10     THRU    S030-EX
           END-PERFORM



      *    *** TBL01 SORT
           SORT    TBL01-AREA
                   ASCENDING KEY TBL01-SEIYU

      *    *** SORT 2個あると、（異常終了する）
      *    *** 01 レベルで分ければ問題なさそう



      *    *** READ PIN3
           PERFORM S040-10     THRU    S040-EX

           PERFORM UNTIL WK-PIN3-EOF = HIGH-VALUE
      *    *** PIN3 TBL SET
                   PERFORM S042-10     THRU    S042-EX
      *    *** READ PIN3
                   PERFORM S040-10     THRU    S040-EX
           END-PERFORM

      *    *** データ追加したので、再度ＳＯＲＴする
      *    *** TBL01 SORT
           SORT    TBL01-AREA
                   ASCENDING KEY TBL01-SEIYU



      *    *** READ PIN4
           PERFORM S080-10     THRU    S080-EX

           PERFORM UNTIL WK-PIN4-EOF = HIGH-VALUE
                   IF    PIN4-REC (1:4) IS NUMERIC
      *    *** PIN4 TBL SET
                         PERFORM S082-10     THRU    S082-EX
                   END-IF
      *    *** READ PIN4
                   PERFORM S080-10     THRU    S080-EX
           END-PERFORM

      *    *** TBL02 SORT
           SORT    TBL02-AREA
                   ASCENDING KEY TBL02-SEIYU



      *    *** #NN link 出力
           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
                   EVALUATE PIN1-REC (1:1)
                       WHEN "#"
      *    *** #NN レコード編集3
                           PERFORM S130-10     THRU    S130-EX
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE
      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

      *    *** CLOSE,OPEN PIN1
           PERFORM S060-10     THRU    S060-EX



      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
                   EVALUATE PIN1-REC (1:1)
                       WHEN "#"
                           IF      PIN1-REC (1:5) =    "#0001"
      *    *** #NN レコード編集1
                                   PERFORM S110-10     THRU    S110-EX
                           ELSE
      *    *** #NN レコード編集2
                                   PERFORM S120-10     THRU    S120-EX
                           END-IF
      *    *** 1,1 = SPACE はコメント
                       WHEN " "
                           CONTINUE
                       WHEN OTHER
      *    *** <td> データ出力
                           PERFORM S100-10     THRU    S100-EX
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
                               PIN3-F
                               PIN4-F
                   OUTPUT      POT1-F

           MOVE    "O"         TO      WFD-ID
           MOVE    WK-PGM-NAME TO      WFD-PGM
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           MOVE    "OPEN  "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       PIN2-REC

           MOVE    "O"         TO      WDE06-ID
           CALL    "DECODE06"  USING   WDE06-AREA

           MOVE    "STR"       TO      WCR-ID
           CALL    "COBRND"    USING   WCR-COBRND-AREA

           SET     TBL01-IDX   TO      1
           SET     TBL01-IDX   TO      2

      *****     CALL "COBDUMP" USING  WK-DATA
           .
       S010-EX.
           EXIT.

      *    *** CALL SYSTEM
       S012-10.

      *    CALL   "SYSTEM"     USING   WK-IMAGE

      *    IF      RETURN-CODE NOT =   ZERO
      *            DISPLAY WK-PGM-NAME 
      *          " CALL SYSTEM DHCP RETURN-CODE ERROR=" RETURN-CODE
      *    END-IF

           CALL   "CBL_CHANGE_DIR" USING WK-IMAGE

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                 " CALL CBL_CHANGE_DIR 1 RETURN-CODE ERROR=" RETURN-CODE
           END-IF

           CALL    "SYSTEM"    USING   WK-DIR

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                       " CALL SYSTEM DIR RETURN-CODE ERROR=" RETURN-CODE
           END-IF

           CALL    "SYSTEM"    USING   WK-COPY
           DISPLAY WK-COPY

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                      " CALL SYSTEM COPY RETURN-CODE ERROR=" RETURN-CODE
           END-IF

           CALL   "CBL_CHANGE_DIR" USING WK-COBOL

           IF      RETURN-CODE NOT =   ZERO
                   DISPLAY WK-PGM-NAME 
                 " CALL CBL_CHANGE_DIR 2 RETURN-CODE ERROR=" RETURN-CODE
           END-IF
           .
       S012-EX.
           EXIT.

      *    *** READ PIN1
       S020-10.

           MOVE    SPACE       TO      WK-SEIYU1
                                       WK-IMGLINK
           MOVE    ZERO        TO      WK-SEIYU1-LEN
                                       WK-IMGLINK-LEN

           READ    PIN1-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT  AT  END
                   IF      SW-FIRST    =       "N"
                           ADD     1           TO      WK-PIN1-CNT
                   END-IF

      *    *** 256バイトまでしか入らない
                   UNSTRING PIN1-REC
      *                     DELIMITED BY "," OR SPACE
                           DELIMITED BY ","
                           INTO
                           WK-SEIYU1  COUNT WK-SEIYU1-LEN
                           WK-IMGLINK COUNT WK-IMGLINK-LEN
                   IF      WK-IMGLINK (1:1) =  SPACE
                           MOVE    ZERO        TO      WK-IMGLINK-LEN
                   END-IF
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** READ PIN2
       S030-10.

           MOVE    SPACE       TO      WK-SEIYU2
                                       WK-SITE1
                                       WK-SITE2

           MOVE    ZERO        TO      WK-SEIYU2-LEN
                                       WK-SITE1-LEN
                                       WK-SITE2-LEN

           READ    PIN2-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN2-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN2-CNT

      *    *** 256バイトまでしか入らない
                   UNSTRING PIN2-REC
                           DELIMITED BY ","
                           INTO
                           WK-SEIYU2 COUNT WK-SEIYU2-LEN
                           WK-SITE1  COUNT WK-SITE1-LEN
                           WK-SITE2  COUNT WK-SITE2-LEN
           END-READ
           .
       S030-EX.
           EXIT.

      *    *** PIN2 TBL SET
       S032-10.

           IF      TBL01-IDX   >       3000
                   DISPLAY WK-PGM-NAME
                           " TBL01-TBL OVER 1 TBL01-IDX=" TBL01-IDX
                   STOP    RUN
           END-IF

           MOVE    WK-SEIYU2   TO      TBL01-SEIYU (TBL01-IDX)
           MOVE    WK-SITE1    TO      TBL01-SITE1 (TBL01-IDX)
           MOVE    WK-SITE2    TO      TBL01-SITE2 (TBL01-IDX)
           MOVE    WK-SEIYU2-LEN TO    TBL01-SEIYU-LEN (TBL01-IDX)
           MOVE    WK-SITE1-LEN  TO    TBL01-SITE1-LEN (TBL01-IDX)
           MOVE    WK-SITE2-LEN  TO    TBL01-SITE2-LEN (TBL01-IDX)
           SET     TBL01-IDX-MAX TO    TBL01-IDX

           SET     TBL01-IDX   UP  BY  1
           .
       S032-EX.
           EXIT.

      *    *** READ PIN3
       S040-10.

           MOVE    SPACE       TO      WK-SEIYU2
      *                                 WK-SITE-TBL
           PERFORM VARYING I1 FROM 1 BY 1
                   UNTIL I1 > 50
                   MOVE    SPACE       TO      WK-SITE (I1)
                   MOVE    ZERO        TO      WK-SITE-LEN (I1)
           END-PERFORM

           READ    PIN3-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN3-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN3-CNT

      *    *** 256バイトまでしか入らない
                   UNSTRING PIN3-REC
                           DELIMITED BY ","
                           INTO
                           WK-SEIYU2     COUNT WK-SEIYU2-LEN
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
                           WK-SITE (021) COUNT WK-SITE-LEN (021)
                           WK-SITE (022) COUNT WK-SITE-LEN (022)
                           WK-SITE (023) COUNT WK-SITE-LEN (023)
                           WK-SITE (024) COUNT WK-SITE-LEN (024)
                           WK-SITE (025) COUNT WK-SITE-LEN (025)
                           WK-SITE (026) COUNT WK-SITE-LEN (026)
                           WK-SITE (027) COUNT WK-SITE-LEN (027)
                           WK-SITE (028) COUNT WK-SITE-LEN (028)
                           WK-SITE (029) COUNT WK-SITE-LEN (029)
                           WK-SITE (030) COUNT WK-SITE-LEN (030)
                           WK-SITE (031) COUNT WK-SITE-LEN (031)
                           WK-SITE (032) COUNT WK-SITE-LEN (032)
                           WK-SITE (033) COUNT WK-SITE-LEN (033)
                           WK-SITE (034) COUNT WK-SITE-LEN (034)
                           WK-SITE (035) COUNT WK-SITE-LEN (035)
                           WK-SITE (036) COUNT WK-SITE-LEN (036)
                           WK-SITE (037) COUNT WK-SITE-LEN (037)
                           WK-SITE (038) COUNT WK-SITE-LEN (038)
                           WK-SITE (039) COUNT WK-SITE-LEN (039)
                           WK-SITE (040) COUNT WK-SITE-LEN (040)
                           WK-SITE (041) COUNT WK-SITE-LEN (041)
                           WK-SITE (042) COUNT WK-SITE-LEN (042)
                           WK-SITE (043) COUNT WK-SITE-LEN (043)
                           WK-SITE (044) COUNT WK-SITE-LEN (044)
                           WK-SITE (045) COUNT WK-SITE-LEN (045)
                           WK-SITE (046) COUNT WK-SITE-LEN (046)
                           WK-SITE (047) COUNT WK-SITE-LEN (047)
                           WK-SITE (048) COUNT WK-SITE-LEN (048)
                           WK-SITE (049) COUNT WK-SITE-LEN (049)
                           WK-SITE (050) COUNT WK-SITE-LEN (050)

      *     MOVE    "X"         TO      WFD-ID
      *     MOVE    "PIN3-REC"  TO      WFD-ITEM
      *     CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                 PIN3-REC

      *     MOVE    "X"         TO      WFD-ID
      *     MOVE    "WK-SEIYU2"  TO      WFD-ITEM
      *     CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                 WK-SEIYU2
           END-READ
           .
       S040-EX.
           EXIT.

      *    *** PIN3 TBL SET
       S042-10.

           SEARCH  ALL TBL01-AREA
               AT END
                   MOVE    "N"         TO      SW-SEARCH

               WHEN TBL01-SEIYU (TBL01-IDX) =  WK-SEIYU2
                   MOVE    "Y"         TO      SW-SEARCH
           END-SEARCH

      *     MOVE    "X"         TO      WFD-ID
      *     MOVE    "WK-SEIYU2"  TO      WFD-ITEM
      *     CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                 WK-SEIYU2

           IF      SW-SEARCH   =       "Y"

                   MOVE    WK-SITE (01) TO     TBL01-SITE (TBL01-IDX 1)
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
                   MOVE    WK-SITE (21) TO     TBL01-SITE (TBL01-IDX 21)
                   MOVE    WK-SITE (22) TO     TBL01-SITE (TBL01-IDX 22)
                   MOVE    WK-SITE (23) TO     TBL01-SITE (TBL01-IDX 23)
                   MOVE    WK-SITE (24) TO     TBL01-SITE (TBL01-IDX 24)
                   MOVE    WK-SITE (25) TO     TBL01-SITE (TBL01-IDX 25)
                   MOVE    WK-SITE (26) TO     TBL01-SITE (TBL01-IDX 26)
                   MOVE    WK-SITE (27) TO     TBL01-SITE (TBL01-IDX 27)
                   MOVE    WK-SITE (28) TO     TBL01-SITE (TBL01-IDX 28)
                   MOVE    WK-SITE (29) TO     TBL01-SITE (TBL01-IDX 29)
                   MOVE    WK-SITE (30) TO     TBL01-SITE (TBL01-IDX 30)
                   MOVE    WK-SITE (31) TO     TBL01-SITE (TBL01-IDX 31)
                   MOVE    WK-SITE (32) TO     TBL01-SITE (TBL01-IDX 32)
                   MOVE    WK-SITE (33) TO     TBL01-SITE (TBL01-IDX 33)
                   MOVE    WK-SITE (34) TO     TBL01-SITE (TBL01-IDX 34)
                   MOVE    WK-SITE (35) TO     TBL01-SITE (TBL01-IDX 35)
                   MOVE    WK-SITE (36) TO     TBL01-SITE (TBL01-IDX 36)
                   MOVE    WK-SITE (37) TO     TBL01-SITE (TBL01-IDX 37)
                   MOVE    WK-SITE (38) TO     TBL01-SITE (TBL01-IDX 38)
                   MOVE    WK-SITE (39) TO     TBL01-SITE (TBL01-IDX 39)
                   MOVE    WK-SITE (40) TO     TBL01-SITE (TBL01-IDX 40)
                   MOVE    WK-SITE (41) TO     TBL01-SITE (TBL01-IDX 41)
                   MOVE    WK-SITE (42) TO     TBL01-SITE (TBL01-IDX 42)
                   MOVE    WK-SITE (43) TO     TBL01-SITE (TBL01-IDX 43)
                   MOVE    WK-SITE (44) TO     TBL01-SITE (TBL01-IDX 44)
                   MOVE    WK-SITE (45) TO     TBL01-SITE (TBL01-IDX 45)
                   MOVE    WK-SITE (46) TO     TBL01-SITE (TBL01-IDX 46)
                   MOVE    WK-SITE (47) TO     TBL01-SITE (TBL01-IDX 47)
                   MOVE    WK-SITE (48) TO     TBL01-SITE (TBL01-IDX 48)
                   MOVE    WK-SITE (49) TO     TBL01-SITE (TBL01-IDX 49)
                   MOVE    WK-SITE (50) TO     TBL01-SITE (TBL01-IDX 50)

                   MOVE WK-SITE-LEN (01) TO TBL01-SITE-LEN (TBL01-IDX 1)
                   MOVE WK-SITE-LEN (02) TO TBL01-SITE-LEN (TBL01-IDX 2)
                   MOVE WK-SITE-LEN (03) TO TBL01-SITE-LEN (TBL01-IDX 3)
                   MOVE WK-SITE-LEN (04) TO TBL01-SITE-LEN (TBL01-IDX 4)
                   MOVE WK-SITE-LEN (05) TO TBL01-SITE-LEN (TBL01-IDX 5)
                   MOVE WK-SITE-LEN (06) TO TBL01-SITE-LEN (TBL01-IDX 6)
                   MOVE WK-SITE-LEN (07) TO TBL01-SITE-LEN (TBL01-IDX 7)
                   MOVE WK-SITE-LEN (08) TO TBL01-SITE-LEN (TBL01-IDX 8)
                   MOVE WK-SITE-LEN (09) TO TBL01-SITE-LEN (TBL01-IDX 9)
                  MOVE WK-SITE-LEN (10) TO TBL01-SITE-LEN (TBL01-IDX 10)
                  MOVE WK-SITE-LEN (11) TO TBL01-SITE-LEN (TBL01-IDX 11)
                  MOVE WK-SITE-LEN (12) TO TBL01-SITE-LEN (TBL01-IDX 12)
                  MOVE WK-SITE-LEN (13) TO TBL01-SITE-LEN (TBL01-IDX 13)
                  MOVE WK-SITE-LEN (14) TO TBL01-SITE-LEN (TBL01-IDX 14)
                  MOVE WK-SITE-LEN (15) TO TBL01-SITE-LEN (TBL01-IDX 15)
                  MOVE WK-SITE-LEN (16) TO TBL01-SITE-LEN (TBL01-IDX 16)
                  MOVE WK-SITE-LEN (17) TO TBL01-SITE-LEN (TBL01-IDX 17)
                  MOVE WK-SITE-LEN (18) TO TBL01-SITE-LEN (TBL01-IDX 18)
                  MOVE WK-SITE-LEN (19) TO TBL01-SITE-LEN (TBL01-IDX 19)
                  MOVE WK-SITE-LEN (20) TO TBL01-SITE-LEN (TBL01-IDX 20)
                  MOVE WK-SITE-LEN (21) TO TBL01-SITE-LEN (TBL01-IDX 21)
                  MOVE WK-SITE-LEN (22) TO TBL01-SITE-LEN (TBL01-IDX 22)
                  MOVE WK-SITE-LEN (23) TO TBL01-SITE-LEN (TBL01-IDX 23)
                  MOVE WK-SITE-LEN (24) TO TBL01-SITE-LEN (TBL01-IDX 24)
                  MOVE WK-SITE-LEN (25) TO TBL01-SITE-LEN (TBL01-IDX 25)
                  MOVE WK-SITE-LEN (26) TO TBL01-SITE-LEN (TBL01-IDX 26)
                  MOVE WK-SITE-LEN (27) TO TBL01-SITE-LEN (TBL01-IDX 27)
                  MOVE WK-SITE-LEN (28) TO TBL01-SITE-LEN (TBL01-IDX 28)
                  MOVE WK-SITE-LEN (29) TO TBL01-SITE-LEN (TBL01-IDX 29)
                  MOVE WK-SITE-LEN (30) TO TBL01-SITE-LEN (TBL01-IDX 30)
                  MOVE WK-SITE-LEN (31) TO TBL01-SITE-LEN (TBL01-IDX 31)
                  MOVE WK-SITE-LEN (32) TO TBL01-SITE-LEN (TBL01-IDX 32)
                  MOVE WK-SITE-LEN (33) TO TBL01-SITE-LEN (TBL01-IDX 33)
                  MOVE WK-SITE-LEN (34) TO TBL01-SITE-LEN (TBL01-IDX 34)
                  MOVE WK-SITE-LEN (35) TO TBL01-SITE-LEN (TBL01-IDX 35)
                  MOVE WK-SITE-LEN (36) TO TBL01-SITE-LEN (TBL01-IDX 36)
                  MOVE WK-SITE-LEN (37) TO TBL01-SITE-LEN (TBL01-IDX 37)
                  MOVE WK-SITE-LEN (38) TO TBL01-SITE-LEN (TBL01-IDX 38)
                  MOVE WK-SITE-LEN (39) TO TBL01-SITE-LEN (TBL01-IDX 39)
                  MOVE WK-SITE-LEN (40) TO TBL01-SITE-LEN (TBL01-IDX 40)
                  MOVE WK-SITE-LEN (41) TO TBL01-SITE-LEN (TBL01-IDX 41)
                  MOVE WK-SITE-LEN (42) TO TBL01-SITE-LEN (TBL01-IDX 42)
                  MOVE WK-SITE-LEN (43) TO TBL01-SITE-LEN (TBL01-IDX 43)
                  MOVE WK-SITE-LEN (44) TO TBL01-SITE-LEN (TBL01-IDX 44)
                  MOVE WK-SITE-LEN (45) TO TBL01-SITE-LEN (TBL01-IDX 45)
                  MOVE WK-SITE-LEN (46) TO TBL01-SITE-LEN (TBL01-IDX 46)
                  MOVE WK-SITE-LEN (47) TO TBL01-SITE-LEN (TBL01-IDX 47)
                  MOVE WK-SITE-LEN (48) TO TBL01-SITE-LEN (TBL01-IDX 48)
                  MOVE WK-SITE-LEN (49) TO TBL01-SITE-LEN (TBL01-IDX 49)
                  MOVE WK-SITE-LEN (50) TO TBL01-SITE-LEN (TBL01-IDX 50)
           ELSE
                   SET     TBL01-IDX   TO      TBL01-IDX-MAX
                   SET     TBL01-IDX   UP  BY  1

                   IF      TBL01-IDX   >       3000
                           DISPLAY WK-PGM-NAME
                                   " TBL01-TBL OVER 2 TBL01-IDX="
                                   TBL01-IDX
                           STOP    RUN
                   END-IF

      *    *** PIN2 に声優名無い時自動で追加する
                   MOVE    WK-SEIYU2    TO     TBL01-SEIYU (TBL01-IDX)
                   MOVE    WK-SITE (01) TO     TBL01-SITE (TBL01-IDX 1)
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
                   MOVE    WK-SITE (21) TO     TBL01-SITE (TBL01-IDX 21)
                   MOVE    WK-SITE (22) TO     TBL01-SITE (TBL01-IDX 22)
                   MOVE    WK-SITE (23) TO     TBL01-SITE (TBL01-IDX 23)
                   MOVE    WK-SITE (24) TO     TBL01-SITE (TBL01-IDX 24)
                   MOVE    WK-SITE (25) TO     TBL01-SITE (TBL01-IDX 25)
                   MOVE    WK-SITE (26) TO     TBL01-SITE (TBL01-IDX 26)
                   MOVE    WK-SITE (27) TO     TBL01-SITE (TBL01-IDX 27)
                   MOVE    WK-SITE (28) TO     TBL01-SITE (TBL01-IDX 28)
                   MOVE    WK-SITE (29) TO     TBL01-SITE (TBL01-IDX 29)
                   MOVE    WK-SITE (30) TO     TBL01-SITE (TBL01-IDX 30)
                   MOVE    WK-SITE (31) TO     TBL01-SITE (TBL01-IDX 31)
                   MOVE    WK-SITE (32) TO     TBL01-SITE (TBL01-IDX 32)
                   MOVE    WK-SITE (33) TO     TBL01-SITE (TBL01-IDX 33)
                   MOVE    WK-SITE (34) TO     TBL01-SITE (TBL01-IDX 34)
                   MOVE    WK-SITE (35) TO     TBL01-SITE (TBL01-IDX 35)
                   MOVE    WK-SITE (36) TO     TBL01-SITE (TBL01-IDX 36)
                   MOVE    WK-SITE (37) TO     TBL01-SITE (TBL01-IDX 37)
                   MOVE    WK-SITE (38) TO     TBL01-SITE (TBL01-IDX 38)
                   MOVE    WK-SITE (39) TO     TBL01-SITE (TBL01-IDX 39)
                   MOVE    WK-SITE (40) TO     TBL01-SITE (TBL01-IDX 40)
                   MOVE    WK-SITE (41) TO     TBL01-SITE (TBL01-IDX 41)
                   MOVE    WK-SITE (42) TO     TBL01-SITE (TBL01-IDX 42)
                   MOVE    WK-SITE (43) TO     TBL01-SITE (TBL01-IDX 43)
                   MOVE    WK-SITE (44) TO     TBL01-SITE (TBL01-IDX 44)
                   MOVE    WK-SITE (45) TO     TBL01-SITE (TBL01-IDX 45)
                   MOVE    WK-SITE (46) TO     TBL01-SITE (TBL01-IDX 46)
                   MOVE    WK-SITE (47) TO     TBL01-SITE (TBL01-IDX 47)
                   MOVE    WK-SITE (48) TO     TBL01-SITE (TBL01-IDX 48)
                   MOVE    WK-SITE (49) TO     TBL01-SITE (TBL01-IDX 49)
                   MOVE    WK-SITE (50) TO     TBL01-SITE (TBL01-IDX 50)

                   MOVE WK-SEIYU2-LEN    TO TBL01-SEIYU-LEN (TBL01-IDX)
                   MOVE WK-SITE-LEN (01) TO TBL01-SITE-LEN (TBL01-IDX 1)
                   MOVE WK-SITE-LEN (02) TO TBL01-SITE-LEN (TBL01-IDX 2)
                   MOVE WK-SITE-LEN (03) TO TBL01-SITE-LEN (TBL01-IDX 3)
                   MOVE WK-SITE-LEN (04) TO TBL01-SITE-LEN (TBL01-IDX 4)
                   MOVE WK-SITE-LEN (05) TO TBL01-SITE-LEN (TBL01-IDX 5)
                   MOVE WK-SITE-LEN (06) TO TBL01-SITE-LEN (TBL01-IDX 6)
                   MOVE WK-SITE-LEN (07) TO TBL01-SITE-LEN (TBL01-IDX 7)
                   MOVE WK-SITE-LEN (08) TO TBL01-SITE-LEN (TBL01-IDX 8)
                   MOVE WK-SITE-LEN (09) TO TBL01-SITE-LEN (TBL01-IDX 9)
                  MOVE WK-SITE-LEN (10) TO TBL01-SITE-LEN (TBL01-IDX 10)
                  MOVE WK-SITE-LEN (11) TO TBL01-SITE-LEN (TBL01-IDX 11)
                  MOVE WK-SITE-LEN (12) TO TBL01-SITE-LEN (TBL01-IDX 12)
                  MOVE WK-SITE-LEN (13) TO TBL01-SITE-LEN (TBL01-IDX 13)
                  MOVE WK-SITE-LEN (14) TO TBL01-SITE-LEN (TBL01-IDX 14)
                  MOVE WK-SITE-LEN (15) TO TBL01-SITE-LEN (TBL01-IDX 15)
                  MOVE WK-SITE-LEN (16) TO TBL01-SITE-LEN (TBL01-IDX 16)
                  MOVE WK-SITE-LEN (17) TO TBL01-SITE-LEN (TBL01-IDX 17)
                  MOVE WK-SITE-LEN (18) TO TBL01-SITE-LEN (TBL01-IDX 18)
                  MOVE WK-SITE-LEN (19) TO TBL01-SITE-LEN (TBL01-IDX 19)
                  MOVE WK-SITE-LEN (20) TO TBL01-SITE-LEN (TBL01-IDX 20)
                  MOVE WK-SITE-LEN (21) TO TBL01-SITE-LEN (TBL01-IDX 21)
                  MOVE WK-SITE-LEN (22) TO TBL01-SITE-LEN (TBL01-IDX 22)
                  MOVE WK-SITE-LEN (23) TO TBL01-SITE-LEN (TBL01-IDX 23)
                  MOVE WK-SITE-LEN (24) TO TBL01-SITE-LEN (TBL01-IDX 24)
                  MOVE WK-SITE-LEN (25) TO TBL01-SITE-LEN (TBL01-IDX 25)
                  MOVE WK-SITE-LEN (26) TO TBL01-SITE-LEN (TBL01-IDX 26)
                  MOVE WK-SITE-LEN (27) TO TBL01-SITE-LEN (TBL01-IDX 27)
                  MOVE WK-SITE-LEN (28) TO TBL01-SITE-LEN (TBL01-IDX 28)
                  MOVE WK-SITE-LEN (29) TO TBL01-SITE-LEN (TBL01-IDX 29)
                  MOVE WK-SITE-LEN (30) TO TBL01-SITE-LEN (TBL01-IDX 30)
                  MOVE WK-SITE-LEN (31) TO TBL01-SITE-LEN (TBL01-IDX 31)
                  MOVE WK-SITE-LEN (32) TO TBL01-SITE-LEN (TBL01-IDX 32)
                  MOVE WK-SITE-LEN (33) TO TBL01-SITE-LEN (TBL01-IDX 33)
                  MOVE WK-SITE-LEN (34) TO TBL01-SITE-LEN (TBL01-IDX 34)
                  MOVE WK-SITE-LEN (35) TO TBL01-SITE-LEN (TBL01-IDX 35)
                  MOVE WK-SITE-LEN (36) TO TBL01-SITE-LEN (TBL01-IDX 36)
                  MOVE WK-SITE-LEN (37) TO TBL01-SITE-LEN (TBL01-IDX 37)
                  MOVE WK-SITE-LEN (38) TO TBL01-SITE-LEN (TBL01-IDX 38)
                  MOVE WK-SITE-LEN (39) TO TBL01-SITE-LEN (TBL01-IDX 39)
                  MOVE WK-SITE-LEN (40) TO TBL01-SITE-LEN (TBL01-IDX 40)
                  MOVE WK-SITE-LEN (41) TO TBL01-SITE-LEN (TBL01-IDX 41)
                  MOVE WK-SITE-LEN (42) TO TBL01-SITE-LEN (TBL01-IDX 42)
                  MOVE WK-SITE-LEN (43) TO TBL01-SITE-LEN (TBL01-IDX 43)
                  MOVE WK-SITE-LEN (44) TO TBL01-SITE-LEN (TBL01-IDX 44)
                  MOVE WK-SITE-LEN (45) TO TBL01-SITE-LEN (TBL01-IDX 45)
                  MOVE WK-SITE-LEN (46) TO TBL01-SITE-LEN (TBL01-IDX 46)
                  MOVE WK-SITE-LEN (47) TO TBL01-SITE-LEN (TBL01-IDX 47)
                  MOVE WK-SITE-LEN (48) TO TBL01-SITE-LEN (TBL01-IDX 48)
                  MOVE WK-SITE-LEN (49) TO TBL01-SITE-LEN (TBL01-IDX 49)
                  MOVE WK-SITE-LEN (50) TO TBL01-SITE-LEN (TBL01-IDX 50)

                   SET     TBL01-IDX-MAX TO    TBL01-IDX

           END-IF
           .
       S042-EX.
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

           MOVE    "<title>"   TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    WK-TITLE    TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "</title>"  TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE
           "<link rel='stylesheet' type='text/css' href='mystyle.css'>"
                               TO      POT1-REC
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

           MOVE    WK-TITLE    TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    "</h1>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE
      *     '<img src="C:/Users/koko/OneDrive/Hackadoll/'
           "<img src='Hackadoll/"
                               TO      POT1-REC
           MOVE    21          TO      P

           MOVE    "RND"       TO      WCR-ID
           MOVE    99          TO      WCR-IDX
      *     MOVE    1           TO      WCR-FROM   (1)
      *     MOVE    100         TO      WCR-TO-CNT (1)
      *     MOVE    1           TO      WCR-BETWEEN(1)
           MOVE    "N"         TO      WCR-SIGN   (1)
           MOVE    "N"         TO      WCR-ZERO   (1)
      *     MOVE    1           TO      WCR-FROM2  (1)
      *     MOVE    528         TO      WCR-TO2    (1)

           CALL    "COBRND"    USING   WCR-COBRND-AREA
           IF      WDT-DATE-SM =       ZERO
                   MOVE    1           TO      WK-NUM
           ELSE
                   COMPUTE WK-NUM ROUNDED = WCR-RND (WDT-DATE-SM) * 1143
           END-IF
           DIVIDE  WDT-DATE-DD BY 6 GIVING WK-DD-SHO
                       REMAINDER WK-DD-AMARI
      *    *** WK-NUM に０－６の値を加える
           ADD     WK-DD-AMARI TO      WK-NUM
           IF      WK-NUM      >       1143
                   ADD     -1143        TO      WK-NUM
           END-IF
      *     DISPLAY "WK-NUM=" WK-NUM
      *     DISPLAY "WCR-RND (1)=" WCR-RND (1)
      *     MOVE    WK-NUM      TO      POT1-REC
      *     MOVE    509         TO      POT1-REC

           MOVE    "S"         TO      WDE06-ID
           MOVE    WK-NUM      TO      WDE06-NUM
           CALL    "DECODE06"  USING   WDE06-AREA
           MOVE    WDE06-FILE  TO      POT1-REC (P:12)
           ADD     12          TO      P

           MOVE    "' alt=''"  TO      POT1-REC (P:8)
           ADD     8           TO      P

      *     MOVE    " style='position:relative; left:400px;"
           MOVE    " style='float:right; "
                               TO      POT1-REC (P:21)
           ADD     21          TO      P

           MOVE    " width:400; height:auto; ' ><br>"
                               TO      POT1-REC (P:32)
           ADD     32          TO      P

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
           MOVE    "N"         TO      SW-FIRST
           .
       S060-EX.
           EXIT.

      *    *** WRITE POT1 (HTML 後データ出力)
       S070-10.

           MOVE    "</tr></table><a href='#top'>TOP</a></body></html>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S070-EX.
           EXIT.

      *    *** READ PIN4
       S080-10.

           MOVE    SPACE       TO      WK-SEIYU3

           READ    PIN4-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN4-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN4-CNT

                   UNSTRING PIN4-REC (37:)
                           DELIMITED BY ".jpg" OR ".JPG"
                           INTO
                           WK-SEIYU3 COUNT WK-SEIYU3-LEN
           END-READ
           .
       S080-EX.
           EXIT.

      *    *** PIN4 TBL SET
       S082-10.

           IF      TBL02-IDX   >       3000
                   DISPLAY WK-PGM-NAME
                           " TBL02-TBL OVER TBL02-IDX=" TBL02-IDX
                   STOP    RUN
           END-IF

      *    *** HENKAN=SU SJIS => UTF8
           MOVE    "CHANGE"    TO      WDE05-ID
           MOVE    "AA"        TO      WDE05-MODE
           MOVE    "SU"        TO      WDE05-HENKAN
           MOVE    WK-SEIYU3-LEN TO    WDE05-BUF1-LEN
           MOVE    100         TO      WDE05-BUF2-LEN
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       WK-SEIYU3
                                       WK-SEIYU3-UTF8

           MOVE    WK-SEIYU3-UTF8 TO   TBL02-SEIYU (TBL02-IDX)
           SET     TBL02-IDX   UP  BY  1
           .
       S082-EX.
           EXIT.

      *    *** <td> データ出力
       S100-10.

           ADD     1           TO      I
           IF      I           >       8
                   MOVE    1           TO      I
                   MOVE    "</tr>"     TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   MOVE    "<tr>"      TO      POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

           MOVE    '<td>'      TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           MOVE    "<p class='welcome8'>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** YouTube %23=#
      *    *** # 付きを止める
           MOVE
      *     "<a href='https://www.youtube.com/results?search_query=%23"
           "<a href='https://www.youtube.com/results?search_query="
                               TO      POT1-REC (1:)
           MOVE    55          TO      P

      *     MOVE    WK-PIN1-LEN TO      WDE03-BUF1-LEN
      *     MOVE    WK-SEIYU1-LEN TO    WDE03-BUF1-LEN
           IF      WK-SEIYU1-LEN =     1000
                   DISPLAY WK-PGM-NAME " PIN1-REC カンマ無しエラー"
                           " WK-PIN1-CNT=" WK-PIN1-CNT
                   STOP    RUN
           END-IF
      *     CALL    "DECODE03"  USING   PIN1-REC
      *     CALL    "DECODE03"  USING   WK-SEIYU1
      *                                 WDE03-BUF1-LEN
      *                                 WDE03-BUF2

      *    *** % 付きを止める
      *     MOVE    SPACE       TO      POT1-REC
      *     MOVE    ZERO        TO      J2
           MOVE    WK-SEIYU1   TO      WK-KENSAKU
           MOVE    WK-SEIYU1-LEN TO    WK-KENSAKU-LEN
      *     PERFORM VARYING J FROM 1 BY 1
      **             UNTIL J > WK-PIN1-LEN
      *             UNTIL J > WK-SEIYU1-LEN
      *         IF (PIN1-REC (J:1) >= "A" AND
      *             PIN1-REC (J:1) <= "Z" )  OR
      *            (PIN1-REC (J:1) >= "a" AND
      *             PIN1-REC (J:1) <= "z" )
      *             ADD     1           TO      J2
      *             MOVE    PIN1-REC (J:1) TO   POT1-REC (J2:1)
      *         ELSE
      *             ADD     1           TO      J2
      *             MOVE    "%"         TO      POT1-REC (J2:1)
      *             ADD     1           TO      J2
      *             MOVE    WDE03-BUF2-L (J) TO POT1-REC (J2:1)
      *             ADD     1           TO      J2
      *             MOVE    WDE03-BUF2-R (J) TO POT1-REC (J2:1)
      *         END-IF
      *     END-PERFORM

           MOVE    WK-SEIYU1   TO      POT1-REC (P:WK-SEIYU1-LEN)
           ADD     WK-SEIYU1-LEN TO    P
      *    *** ささきのぞみ
           IF      PIN1-REC (1:18)= 
                   X"E38195E38195E3818DE381AEE3819EE381BF"
      *    *** 伊藤美紀
                OR PIN1-REC (1:12) = X"E4BC8AE897A4E7BE8EE7B480"
      *             MOVE    1           TO      J2
                   COMPUTE P2 = WK-KENSAKU-LEN + 1
      *    *** 　声優
      *             MOVE    "%E3%80%80%E5%A3%B0%E5%84%AA"
      *                                 TO      POT1-REC (J2:27)
                   MOVE    X"E38080E5A3B0E584AA"
                                       TO      POT1-REC (P:9)
                                               WK-KENSAKU (P2:9)
                   ADD     9           TO      P
                                               WK-KENSAKU-LEN
           ELSE
                   CONTINUE
           END-IF

      *     IF      PIN1-REC    =       "Lynn" OR
      *             PIN1-REC    =       "Poppin'Party" OR
      *             PIN1-REC    =       "Pile" OR
      *             PIN1-REC    =       "Afterglow" OR
      *             PIN1-REC    =       "Pastel Palettes" OR
      *             PIN1-REC    =       "Roselia" OR
      *             PIN1-REC    =       "RAISE A SUILEN" OR
      *             PIN1-REC    =       "Molfonica" OR
      *             PIN1-REC    =       "Machico" OR
      *           ( PIN1-REC (1:1) =    "M" AND 
      *             PIN1-REC (5:1) =    "A" AND
      *             PIN1-REC (9:1) =    "O" ) OR
      *             PIN1-REC    =       "Egg"
      *             MOVE    PIN1-REC    TO      POT1-REC
      *             WRITE   POT1-REC
      *             ADD     1           TO      WK-POT1-CNT
      *     ELSE
      *             WRITE   POT1-REC
      *             ADD     1           TO      WK-POT1-CNT
      *     END-IF
      *     MOVE    POT1-REC    TO      WK-KENSAKU

           SEARCH  ALL TBL02-AREA
               AT END
                   MOVE    "N"         TO      SW-SEARCH

               WHEN TBL02-SEIYU (TBL02-IDX) (1:100)
                   = WK-SEIYU1 (1:100)
                   MOVE    "Y"         TO      SW-SEARCH
           END-SEARCH

           IF      SW-SEARCH   =       "N"
                   MOVE    "'><br><br>" TO     POT1-REC (P:10)
                   ADD     10          TO      P
           ELSE
             IF        WK-IMGLINK-LEN =    ZERO

                   MOVE    "'><img src='image/'"
                                       TO      POT1-REC (P:18)
                   ADD     18          TO      P
      *    *** 声優名、ＩＭＧＬＩＮＫ無
      *             MOVE    PIN1-REC    TO      POT1-REC
                   MOVE    WK-SEIYU1-LEN TO    L
                   MOVE    WK-SEIYU1   TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    ".jpg' loading='lazy' alt=''"
                                       TO      POT1-REC (P:26)
                   ADD     26          TO      P

                   MOVE    WK-SEIYU1-LEN TO    L
                   MOVE    WK-SEIYU1   TO      POT1-REC (P:L)
                   ADD     L           TO      P

      *     MOVE    ".jpg' width='85' height='128'>'"
      *     MOVE    ".jpg' width='100%'>"
      *     MOVE    ".jpg' width='125' height='auto'>"
                   MOVE    ".jpg' class='welcome8'><br><br>"
                                       TO      POT1-REC (P:31)
                   ADD     31          TO      P
             ELSE

                   MOVE    "'><img src='" TO   POT1-REC (P:12)
                   ADD     12          TO      P
      *    *** 声優名、ＩＭＧＬＩＮＫ有
                   MOVE    WK-IMGLINK-LEN TO   L
                   MOVE    WK-IMGLINK  TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "' loading='lazy' alt='"
                                       TO      POT1-REC (P:22)
                   ADD     22          TO      P

                   MOVE    WK-SEIYU1-LEN TO    L
                   MOVE    WK-SEIYU1   TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "' class='welcome8'><br><br>"
                                       TO      POT1-REC (P:27)
                   ADD     27          TO      P
             END-IF
           END-IF

           MOVE    WK-SEIYU1-LEN TO    L
           MOVE    WK-SEIYU1   TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "</a><br>"  TO      POT1-REC (P:8)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** ハッシュタグ追加

           MOVE    "<a href='https://www.youtube.com/hashtag/"
                               TO      POT1-REC (1:)
           MOVE    42          TO      P

           MOVE    WK-KENSAKU-LEN TO   L
           MOVE    WK-KENSAKU  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>#" TO    POT1-REC (P:11)
           ADD     11          TO      P

           MOVE    WK-SEIYU1-LEN TO    L
           MOVE    WK-SEIYU1   TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "</a>"      TO      POT1-REC (P:4)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** YOUTUBE MUSIC

           MOVE    "<a href='https://music.youtube.com/search?q="
                               TO      POT1-REC (1:)
           MOVE    45          TO      P

           MOVE    WK-KENSAKU-LEN TO   L
           MOVE    WK-KENSAKU  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>YouTube Music</a>" TO POT1-REC (P:27)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** x

           MOVE    "<a href='https://x.com/search?q="
                               TO      POT1-REC (1:)
           MOVE    33          TO      P

           MOVE    WK-KENSAKU-LEN TO   L
           MOVE    WK-KENSAKU  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>x</a>" TO POT1-REC (P:15)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** instagram

           MOVE
         "<a href='https://www.instagram.com/explore/search/keyword/?q="
                               TO      POT1-REC (1:)
           MOVE    62          TO      P

           MOVE    WK-KENSAKU-LEN TO   L
           MOVE    WK-KENSAKU  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>instagram</a>"
                               TO      POT1-REC (P:23)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** google
           MOVE    "<a href='https://www.google.co.jp/search?q="
                               TO      POT1-REC (1:)
           MOVE    44          TO      P

           MOVE    WK-KENSAKU-LEN TO   L
           MOVE    WK-KENSAKU  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>google</a>"
                               TO      POT1-REC (P:20)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** wiki
           MOVE
                   "<a href='https://ja.wikipedia.org/wiki/"
                               TO      POT1-REC (1:)
           MOVE    40          TO      P

           MOVE    WK-KENSAKU-LEN TO   L
           MOVE    WK-KENSAKU  TO      POT1-REC (P:L)
           ADD     L           TO      P

           MOVE    "'><br><br>wiki</a>"
                               TO      POT1-REC (P:18)

           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           SEARCH  ALL TBL01-AREA
               AT END
                   MOVE    "N"         TO      SW-SEARCH

      *         WHEN TBL01-SEIYU (TBL01-IDX) =  PIN1-REC (1:100)
      *         WHEN TBL01-SEIYU (TBL01-IDX) (1:WK-SEIYU1-LEN)
      *             = WK-SEIYU1 (1:WK-SEIYU1-LEN)
      *    *** 中国　前２桁下と同じなので、別のテーブルサーチしてしまうので
      *    *** １００バイト分で一致するかでチェックする
      *    *** 中国音楽
               WHEN TBL01-SEIYU (TBL01-IDX) (1:100)
                   = WK-SEIYU1 (1:100)
                   MOVE    "Y"         TO      SW-SEARCH
           END-SEARCH

           IF      SW-SEARCH   =       "Y"
               AND TBL01-SITE1 (TBL01-IDX) (1:1) NOT = SPACE

                   MOVE    "<a href='" TO      POT1-REC (1:)
                   MOVE    10          TO      P

                   MOVE    TBL01-SITE1-LEN (TBL01-IDX) TO L
                   MOVE    TBL01-SITE1 (TBL01-IDX)
                                       TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br><br>animate_info</a>"
                                       TO      POT1-REC (P:30)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                   MOVE    "<a href='" TO      POT1-REC (P:)
                   MOVE    10          TO      P

                   MOVE    TBL01-SITE2-LEN (TBL01-IDX) TO L
                   MOVE    TBL01-SITE2 (TBL01-IDX)
                                       TO      POT1-REC (P:L)
                   ADD     L           TO      P

                   MOVE    "'><br><br>animate_Photo</a><br>"
                                       TO      POT1-REC (P:31)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

           IF      SW-SEARCH   =       "Y"
               AND TBL01-SITE1 (TBL01-IDX) (1:1) = SPACE

                   MOVE    '<br><br>'  TO      POT1-REC

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
           END-IF

           IF      SW-SEARCH   =       "Y" 
               PERFORM VARYING K FROM 1 BY 1
                       UNTIL K > 50
                 IF      TBL01-SITE (TBL01-IDX K) (1:1) NOT = SPACE

                   MOVE    '<br><br>'  TO      POT1-REC

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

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

                   MOVE    "'>"        TO      POT1-REC (P:2)
                   ADD     2           TO      P

                   IF      WK-SITE-NAME (1:1) = SPACE
                     IF      TBL01-SITE (TBL01-IDX K) (1:14) =
                           "https://x.com/"
                            MOVE    "x"        TO      POT1-REC (P:1)
                            ADD     1          TO      P
                       IF      TBL01-SITE (TBL01-IDX K) (15:7) = 
                               "hashtag"
                               MOVE "/hashtag" TO      POT1-REC (P:8)
                               ADD  8          TO      P
                       END-IF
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
                   ELSE
                     MOVE    WK-SITE-NAME-LEN TO L
                     MOVE    WK-SITE-NAME TO     POT1-REC (P:L)
                     ADD     L            TO     P
                   END-IF

                   MOVE    "</a>"      TO      POT1-REC (P:4)

                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

                 END-IF
               END-PERFORM
           END-IF

           MOVE    "</p></td>" TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           .
       S100-EX.
           EXIT.

      *    *** #NNNN レコード編集1
       S110-10.

           MOVE    "<h2><br><a name='    '>"
                               TO      POT1-REC (1:)
           MOVE    25          TO      P

           MOVE    PIN1-REC (2:4)
                               TO      POT1-REC (18:4)
                                       WK-PREV-X
                                       WK-NEXT-X
           ADD     -1          TO      WK-PREV
           IF      WK-PREV     =       ZERO
                   MOVE    1           TO      WK-PREV
           END-IF
           ADD     1           TO      WK-NEXT
           MOVE    1           TO      WK-NO
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    PIN1-REC (7:) TO    POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *     MOVE    "</a></h2><table border='1'><tr>"
      *                         TO      POT1-REC

           MOVE    "</a>"      TO      POT1-REC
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

      *    *** #NN レコード編集2
       S120-10.

           MOVE    "</tr></table><a href='#top'>TOP</a>"
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *    *** <br> １つだと、自動的に連番が段落に入る 入らない時もある
      *    *** <br> ２つだと、自動的に連番が段落に入らない
           MOVE    "<h2><br><a name='    '>"
                               TO      POT1-REC
           ADD     1           TO      WK-NO
           MOVE    WK-NO       TO      POT1-REC (18:4)
                                       WK-PREV-X
                                       WK-NEXT-X
           ADD     -1          TO      WK-PREV
           IF      WK-PREV     =       ZERO
                   MOVE    1           TO      WK-PREV
           END-IF
           ADD     1           TO      WK-NEXT
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

           MOVE    PIN1-REC (7:)
                               TO      POT1-REC
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT

      *     MOVE    "</a></h2><table border='1'><tr>"
      *                         TO      POT1-REC

           MOVE    "</a>"      TO      POT1-REC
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

      *    *** #NNNN レコード編集3
       S130-10.

           IF      PIN1-REC (1:5) =    "#0001"
                   MOVE    ZERO        TO      WK-NO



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



                   MOVE    "<a href='https://www.tiktok.com/'>"
                                       TO      POT1-REC (1:)
                   MOVE    35          TO      P

      *    *** TikTok.com
                   MOVE    "TikTok"    TO      POT1-REC (P:6)
                   ADD     6           TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE "<a href='https://www.ganjingworld.com/ja-JP'>"
                                       TO      POT1-REC
                   MOVE    46          TO      P

      *    *** Ganjingworld.com
                   MOVE    "GanJingWorld" TO   POT1-REC (P:12)
                   ADD     12          TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE 
          "<a href='https://www.bilibili.com/?spm_id_from=333.337.0.0'>"
                                       TO      POT1-REC (1:)
                   MOVE    61          TO      P

      *    *** bilibili
                   MOVE    "bilibili"  TO      POT1-REC (P:8)
                   ADD     8           TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='https://baidu.com/'>"
                                       TO      POT1-REC (1:)
                   MOVE    30          TO      P

      *    *** baidu 百科
                   MOVE    X"626169647520E799BEE7A791"
                                       TO      POT1-REC (P:12)
                   ADD     12          TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='https://www.iqiyi.com/'>"
                                       TO      POT1-REC (1:)
                   MOVE    34          TO      P

      *    *** iqiyi ?奇?
                   MOVE    X"697169796920E788B1E5A587E889BA"
                                       TO      POT1-REC (P:15)
                   ADD     15          TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='https://v.qq.com/channel/choice'>"
                                       TO      POT1-REC (1:)
                   MOVE    43          TO      P

      *    *** テンセント
                   MOVE    X"E885BEE8AEAFE8A786E9A291"
                                       TO      POT1-REC (P:12)
                   ADD     12          TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='https://www.youku.com/'>"
                                       TO      POT1-REC
                   MOVE    34          TO      P

      *    *** youku
                   MOVE    "youku"     TO      POT1-REC (P:5)
                   ADD     5           TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='https://w.mgtv.com/'>"
                                       TO      POT1-REC (1:)
                   MOVE    31          TO      P

      *    *** MangoTV 芒果TV
                   MOVE    X"4D616E676F545620E88A92E69E9C5456"
                                       TO      POT1-REC (P:16)
                   ADD     16          TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE "<a href='https://www.animatetimes.com/seiyu/'>"
                                       TO      POT1-REC (1:)
                   MOVE    47          TO      P

      *    *** 声優ニュース
                   MOVE    X"E5A3B0E584AAE3838BE383A5E383BCE382B9"
                                       TO      POT1-REC (P:18)
                   ADD     18          TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='index.html'>"
                                       TO      POT1-REC (1:)
                   MOVE    22          TO      P

                   MOVE
              "<img src='image/icon136.gif' alt='icon136.gif' width=20>"
                                       TO      POT1-REC (P:56)
                   ADD     56          TO      P

      *    *** 声優
                   MOVE    X"E5A3B0E584AA" TO  POT1-REC (P:6)
                   ADD     6           TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='indexanime.html'>"
                                       TO      POT1-REC (1:)
                   MOVE    27          TO      P

                   MOVE
              "<img src='image/icon136.gif' alt='icon136.gif' width=20>"
                                       TO      POT1-REC (P:56)
                   ADD     56          TO      P

      *    *** アニメ年代順
                   MOVE    X"E382A2E3838BE383A1E5B9B4E4BBA3E9A086"
                                       TO      POT1-REC (P:18)
                   ADD     18          TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT



                   MOVE    "<a href='indexanimesort.html'>"
                                       TO      POT1-REC (1:)
                   MOVE    31          TO      P

                   MOVE
              "<img src='image/icon136.gif' alt='icon136.gif' width=20>"
                                       TO      POT1-REC (P:56)
                   ADD     56          TO      P

      *    *** アニメタイトル順
                   MOVE    
                   X"E382A2E3838BE383A1E382BFE382A4E38388E383ABE9A086"
                                       TO      POT1-REC (P:24)
                   ADD     24          TO      P

                   MOVE    "</a><br><br>" TO   POT1-REC (P:12)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT

           END-IF

           MOVE    "<a href='" TO      POT1-REC (1:)
           MOVE    10          TO      P

      *    *** #NNNN
           MOVE    "#"         TO      POT1-REC (P:1)
           ADD     1           TO      P

           ADD     1           TO      WK-NO
           MOVE    WK-NO       TO      POT1-REC (P:4)
           ADD     4           TO      P

      *    *** 女性声優一覧
           IF      PIN1-REC (7:18) =   
                   X"E5A5B3E680A7E5A3B0E584AAE4B880E8A6A7"
               IF  PIN1-REC (25:3)
      *    *** あ
                                                 = X"E38182"
      *    *** か
                                                OR X"E3818B"
      *    *** さ
                                                OR X"E38195"
      *    *** た
                                                OR X"E3819F"
      *    *** な
                                                OR X"E381AA"
      *    *** は
                                                OR X"E381AF"
      *    *** ま
                                                OR X"E381BE"
      *    *** や
                                                OR X"E38284"
      *    *** ら
                                                OR X"E38289"
      *    *** わ
                                                OR X"E3828F"
                   MOVE    "'><br><br>" TO     POT1-REC (P:10)
                   ADD     10          TO      P

      *    *** #NNNN ＸＸＸＸＸ => ＸＸＸＸＸ
                   COMPUTE L = WK-PIN1-LEN - 6
                   MOVE    PIN1-REC (7:L) TO   POT1-REC (P:L)
                   ADD     L           TO      P
               ELSE
                   MOVE    "'>&nbsp;&nbsp;&nbsp;" 
                                       TO      POT1-REC (P:20)
                   ADD     20          TO      P

      *    *** #NNNN ＸＸＸＸＸ => ＸＸＸＸＸ
                   COMPUTE L = WK-PIN1-LEN - 24
                   MOVE    PIN1-REC (25:) TO   POT1-REC (P:L)
                   ADD     L           TO      P
               END-IF
           ELSE
                   MOVE    "'><br><br>" TO     POT1-REC (P:10)
                   ADD     10          TO      P

                   COMPUTE L = WK-PIN1-LEN - 6
      *    *** #NNNN ＸＸＸＸＸ => ＸＸＸＸＸ
                   MOVE    PIN1-REC (7:L) TO   POT1-REC (P:L)
                   ADD     L           TO      P
           END-IF

           MOVE    "</a>"      TO      POT1-REC (P:4)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S130-EX.
           EXIT.
           .

      *    *** 現在未使用
      *    *** index%XX 16進=> UTF8 漢字にする
       S140-10.

           MOVE    ZERO        TO      L2
           MOVE    SPACE       TO      WK-REC2
      *    *** index%E7%9F%B3%E5%8E%9F%E5%A4%8F%E7%B9%94youtube.html =>
      *    *** index石原夏織youtube.html
      *    *** 123,1 はindexの次のバイト
           PERFORM VARYING L FROM 123 BY 1
                   UNTIL WK-REC (L:1) = SPACE
                   IF      WK-REC (L:1) =     "%"
                       MOVE    WK-REC (L:3) TO     WK-UTF8-1
      *    *** %E7%9F%B3 => 石
                       CALL    "DECODE02"  USING   WK-UTF8-1
                                                   WK-BUF1-L
                                                   WK-UTF8-2
                                                   WK-BUF2-L
                       ADD     1           TO      L2
                       MOVE    WK-UTF8-2   TO      WK-REC2 (L2:1)
                       ADD     2           TO      L
                   ELSE
                       ADD     1           TO      L2
                       MOVE    WK-REC (L:1) TO     WK-REC2 (L2:1)
                   END-IF
           END-PERFORM
           .
       S140-EX.
           EXIT.

      *    *** CLOSE
       S900-10.

           CLOSE   PIN1-F
                   PIN2-F
                   PIN3-F
                   PIN4-F
                   POT1-F

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           MOVE    "CLOSE "    TO      WDE05-ID
           CALL    "DECODE05"  USING   WDE05-DECODE05-AREA
                                       PIN1-REC
                                       PIN2-REC

           MOVE    "C"         TO      WDE06-ID
           CALL    "DECODE06"  USING   WDE06-AREA

           MOVE    "END"       TO      WCR-ID
           CALL    "COBRND"    USING   WCR-COBRND-AREA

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
           MOVE    WK-PIN4-CNT TO      WK-PIN4-CNT-E
           DISPLAY WK-PGM-NAME " PIN4 件数 = " WK-PIN4-CNT-E
                   " (" WK-PIN4-F-NAME ")"
           MOVE    WK-POT1-CNT TO      WK-POT1-CNT-E
           DISPLAY WK-PGM-NAME " POT1 件数 = " WK-POT1-CNT-E
                   " (" WK-POT1-F-NAME ")"

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
