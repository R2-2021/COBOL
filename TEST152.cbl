      *    *** DIR からファイル読み込み特定文字列 使用プログラムチェック
      *    *** 
      *    *** C.FILEITEM.T005.bat 
      *    *** REM サブルーチン一覧
      *    *** 
      *    *** C.FILEITEM.T006.bat 
      *    *** REM コピー句一覧

      *    *** 入力はDIR *.CBL 内容をPIN1にコピーしておく
      *    *** 
       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST152.

       ENVIRONMENT             DIVISION.
      * Configuration section.
      * repository.
      *     function all intrinsic.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           LABEL RECORDS ARE STANDARD
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(036).
           03  PIN1-F-NAME     PIC  X(200).
           03                  PIC  X(1000).

       FD  POT1-F
           LABEL RECORDS ARE STANDARD.
       01  POT1-REC.
           03  POT1-PGID       PIC  X(010) VALUE SPACE.
           03  POT1-DATA.
             05  POT1-DT01     PIC  X(020) VALUE SPACE.
             05  POT1-DT02     PIC  X(020) VALUE SPACE.
             05  POT1-DT03     PIC  X(020) VALUE SPACE.
             05  POT1-DT04     PIC  X(020) VALUE SPACE.
             05  POT1-DT05     PIC  X(020) VALUE SPACE.
             05  POT1-LINENO   PIC  9(006) VALUE ZERO.
             05  POT1-F-NAME   PIC  X(032) VALUE SPACE.

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST152".

           03  WK-PIN1-F-NAME  PIC  X(200) VALUE "TEST152.PIN1".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST152.POT1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-CALL-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-COPY-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-PGID-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-OTHER-CNT    BINARY-LONG SYNC VALUE ZERO.
           03  WK-SEARCH-CNT   BINARY-LONG SYNC VALUE ZERO.
           03  WK-BR-CNT       BINARY-LONG SYNC VALUE ZERO.

           03  WK-UNST-PTR     BINARY-LONG SYNC VALUE ZERO.
           03  WK-STO-PTR      BINARY-LONG SYNC VALUE ZERO.
           03  WK-LINENO       BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM1        PIC  X(032) VALUE SPACE.
           03  WK-F-NAME       PIC  X(032) VALUE SPACE.
           03  WK-DELI1        PIC  X(001) VALUE SPACE.
           03  WK-DELI2        PIC  X(001) VALUE SPACE.
           03  WK-DELI3        PIC  X(001) VALUE SPACE.
           03  WK-DELI4        PIC  X(001) VALUE SPACE.
           03  WK-DELI5        PIC  X(001) VALUE SPACE.

           03  WK-PIN1DT.
             05  WK-PIN1-DT01  PIC  X(020) VALUE SPACE.
             05  WK-PIN1-DT02  PIC  X(020) VALUE SPACE.
             05  WK-PIN1-DT03  PIC  X(020) VALUE SPACE.
             05  WK-PIN1-DT04  PIC  X(020) VALUE SPACE.
             05  WK-PIN1-DT05  PIC  X(020) VALUE SPACE.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I-MAX           BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L1              BINARY-LONG SYNC VALUE ZERO.
           03  L2              BINARY-LONG SYNC VALUE ZERO.
           03  L3              BINARY-LONG SYNC VALUE ZERO.
           03  L4              BINARY-LONG SYNC VALUE ZERO.
           03  L5              BINARY-LONG SYNC VALUE ZERO.

      *    *** F-NAME にはXXXX.CBLる
       01  TBL-AREA.
           03  TBL01-F-NAME    OCCURS 1000
                               PIC  X(200) VALUE SPACE.

       01  SAVE-AREA.
           03  SV-PIN1-REC     PIC  X(10000) VALUE SPACE.

       01  SW-AREA.
           03  SW-SET          PIC  X(001) VALUE "0".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN POT1
           PERFORM S010-10     THRU    S010-EX

      *    *** OPEN PIN1
           PERFORM S011-10     THRU    S011-EX

      *    *** READ PIN1
           PERFORM S020-10     THRU    S020-EX

           PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

      *    *** TBL SET
                   PERFORM S022-10     THRU    S022-EX

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX
           END-PERFORM

      *    *** CLOSE PIN1
           PERFORM S012-10     THRU    S012-EX

      *    *** PIN1を流用する、XXX.CBL 各ファイル入力に使う
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL   I > I-MAX

      *             MOVE    "..\HTML\YOUTUBE声優\" 
      *                                 TO      WK-PIN1-F-NAME

      *    *** OPEN PIN1
      *             MOVE    TBL01-F-NAME (I) TO WK-PIN1-F-NAME (21:)
                   MOVE    TBL01-F-NAME (I) TO WK-PIN1-F-NAME (1:)
                   PERFORM S011-10     THRU    S011-EX

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX

                   PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE

      *    *** FIND CHECK WRITE POT1
                           PERFORM S100-10     THRU    S100-EX

      *    *** READ PIN1
                           PERFORM S020-10     THRU    S020-EX
                   END-PERFORM

      *    *** CLOSE PIN1
                   PERFORM S012-10     THRU    S012-EX
           END-PERFORM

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

           OPEN    OUTPUT      POT1-F

           MOVE    "O"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC
           .
       S010-EX.
           EXIT.

      *    *** OPEN PIN1
       S011-10.

           MOVE    SPACE       TO      WK-F-NAME
      *     UNSTRING WK-PIN1-F-NAME (21:)
      *              DELIMITED BY 'index' OR "youtube"
      *              INTO
      *              WK-ITEM1
      *              WK-F-NAME
           MOVE    WK-PIN1-F-NAME TO   WK-F-NAME

           OPEN    INPUT       PIN1-F
           MOVE    LOW-VALUE   TO      WK-PIN1-EOF
           MOVE    ZERO        TO      WK-LINENO
           .
       S011-EX.
           EXIT.

      *    *** CLOSE PIN1
       S012-10.

           CLOSE   PIN1-F
           .
       S012-EX.
           EXIT.

      *    *** READ PIN1
       S020-10.

           READ    PIN1-F
               AT  END
                   MOVE    HIGH-VALUE  TO      WK-PIN1-EOF
               NOT  AT  END
                   ADD     1           TO      WK-PIN1-CNT
                                               WK-LINENO
           END-READ
           .
       S020-EX.
           EXIT.

      *    *** TBL SET
       S022-10.

           ADD     1           TO      I
           IF      I           >       1000
                   DISPLAY WK-PGM-NAME " TBL OVER MAX=1000 I=" I
                   STOP    RUN
           END-IF

           MOVE    PIN1-F-NAME TO      TBL01-F-NAME (I)
           MOVE    I           TO      I-MAX
           .
       S022-EX.
           EXIT.

      *    *** FIND CHECK WRITE POT1
       S100-10.

           MOVE    ZERO        TO      WK-CALL-CNT
                                       WK-COPY-CNT
                                       WK-PGID-CNT
                                       WK-OTHER-CNT
                                       WK-SEARCH-CNT
                                       WK-BR-CNT
                                       L1 L2 L3 L4 L5

      *    *** 左寄せ
      *     CALL    "C$JUSTIFY" USING   PIN1-REC "L"
      *    *** 大文字変換
      *     CALL    "C$TOUPPER" USING   PIN1-REC , BY VALUE WK-PIN1-LEN

      *     IF      PIN1-REC (1:26) NOT = ' class="welcome6"><br><br>'
                   INSPECT PIN1-REC TALLYING
      *            WK-BR-CNT FOR ALL "<br>"
                  WK-BR-CNT FOR ALL "TEST103.PRM1"
      *             WK-BR-CNT FOR ALL "|"
      *     END-IF

      *     IF      WK-BR-CNT   >       ZERO
      *     IF      WK-BR-CNT   >       10

           IF      WK-BR-CNT   >       ZERO
      *         AND WK-PIN1-LEN <       10
                   MOVE    WK-F-NAME   TO      POT1-REC
      *             MOVE    SV-PIN1-REC TO      POT1-REC (33:)
                   MOVE    PIN1-REC    TO      POT1-REC (33:)
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
      *             DISPLAY "WRITE ? " WK-BR-CNT
           END-IF
           MOVE    PIN1-REC    TO      SV-PIN1-REC

      *     IF WK-PIN1-CNT > 80 AND < 90
      *       DISPLAY WK-PIN1-CNT " WK-BR-CNT=" WK-BR-CNT
      *     END-IF
           .
       S100-EX.
           EXIT.

      *    *** CLOSE POT1
       S900-10.

           CLOSE   POT1-F

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           DISPLAY WK-PGM-NAME " END"

      *    *** PIN1-F-NAME LAST FILE NAME
           DISPLAY WK-PGM-NAME " PIN1 件数 = " WK-PIN1-CNT
                   " (" WK-PIN1-F-NAME ")"
           DISPLAY WK-PGM-NAME " POT1 件数 = " WK-POT1-CNT
                   " (" WK-POT1-F-NAME ")"

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
