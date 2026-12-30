      *    *** クラッシク作曲家、あいうえお順追加
      *    *** ファミリーネーム順にする
      *    *** ファーストネーム・（ミドルネーム・）ファミリーネーム
      *    *** 
      *    *** TEST154
      *    ***    ↓
      *    *** TEST53 020
      *    ***    ↓
      *    *** TEST54

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             TEST154.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST53_CLASSICX.PIN1
      *    *** クラッシク作曲家データ
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** TEST53_CLASSIC.PIN1
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03                  PIC  X(1000).

       FD  POT1-F.
       01  POT1-REC.
           03                  PIC  X(1000).

       WORKING-STORAGE         SECTION.

       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "TEST154 ".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE 
               "TEST53_CLASSICX.PIN1".

           03  WK-POT1-F-NAME  PIC  X(032) VALUE
               "TEST53_CLASSIC.PIN1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-KEY1         PIC  X(100) VALUE SPACE.
           03  WK-ITEM1        PIC  X(100) VALUE SPACE.
           03  WK-ITEM2        PIC  X(100) VALUE SPACE.
           03  WK-ITEM3        PIC  X(100) VALUE SPACE.
           03  WK-ITEM4        PIC  X(100) VALUE SPACE.
           03  WK-ITEM5        PIC  X(100) VALUE SPACE.
           03  WK-ITEM6        PIC  X(100) VALUE SPACE.
           03  WK-ITEM21       PIC  X(100) VALUE SPACE.
           03  WK-ITEM22       PIC  X(100) VALUE SPACE.
           03  WK-ITEM23       PIC  X(100) VALUE SPACE.
           03  WK-ITEM24       PIC  X(100) VALUE SPACE.
           03  WK-ITEM25       PIC  X(100) VALUE SPACE.
           03  WK-ITEM26       PIC  X(100) VALUE SPACE.

           03  WK-ITEM1-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM2-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM3-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM4-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM5-LEN    BINARY-LONG SYNC VALUE ZERO.
           03  WK-ITEM6-LEN    BINARY-LONG SYNC VALUE ZERO.

           03  WK-ITEM1-DELI   PIC  X(003) VALUE SPACE.
           03  WK-ITEM2-DELI   PIC  X(003) VALUE SPACE.
           03  WK-ITEM3-DELI   PIC  X(003) VALUE SPACE.
           03  WK-ITEM4-DELI   PIC  X(003) VALUE SPACE.
           03  WK-ITEM5-DELI   PIC  X(003) VALUE SPACE.
           03  WK-ITEM6-DELI   PIC  X(003) VALUE SPACE.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  KEY-AREA.
           03  KEY1-AREA.
             05  KEY1-OLD      PIC  X(003) VALUE LOW-VALUE.
             05  KEY1-NEW      PIC  X(003) VALUE LOW-VALUE.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  I1              BINARY-LONG SYNC VALUE ZERO.
           03  I1-MAX          BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.
           03  L               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-XX           PIC  X(001) VALUE "N".

       01  TBL-AREA1.
           03  TBL01-AREA      OCCURS 1000
                               ASCENDING KEY IS TBL01-KEY1
                               ASCENDING KEY IS TBL01-KEY2
                               INDEXED BY TBL01-IDX.
             05  TBL01-KEY1    PIC  X(100) VALUE HIGH-VALUE.
             05  TBL01-KEY2    PIC  X(100) VALUE HIGH-VALUE.
             05  TBL01-REC     PIC  X(1000) VALUE HIGH-VALUE.

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1 %
           PERFORM S020-10     THRU    S020-EX

      *    *** WRITE POT1 %
           PERFORM S110-10     THRU    S110-EX

           PERFORM VARYING J FROM 1 BY 1
                   UNTIL J > 9

                   EVALUATE TRUE
                       WHEN J = 1
      *    *** ジャパリ全作曲家 出力
                           PERFORM S140-10     THRU    S140-EX
                       WHEN J = 2
      *    *** ジャパリ有名作曲家 出力
                           PERFORM S150-10     THRU    S150-EX
                       WHEN OTHER
      *    *** WRITE POT1 ジャパリ
                           PERFORM S110-10     THRU    S110-EX
                   END-EVALUATE

      *    *** READ PIN1
                   PERFORM S020-10     THRU    S020-EX

                   PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
      *    *** ジャパリ
                            OR ( J > 2
                             AND PIN1-REC (1:12) =
                                 X"E382B8E383A3E38391E383AA" )

                           IF      J           =       1 OR 2
      *    *** ジャパリ
                                   IF      PIN1-REC (1:12) NOT =
                                           X"E382B8E383A3E38391E383AA"
      *    *** TBL01 SET
                                           PERFORM S100-10     THRU
                                                   S100-EX
                                   END-IF
                           ELSE
      *    *** TBL01 SET
                                   PERFORM S100-10     THRU    S100-EX
                           END-IF
      *    *** READ PIN1
                           PERFORM S020-10     THRU    S020-EX
                   END-PERFORM

                   SORT    TBL01-AREA
                           ASCENDING KEY TBL01-KEY1
                           ASCENDING KEY TBL01-KEY2

      *    *** WRITE TBL01
                   PERFORM S120-10     THRU    S120-EX

      *    *** TBL01 クリアー
                   PERFORM S130-10     THRU    S130-EX

                   IF      J           =       1 OR 2

      *    *** CLOSE,OPEN PIN1
                           PERFORM S012-10     THRU    S012-EX

      *    *** READ PIN1 %
                           PERFORM S020-10     THRU    S020-EX

      *    *** READ PIN1 ジャパリ
                           PERFORM S020-10     THRU    S020-EX
                   END-IF
           END-PERFORM

      *    *** CLOSE
           PERFORM S900-10     THRU    S900-EX
           .
       M100-EX.
           STOP    RUN.

      *    *** START DISPLAY,OPEN,READ PRM1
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

      *    *** CLOSE,OPEN POT1
       S012-10.

           CLOSE   PIN1-F
           OPEN    INPUT       PIN1-F
           MOVE    LOW-VALUE   TO      WK-PIN1-EOF
           .
       S012-EX.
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
       S100-10.

           MOVE    SPACE       TO      WK-ITEM1
                                       WK-ITEM2
                                       WK-ITEM3
                                       WK-ITEM4
                                       WK-ITEM5
                                       WK-ITEM6
           MOVE    SPACE       TO      WK-ITEM21
                                       WK-ITEM22
                                       WK-ITEM23
                                       WK-ITEM24
                                       WK-ITEM25
                                       WK-ITEM26
                                       WK-KEY1

           MOVE    SPACE       TO      WK-ITEM1-DELI
                                       WK-ITEM2-DELI
                                       WK-ITEM3-DELI
                                       WK-ITEM4-DELI
                                       WK-ITEM5-DELI
                                       WK-ITEM6-DELI

           MOVE    ZERO        TO      WK-ITEM1-LEN
                                       WK-ITEM2-LEN
                                       WK-ITEM3-LEN
                                       WK-ITEM4-LEN
                                       WK-ITEM5-LEN
                                       WK-ITEM6-LEN

           UNSTRING PIN1-REC
      *    *** TAB
               DELIMITED BY X"09"
               INTO
                   WK-ITEM21
                   WK-ITEM22
                   WK-ITEM23
                   WK-ITEM24
                   WK-ITEM25
                   WK-ITEM26
           END-UNSTRING

           UNSTRING PIN1-REC
      *    *** ・ ,TAB
               DELIMITED BY X"E383BB" OR X"09"
               INTO
                   WK-ITEM1 DELIMITER WK-ITEM1-DELI COUNT WK-ITEM1-LEN
                   WK-ITEM2 DELIMITER WK-ITEM2-DELI COUNT WK-ITEM2-LEN
                   WK-ITEM3 DELIMITER WK-ITEM3-DELI COUNT WK-ITEM3-LEN
                   WK-ITEM4 DELIMITER WK-ITEM4-DELI COUNT WK-ITEM4-LEN
                   WK-ITEM5 DELIMITER WK-ITEM5-DELI COUNT WK-ITEM5-LEN
                   WK-ITEM6 DELIMITER WK-ITEM6-DELI COUNT WK-ITEM6-LEN
           END-UNSTRING

      *    *** X"09"=TAB
           EVALUATE TRUE
               WHEN WK-ITEM1-DELI (1:1) = X"09"
                   MOVE    WK-ITEM1    TO      WK-KEY1
               WHEN WK-ITEM2-DELI (1:1) = X"09"
                   MOVE    WK-ITEM2    TO      WK-KEY1
               WHEN WK-ITEM3-DELI (1:1) = X"09"
                   MOVE    WK-ITEM3    TO      WK-KEY1
               WHEN WK-ITEM4-DELI (1:1) = X"09"
                   MOVE    WK-ITEM4    TO      WK-KEY1
               WHEN WK-ITEM5-DELI (1:1) = X"09"
                   MOVE    WK-ITEM5    TO      WK-KEY1
               WHEN WK-ITEM6-DELI (1:1) = X"09"
                   MOVE    WK-ITEM6    TO      WK-KEY1
               WHEN OTHER
                   MOVE    SPACE       TO      WK-KEY1
           END-EVALUATE

           IF      J           =       2
                   IF      WK-ITEM25 (1:4) =   "<b>"
                           ADD     1           TO      I1
                           IF      I1          >       1000
                                   DISPLAY WK-PGM-NAME " TBL01 OVER I1="
                                           I1
                                   STOP    RUN
                           END-IF
                           MOVE    WK-KEY1     TO      TBL01-KEY1 (I1)
                           MOVE    WK-ITEM1    TO      TBL01-KEY2 (I1)
                           MOVE    PIN1-REC    TO      TBL01-REC  (I1)
                           MOVE    I1          TO      I1-MAX
                  END-IF
           ELSE
                  ADD     1           TO      I1
                  IF      I1          >       1000
                          DISPLAY WK-PGM-NAME " TBL01 OVER I1=" I1
                           STOP    RUN
                   END-IF
                   MOVE    WK-KEY1     TO      TBL01-KEY1 (I1)
                   MOVE    WK-ITEM1    TO      TBL01-KEY2 (I1)
                   MOVE    PIN1-REC    TO      TBL01-REC  (I1)
                   MOVE    I1          TO      I1-MAX
           END-IF
           .
       S100-EX.
           EXIT.

      *    *** WRITE POT1
       S110-10.

           WRITE   POT1-REC    FROM    PIN1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S110-EX.
           EXIT.

      *    *** WRITE TBL01
       S120-10.

           PERFORM VARYING I1 FROM 1  BY 1
                   UNTIL I1 > I1-MAX
                   MOVE    TBL01-KEY1 (I1) TO  KEY1-NEW
                   IF      KEY1-OLD    NOT =   KEY1-NEW
                           MOVE    SPACE       TO      POT1-REC
      *    *** ジャパリ
                           MOVE    X"E382B8E383A3E38391E383AA" TO
                                   POT1-REC (1:12)
                           MOVE    KEY1-NEW    TO      POT1-REC (13:3)
                           WRITE   POT1-REC
                           ADD     1           TO      WK-POT1-CNT
                   END-IF

                   MOVE    TBL01-REC (I1) TO   POT1-REC
                   WRITE   POT1-REC
                   ADD     1           TO      WK-POT1-CNT
                   MOVE    KEY1-NEW    TO      KEY1-OLD
           END-PERFORM

           .
       S120-EX.
           EXIT.

      *    *** TBL01 クリアー
       S130-10.

           MOVE    HIGH-VALUE  TO      KEY1-OLD
                                       KEY1-NEW
           PERFORM VARYING I1 FROM 1  BY 1
                   UNTIL I1 > 1000
                   MOVE    HIGH-VALUE  TO      TBL01-KEY1 (I1)
                                               TBL01-KEY2 (I1)
                                               TBL01-REC  (I1)
           END-PERFORM
           MOVE    ZERO        TO      I1
                                       I1-MAX
           .
       S130-EX.
           EXIT.

      *    *** ジャパリ全作曲家 出力
       S140-10.

      *    *** ジャパリ
           MOVE    X"E382B8E383A3E38391E383AA" TO
                   POT1-REC
      *    *** 全作曲家
           MOVE    X"E585A8E4BD9CE69BB2E5AEB6" TO
                   POT1-REC (13:12)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S140-EX.
           EXIT.

      *    *** ジャパリ有名作曲家 出力
       S150-10.

      *    *** ジャパリ
           MOVE    X"E382B8E383A3E38391E383AA" TO
                   POT1-REC
      *    *** 有名作曲家
           MOVE    X"E69C89E5908DE4BD9CE69BB2E5AEB6" TO
                   POT1-REC (13:15)
           WRITE   POT1-REC
           ADD     1           TO      WK-POT1-CNT
           .
       S150-EX.
           EXIT.

      *    *** CLOSE,END DISPLAY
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
