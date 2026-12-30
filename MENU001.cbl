      *    *** LNK(フォルダー) COBOL から起動
      *    *** 

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             MENU001.

       ENVIRONMENT             DIVISION.

       DATA                    DIVISION.
       WORKING-STORAGE         SECTION.

       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "MENU001 ".

           03  WK-ACCEPT       PIC  X(002) VALUE SPACE.

           03  WK-LNK1.

      *    *** ショートカットを作り参照したいフォルダに作成しておく、
      *    *** ファイル名変更可
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(033) VALUE
                 "/html/YouTubeＡＸ/YouTubeＡＸ.lnk".

           03  WK-LNK2.
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(033) VALUE
                 "/html/YouTubeＡＩ/YouTubeＡＩ.lnk".

           03  WK-LNK3.
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(033) VALUE
                 "/html/YouTubeＡＭ/YouTubeＡＭ.lnk".

           03  WK-LNK4.
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(033) VALUE
                 "/html/YouTubeＡＤ/YouTubeＡＤ.lnk".

           03  WK-LNK5.
             05                PIC  X(014) VALUE 
                 "C:/ADR/ADR.lnk".

           03  WK-LNK6.
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(034) VALUE
                 "/COBOL/html_BACKUP/html_BACKUP.lnk".

           03  WK-LNK7.
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(050) VALUE
                 "/COBOL/TEST103.PIN1_BACKUP/TEST103.PIN1_BACKUP.lnk".

           03  WK-LNK8.
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(032) VALUE
                 "/COBOL/DMM_BACKUP/DMM_BACKUP.lnk".

           03  WK-LNK9.
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(040) VALUE
                 "/COBOL/minnano_BACKUP/minnano_BACKUP.lnk".

           03  WK-LNK10
             05                PIC  X(035) VALUE
                 "C:/Users/koko/OneDrive/ドキュメント"
             05                PIC  X(023) VALUE
                 "/COBOL/image/#image.lnk".

           03  WK-LNK11
             05                PIC  X(027) VALUE
                 "C:/Users/koko/ドキュメントL"
             05                PIC  X(024) VALUE
                 "/COBOL/image/#imageL.lnk".

           03  WK-CHROME1.
             05                PIC X(028) VALUE
              '" ""C:/Users/koko/OneDrive/"'.
             05                PIC X(012) VALUE "ドキュメント".
             05                PIC X(018) VALUE "/HTML/YouTubeＡＸ/".  
             05                PIC X(017) VALUE 'indexMissAV.html"'.

           03  WK-CHROME2.
             05                PIC X(028) VALUE
              '" ""C:/Users/koko/OneDrive/"'.
             05                PIC X(012) VALUE "ドキュメント".
             05                PIC X(018) VALUE "/HTML/YouTubeＡＸ/".  
             05                PIC X(015) VALUE 'indexXVI.html"'.

           03  WK-CHROME3.
             05                PIC X(028) VALUE
              '" ""C:/Users/koko/OneDrive/"'.
             05                PIC X(012) VALUE "ドキュメント".
             05                PIC X(018) VALUE "/HTML/YouTubeＡＸ/".  
             05                PIC X(015) VALUE 'indexDMM.html"'.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-YES          PIC  X(001) VALUE "N".

       PROCEDURE               DIVISION.
       M100-10.

      *    *** START DISPLAY
           PERFORM S010-10     THRU    S010-EX

           MOVE    "N"         TO      SW-YES
           PERFORM UNTIL SW-YES = "Y"
                   DISPLAY " "
                   DISPLAY WK-PGM-NAME " 1:LNK 選択"
                   DISPLAY WK-PGM-NAME " 2:Google Chrome 起動選択"
                   DISPLAY WK-PGM-NAME " 3:終了"
                   ACCEPT WK-ACCEPT

                   EVALUATE TRUE

                       WHEN WK-ACCEPT = "1"
      *    *** LNK 選択
                           PERFORM S100-10     THRU    S100-EX

                       WHEN WK-ACCEPT = "2"
      *    *** Google Chrome 起動選択
                           PERFORM S110-10     THRU    S110-EX

                       WHEN WK-ACCEPT = "3"
                           MOVE    "Y"         TO      SW-YES

                       WHEN OTHER
                           DISPLAY WK-PGM-NAME " 入力ミス 1 OR 2 を入力"
                   END-EVALUATE
           END-PERFORM

      *    *** END DISPLAY
           PERFORM S900-10     THRU    S900-EX
           .
       M100-EX.
           STOP    RUN.

      *    *** START DISPLAY
       S010-10.

           DISPLAY WK-PGM-NAME " START"

           MOVE    WK-PGM-NAME TO      WDT-DATE-TIME-PGM
           MOVE    "S"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA

           .
       S010-EX.
           EXIT.

      *    *** LNK 選択
       S100-10.

           MOVE    "N"         TO      SW-YES
           PERFORM UNTIL SW-YES = "Y"
                   DISPLAY WK-PGM-NAME " 1:YouTubeＡＸ"
                   DISPLAY WK-PGM-NAME " 2:YouTubeＡＩ"
                   DISPLAY WK-PGM-NAME " 3:YouTubeＡＭ"
                   DISPLAY WK-PGM-NAME " 4:YouTubeＡＤ"
                   DISPLAY WK-PGM-NAME " 5:C:ADR"
                   DISPLAY WK-PGM-NAME " 6:html_BACKUP"
                   DISPLAY WK-PGM-NAME " 7:TEST103.PIN1_BACKUP"
                   DISPLAY WK-PGM-NAME " 8:DMM_BACKUP"
                   DISPLAY WK-PGM-NAME " 9:minnano_BACKUP"
                   DISPLAY WK-PGM-NAME 
                   "10:C:/Users/.../OneDrive/ドキュメント/COBOL/image"
                   DISPLAY WK-PGM-NAME 
                   "11:C:/Users/.../ドキュメントL/COBOL/image"
                   ACCEPT WK-ACCEPT

                   EVALUATE TRUE

                       WHEN WK-ACCEPT = "1"
                           CALL    "SYSTEM"    USING   WK-LNK1
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "2"
                           CALL    "SYSTEM"    USING   WK-LNK2
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "3"
                           CALL    "SYSTEM"    USING   WK-LNK3
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "4"
                           CALL    "SYSTEM"    USING   WK-LNK4
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "5"
                           CALL    "SYSTEM"    USING   WK-LNK5
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "6"
                           CALL    "SYSTEM"    USING   WK-LNK6
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "7"
                           CALL    "SYSTEM"    USING   WK-LNK7
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "8"
                           CALL    "SYSTEM"    USING   WK-LNK8
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "9"
                           CALL    "SYSTEM"    USING   WK-LNK8
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "10"
                           CALL    "SYSTEM"    USING   WK-LNK10
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "11"
                           CALL    "SYSTEM"    USING   WK-LNK11
                           MOVE    "Y"         TO      SW-YES

                       WHEN OTHER
                           DISPLAY WK-PGM-NAME " 入力ミス 1,2,3,4,5,6,7"
                                   " いずれかを入力"
                   END-EVALUATE
           END-PERFORM
           .
       S100-EX.
           EXIT.

      *    *** Google Chrome 起動選択
       S110-10.

           MOVE    "N"         TO      SW-YES
           PERFORM UNTIL SW-YES = "Y"
                   DISPLAY WK-PGM-NAME " 1:MissAV"
                   DISPLAY WK-PGM-NAME " 2:XVI"
                   DISPLAY WK-PGM-NAME " 3:DMM"
                   ACCEPT WK-ACCEPT

                   EVALUATE TRUE

                       WHEN WK-ACCEPT = "1"
                           CALL    "SYSTEM"    USING   WK-CHROME1
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "2"
                           CALL    "SYSTEM"    USING   WK-CHROME2
                           MOVE    "Y"         TO      SW-YES

                       WHEN WK-ACCEPT = "3"
                           CALL    "SYSTEM"    USING   WK-CHROME3
                           MOVE    "Y"         TO      SW-YES
                       WHEN OTHER
                           DISPLAY WK-PGM-NAME " 入力ミス 1,2,3,"
                                   " いずれかを入力"
                   END-EVALUATE
           END-PERFORM
           .
       S110-EX.
           EXIT.

      *    *** END DISPLAY
       S900-10.

           DISPLAY WK-PGM-NAME " END"

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
