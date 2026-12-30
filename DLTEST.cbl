      *    *** Python を実行し、xx.jpgを取得する
      *    *** 
      *    *** cobc -x -o dltest.exe dltest.cob
      *    *** 下記でコンパイルOK
      *    *** cobc -x DLTEST.cbl 
      *    *** dltest.exe

       IDENTIFICATION DIVISION.
       PROGRAM-ID. DLTEST.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
      * 呼び出し用パラメータ ("url,xx.jpg")
       01  WK-CSV          PIC X(512).
      * OSコマンド組み立て用
       01  WK-CMD          PIC X(600).
      * 戻り値受け取り用 (0:正常, 1:エラー)
       01  WK-RET          PIC S9(9) COMP-5.

       PROCEDURE DIVISION.
       MAIN-PROC.
      *    --- 1件目のダウンロード ---
      *     MOVE "https://python.org"
           MOVE "https://fourhoi.com/atid-229/cover-n.jpg,atid-229.jpg"
             TO WK-CSV.
           PERFORM DL-IMAGE.
           IF RETURN-CODE = ZERO
               DISPLAY "1件目 成功"
           ELSE
               DISPLAY "1件目 失敗 CODE=" RETURN-CODE
           END-IF.

      *    --- 2件目のダウンロード ---
      *     MOVE "https://python.org"
           MOVE "https://fourhoi.com/atid-237/cover-n.jpg,atid-237.jpg"
             TO WK-CSV.
           PERFORM DL-IMAGE.
           IF RETURN-CODE = ZERO
               DISPLAY "2件目 成功"
           ELSE
               DISPLAY "2件目 失敗 CODE=" RETURN-CODE
           END-IF.

           STOP RUN.

      *================================================================*
      * 画像ダウンロード共通処理 (WK-CSV に "url,filename" を入れて呼ぶ)
      *================================================================*
       DL-IMAGE.
           MOVE SPACES TO WK-CMD.
           STRING 'python get_img.py "' DELIMITED BY SIZE
                  FUNCTION TRIM(WK-CSV)  DELIMITED BY SIZE
                  '"'                    DELIMITED BY SIZE
                  X"00"                  DELIMITED BY SIZE
                  INTO WK-CMD.

           CALL "SYSTEM" USING WK-CMD RETURNING WK-RET.
           MOVE WK-RET TO RETURN-CODE.
