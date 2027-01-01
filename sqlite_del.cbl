       *>    *** cobc -x sqlite_del

       IDENTIFICATION DIVISION.
       PROGRAM-ID. sqlite_del.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  DB-NAME             PIC X(20) VALUE "sample.db".
       01  DB-NAME-NULL        PIC X(21).
       01  REMOVE-STATUS       PIC S9(9) COMP-5.

       PROCEDURE DIVISION.
       M100-10.
       *> データベースを完全にクローズした状態で実行してください
      *     PERFORM FILE-DELETE
           PERFORM FILE-DELETE2
           .
       M100-EX.
           STOP    RUN.

       FILE-DELETE.
           *> 1. ファイル名にスペースが混ざらないよう、末尾にヌル文字を付加します
           INITIALIZE DB-NAME-NULL
           STRING DB-NAME DELIMITED BY " "
                  X"00"   DELIMITED BY SIZE
                  INTO DB-NAME-NULL

           *> 2. C言語標準の "remove" 関数を呼び出して物理ファイルを削除します
           CALL "remove" USING BY REFERENCE DB-NAME-NULL
                        RETURNING REMOVE-STATUS
           END-CALL

           *> 3. 戻り値が 0 であれば削除成功、0以外は失敗（ファイルが存在しない等）です
           IF REMOVE-STATUS = 0
               DISPLAY "sample.db を削除しました。"
           ELSE
               DISPLAY 
          "ファイルの削除に失敗しました（またはファイルがありません）。"
           END-IF.
       FILE-DELETE2.
        *> データベースを完全にクローズ（sqlite3_close）した後に実行してください

           DISPLAY "sample.db を削除しています..."

           *> Windowsの「del」コマンドを直接実行します
           *> （末尾に x"00"（ヌル文字）を付加した文字列を渡すのがポイントです）
           CALL "SYSTEM" USING BY 
                         REFERENCE "del /f /q sample.db" & x"00"
           END-CALL
           
           DISPLAY "削除コマンドの実行が完了しました。".
