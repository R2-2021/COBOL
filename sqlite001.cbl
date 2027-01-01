      *    *** >   *** cobc -x sqlite_crud.cbl sqlite3.lib -free

       IDENTIFICATION DIVISION.
       PROGRAM-ID. sqlite001.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST ファイル
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** SELECT ファイル
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03  FILLER          PIC  X(1000).

       FD  POT1-F.
       01  POT1-REC.
           03  FILLER          PIC  X(1000).

       DATA DIVISION.
       WORKING-STORAGE         SECTION.
           03  WK-PGM-NAME     PIC  X(009) VALUE "sqlite001".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "MissAV_XXXX.py".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "TEST140.POT1.py".

      *    *** --- SQLite3用データ定義 ---
       01  DB-NAME             PIC X(20) VALUE "sample.db".
       01  DB-NAME-NULL        PIC X(21).
       01  DB-HANDLE           USAGE POINTER.
       01  STMT-HANDLE         USAGE POINTER.
       01  DB-STATUS           PIC S9(9) COMP-5.
       01  SQL-TEXT            PIC X(256).
       01  SQL-TEXT-NULL       PIC X(257).
       
      *    *** >文字列ポインタ受け取り用
       01  TEXT-POINTER        USAGE POINTER.

      *    *** >SQLite3 戻り値定数 (SQLITE_OK=0, SQLITE_ROW=100, SQLITE_DONE=101)
       77  SQLITE-OK           PIC S9(9) COMP-5 VALUE 0.
       77  SQLITE-ROW          PIC S9(9) COMP-5 VALUE 100.
       77  SQLITE-DONE         PIC S9(9) COMP-5 VALUE 101.

      *    *** --- アプリケーション用データ定義 ---
       01  USER-ID             PIC S9(9) COMP-5.
       01  USER-AGE            PIC S9(9) COMP-5.

      *    *** >★追加：アドレスを変更可能な変数は LINKAGE SECTION に定義します
       LINKAGE SECTION.
       01  USER-NAME           PIC X(20).

       PROCEDURE DIVISION.
       MAIN-LOGIC.

      *    *** >1. DB作成 ＆ オープン
           PERFORM DB-OPEN

      *    *** >2. テーブル作成 (CREATE TABLE)
           INITIALIZE SQL-TEXT
           STRING "CREATE TABLE IF NOT EXISTS users "
                  "(id INTEGER PRIMARY KEY, name TEXT, age INTEGER);"
                  DELIMITED BY SIZE INTO SQL-TEXT
           PERFORM EXECUTE-NON-QUERY

      *    *** >3. データ書き込み (INSERT)
           INITIALIZE SQL-TEXT
           STRING "INSERT INTO users (id, name, age) "
                  "VALUES (1, 'Alice', 25);"
                  DELIMITED BY SIZE INTO SQL-TEXT
           PERFORM EXECUTE-NON-QUERY

           INITIALIZE SQL-TEXT
           STRING "INSERT INTO users (id, name, age) "
                  "VALUES (2, 'Bob', 30);"
                  DELIMITED BY SIZE INTO SQL-TEXT
           PERFORM EXECUTE-NON-QUERY

           DISPLAY "4"

      *    *** >4. データの読み込み (SELECT / ループ処理)
           DISPLAY "--- 変更前のデータ読み込み ---"
           INITIALIZE SQL-TEXT
           STRING "SELECT id, name, age FROM users;"
                  DELIMITED BY SIZE INTO SQL-TEXT
           PERFORM EXECUTE-SELECT

           DISPLAY "5"

      *    *** >5. データの変更 (UPDATE)
           INITIALIZE SQL-TEXT
           STRING "UPDATE users SET age = 26 WHERE id = 1;"
                  DELIMITED BY SIZE INTO SQL-TEXT
           PERFORM EXECUTE-NON-QUERY

           DISPLAY "6"

      *    *** >6. データの削除 (DELETE)
           INITIALIZE SQL-TEXT
           STRING "DELETE FROM users WHERE id = 2;"
                  DELIMITED BY SIZE INTO SQL-TEXT
           PERFORM EXECUTE-NON-QUERY

           DISPLAY "7"

      *    *** >7. 変更後の確認読み込み
           DISPLAY "--- 変更・削除後のデータ読み込み ---"
           INITIALIZE SQL-TEXT
           STRING "SELECT id, name, age FROM users;"
                  DELIMITED BY SIZE INTO SQL-TEXT
           PERFORM EXECUTE-SELECT

           DISPLAY "8"

      *    *** >8. DBクローズ
           PERFORM DB-CLOSE

           GOBACK.

      *    *** --- 共通サブルーチン群 ---

       DB-OPEN.
      *    *** >ヌル文字を末尾に付加する（DELIMITED BY " " でスペースの手前までを結合）
           INITIALIZE DB-NAME-NULL
           STRING DB-NAME DELIMITED BY " "
                  X"00"   DELIMITED BY SIZE
                  INTO DB-NAME-NULL

           CALL "sqlite3_open" USING
               BY REFERENCE DB-NAME-NULL,
               BY REFERENCE DB-HANDLE
               RETURNING DB-STATUS
           END-CALL
           IF DB-STATUS NOT = SQLITE-OK
               DISPLAY "DBオープンエラー: " DB-STATUS
               STOP RUN
           END-IF.

       DB-CLOSE.
           CALL "sqlite3_close" USING
               BY VALUE DB-HANDLE
               RETURNING DB-STATUS
           END-CALL.

      *    *** >データの書き込み、変更、削除用 (戻り値を伴わないSQL)
       EXECUTE-NON-QUERY.

           DISPLAY " "
           DISPLAY "EXECUTE-NON-QUERY"

           INITIALIZE SQL-TEXT-NULL
           STRING SQL-TEXT DELIMITED BY "  "
                  X"00"    DELIMITED BY SIZE
                  INTO SQL-TEXT-NULL

           DISPLAY "SQL-TEXT         =" SQL-TEXT

      *    *** >SQLのコンパイル (PREPARE)
           CALL "sqlite3_prepare_v2" USING
               BY VALUE DB-HANDLE,
               BY REFERENCE SQL-TEXT-NULL,
               BY VALUE -1,
               BY REFERENCE STMT-HANDLE,
               BY VALUE 0
               RETURNING DB-STATUS
           END-CALL

           DISPLAY "prepare DB-STATUS=" DB-STATUS

      *    *** >(以下そのまま)

           IF DB-STATUS = SQLITE-OK
      *    *** >SQLの実行 (STEP)
               CALL "sqlite3_step" USING
                   BY VALUE STMT-HANDLE
                   RETURNING DB-STATUS
               END-CALL

           DISPLAY "step    DB-STATUS=" DB-STATUS

      *    *** >後片付け (FINALIZE)
               CALL "sqlite3_finalize" USING
                   BY VALUE STMT-HANDLE
               END-CALL
           ELSE
               DISPLAY "SQLエラー: " DB-STATUS " / " SQL-TEXT
           END-IF.

       *    *** >データの読み込み用 (SELECT文)
       EXECUTE-SELECT.
           INITIALIZE SQL-TEXT-NULL
           STRING SQL-TEXT DELIMITED BY "  "
                  X"00"    DELIMITED BY SIZE
                  INTO SQL-TEXT-NULL

           DISPLAY "SQL-TEXT         =" SQL-TEXT

           CALL "sqlite3_prepare_v2" USING
               BY VALUE DB-HANDLE,
               BY REFERENCE SQL-TEXT-NULL,
               BY VALUE -1,
               BY REFERENCE STMT-HANDLE,
               BY VALUE 0
               RETURNING DB-STATUS
           END-CALL

           DISPLAY "prepare DB-STATUS=" DB-STATUS

           IF DB-STATUS = SQLITE-OK
      *    *** >【修正ポイント】ループに入る前にまず最初の1行目を読み込みます
               CALL "sqlite3_step" USING
                   BY VALUE STMT-HANDLE
                   RETURNING DB-STATUS
               END-CALL

           DISPLAY " "
           DISPLAY "step    DB-STATUS=" DB-STATUS

      *    *** >DB-STATUS が SQLITE-ROW (100) である限りループを回します
               PERFORM WITH TEST BEFORE UNTIL DB-STATUS NOT = SQLITE-ROW
                   
      *    *** >1列目 (ID) を数値として取得
                   CALL "sqlite3_column_int" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 0
                       RETURNING USER-ID
                   END-CALL

           DISPLAY "column  USER-ID  =" USER-ID

      *    *** >2列目 (NAME) を文字列ポインタとして取得し、COBOL変数へ転記
                   CALL "sqlite3_column_text" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 1
                       RETURNING TEXT-POINTER
                   END-CALL
                   SET ADDRESS OF USER-NAME TO TEXT-POINTER

           DISPLAY "column  USER-NAME=" USER-NAME

      *    *** >3列目 (AGE) を数値として取得
                   CALL "sqlite3_column_int" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 2
                       RETURNING USER-AGE
                   END-CALL

           DISPLAY "column  USER-AGE =" USER-AGE

                   DISPLAY "ID: " USER-ID 
                           " | NAME: " USER-NAME
                           " | AGE: " USER-AGE

      *    *** >【修正ポイント】ループの最後で、次の行を読み込みます
                   CALL "sqlite3_step" USING
                       BY VALUE STMT-HANDLE
                       RETURNING DB-STATUS
                   END-CALL

           DISPLAY "step    DB-STATUS=" DB-STATUS

               END-PERFORM

      *    *** >最後に必ず解放する
               CALL "sqlite3_finalize" USING
                   BY VALUE STMT-HANDLE
               END-CALL
           ELSE
               DISPLAY "SELECT準備エラー: " DB-STATUS
           END-IF.
