      *    *** SQLite TEST 
      *    *** (OPEN,)
      *    *** >cobc -x SQLTE001

       IDENTIFICATION          DIVISION.
       PROGRAM-ID.             SQLTE001.

       ENVIRONMENT             DIVISION.
       INPUT-OUTPUT            SECTION.
       FILE-CONTROL.

      *    *** TEST ファイル
       SELECT PIN1-F           ASSIGN   WK-PIN1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.

      *    *** SELECT ファイル
       SELECT POT1-F           ASSIGN   WK-POT1-F-NAME
           ORGANIZATION LINE   SEQUENTIAL.
      *     ORGANIZATION RECORD BINARY   SEQUENTIAL.

       DATA                    DIVISION.
       FILE                    SECTION.

       FD  PIN1-F
           RECORD VARYING DEPENDING ON WK-PIN1-LEN.
       01  PIN1-REC.
           03  FILLER          PIC  X(1000).

       FD  POT1-F.
       01  POT1-REC.
           03  POT1-ID         PIC  9(009).
           03  POT1-NAME       PIC  X(030).
           03  POT1-AGE        PIC  9(003).
           03  POT1-SEARCH     PIC  9(003).
           03  POT1-INT64-VAL  PIC S9(018).
           03  POT1-DBL-VAL    PIC S9(009)V9999.
      *     03  POT1-0D0A       PIC  X(002).

       WORKING-STORAGE         SECTION.
       01  WORK-AREA.
           03  WK-PGM-NAME     PIC  X(008) VALUE "SQLTE001".

           03  WK-PIN1-F-NAME  PIC  X(032) VALUE "SQLTE001.PIN1".
           03  WK-POT1-F-NAME  PIC  X(032) VALUE "SQLTE001.POT1".

           03  WK-PIN1-EOF     PIC  X(001) VALUE LOW-VALUE.

           03  WK-PIN1-LEN     BINARY-LONG SYNC VALUE ZERO.

           03  WK-PIN1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-POT1-CNT     BINARY-LONG SYNC VALUE ZERO.
           03  WK-INSERT-CNT   BINARY-LONG SYNC VALUE ZERO.
           03  WK-SELECT-CNT   BINARY-LONG SYNC VALUE ZERO.
           03  WK-PIN1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-POT1-CNT-E   PIC --,---,---,--9 VALUE ZERO.
           03  WK-INSERT-CNT-E PIC --,---,---,--9 VALUE ZERO.
           03  WK-SELECT-CNT-E PIC --,---,---,--9 VALUE ZERO.

      *> --- 検索条件に使う変数（BINARY-LONG） ---
       01  WK-SEARCH-AGE1       PIC S9(009) COMP-5 VALUE 45.
       01  WK-SEARCH-AGE2       PIC S9(009) COMP-5 VALUE 50.

      *    *** --- アプリケーション用データ定義 ---
       01  WK-ID               PIC S9(009) COMP-5 VALUE ZERO.
       01  WK-AGE              PIC S9(009) COMP-5 VALUE ZERO.

      *> --- 渡したい変数群 (BINARY-LONG ＆ 通常の文字列) ---
      *    *** INSERT ではLK-NAME アドレス確定しないため、WORKの項目使う
       01  WK-NAME2            PIC  X(030) VALUE SPACE.

      *> 文字列受け渡し用（末尾にヌル文字を付加する作業領域）
       01  WK-NAME-NULL        PIC  X(031) VALUE SPACE.

       01  TEXT-POINTER        USAGE POINTER.

      *    *** --- SQLite3用データ定義 ---
       01  DB-NAME             PIC X(20) VALUE "sample.db".
       01  DB-NAME-NULL        PIC X(21).
       01  DB-HANDLE           USAGE POINTER.
       01  STMT-HANDLE         USAGE POINTER.
       01  DB-STATUS           PIC S9(009) COMP-5.
       01  SQL-TEXT            PIC X(256).
       01  SQL-TEXT-NULL       PIC X(257).

       01  INSERT-SQL
           03                  PIC X(040) VALUE
             "INSERT INTO users (id, name, age, int64,".
           03                  PIC X(060) VALUE
             " double) VALUES (?, ?, ?, ?, ?);".
       01  INSERT-SQL-NULL     PIC X(101).

      *> ★ WHERE句に「?」を配置した検索用SQL
      *    *** WHERE句、比較演算子、論理演算子説明
      *    *** https://www.javadrive.jp/sqlite/select/index3.html#section1
       01  SELECT-SQL.
           03                  PIC X(047) VALUE
               "SELECT id, name, age, int64, double FROM users ".
           03                  PIC X(053) VALUE
      *         "WHERE age = ?;".
                "WHERE age >= ? AND age <= ?;".
       01  SELECT-SQL-NULL     PIC X(101).

      *> --- C言語のデータ型と互換性のある数値定義 ---
      *> 1. 整数型（C言語の int = 4バイト符号あり）
       01  BIND-INT-VAL        PIC S9(009) USAGE COMP-5.
      *> 2. 64bit整数型（C言語の sqlite3_int64 = 8バイト符号あり）
       01  BIND-INT64-VAL      PIC S9(018) USAGE COMP-5.
       01  BIND-INT64-VAL2     PIC S9(018) USAGE COMP-5.
      *> 3. 浮動小数点型（C言語の double = 8バイト実数）
       01  BIND-DBL-VAL        USAGE COMP-2.

      *    *** >SQLite3 戻り値定数 (SQLITE_OK=0, SQLITE_ROW=100, SQLITE_DONE=101)
       77  SQLITE-OK           PIC S9(009) COMP-5 VALUE ZERO.
       77  SQLITE-ROW          PIC S9(009) COMP-5 VALUE 100.
       77  SQLITE-DONE         PIC S9(009) COMP-5 VALUE 101.

           COPY    CPFILEDUMP  REPLACING ==:##:== BY ==WFD==.

           COPY    CPDATETIME  REPLACING ==:##:== BY ==WDT==.

           COPY    CPCOBRND    REPLACING ==:##:== BY ==WCR==.

       01  INDEX-AREA.
           03  I               BINARY-LONG SYNC VALUE ZERO.
           03  J               BINARY-LONG SYNC VALUE ZERO.
           03  J1              BINARY-LONG SYNC VALUE ZERO.
           03  J2              BINARY-LONG SYNC VALUE ZERO.
           03  K               BINARY-LONG SYNC VALUE ZERO.

       01  SW-AREA.
           03  SW-XX           PIC  X(001) VALUE "N".

      *    *** >★追加：アドレスを変更可能な変数は LINKAGE SECTION に定義します
       LINKAGE SECTION.
       01  LK-NAME             PIC X(030).

       PROCEDURE               DIVISION.
       M100-10.

      *    *** OPEN
           PERFORM S010-10     THRU    S010-EX

      *    *** READ PIN1
      *     PERFORM S020-10     THRU    S020-EX

      *     PERFORM UNTIL WK-PIN1-EOF = HIGH-VALUE
      *    *** WRITE POT1
      *             PERFORM S100-10     THRU    S100-EX
      *    *** READ PIN1
      *             PERFORM S020-10     THRU    S020-EX
      *     END-PERFORM

           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > 99
      *    *** DB INSERT
      *             CONTINUE
                   PERFORM DB-INSERT   THRU    DB-INSERT-EX
           END-PERFORM

      *    *** DB SELECT
      *     INITIALIZE SQL-TEXT
      *     STRING "SELECT id, name, age, int64, double"
      *            " FROM users;"
      *     STRING "SELECT id, name, age, int64, double"
      *            " FROM users ORDER BY age ASC;"
      *     STRING "SELECT id, name, age, int64, double"
      *           " FROM users ORDER BY age DESC;"
      *     STRING 
      *     "SELECT id, name, age, int64, double"
      *     " FROM users ORDER BY age ASC, name ASC;"
      *            DELIMITED BY SIZE INTO SQL-TEXT
      *     DISPLAY SQL-TEXT
      *     PERFORM DB-SELECT   THRU    DB-SELECT-EX

      *     PERFORM VARYING J1 FROM 1 BY 1
      *             UNTIL J1 > 10000 
      *             UNTIL J1 > 1 
      *         PERFORM VARYING J2 FROM 20 BY 1
      *                UNTIL J2> 60 
      *    *** DB SELECT SEARCH
                   DISPLAY SELECT-SQL
                   PERFORM DB-SEARCH-SELECT THRU DB-SEARCH-SELECT-EX
      *        END-PERFORM
      *     END-PERFORM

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

           OPEN    INPUT       PIN1-F
                   OUTPUT      POT1-F

           MOVE    "O"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           MOVE    "STR"       TO      WCR-ID
           CALL    "COBRND"    USING   WCR-COBRND-AREA

      *    *** >1. DB作成 ＆ オープン
           PERFORM DB-OPEN

      *    *** >2. テーブル作成 (CREATE TABLE)
           PERFORM DB-CRE-TBL  THRU    DB-CRE-TBL-EX

      *    *** CREATE INDEX
      *    *** INDEX 作成しなくても、速度変わらない
      *    *** 約100万件のSELECTで
      *     PERFORM DB-CRE-INDEX THRU   DB-CRE-INDEX-EX

      *****     CALL "COBDUMP" USING  WK-DATA
           .
       S010-EX.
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


      *    *** --- 共通サブルーチン群 ---

      *    *** DB作成 ＆ オープン
       DB-OPEN.

      *    *** >ヌル文字を末尾に付加する（DELIMITED BY " " でスペースの手前までを結合）
           INITIALIZE DB-NAME-NULL
           STRING  DB-NAME DELIMITED BY " "
                   X"00"   DELIMITED BY SIZE
                   INTO DB-NAME-NULL

           CALL "sqlite3_open" USING
               BY REFERENCE DB-NAME-NULL,
               BY REFERENCE DB-HANDLE
               RETURNING DB-STATUS
           END-CALL

           IF      DB-STATUS   NOT =   SQLITE-OK
                   DISPLAY "DBオープンエラー: " DB-STATUS
                   STOP    RUN
           END-IF
           .
       DB-OPEN-EX.
           EXIT.

      *    *** テーブル作成 (CREATE TABLE)
       DB-CRE-TBL.

      *    *** ,（カンマ）の後、スペース無いとエラーになる
           INITIALIZE SQL-TEXT
           STRING  "CREATE TABLE IF NOT EXISTS users "
                   "(id INTEGER PRIMARY KEY, name TEXT, age INTEGER,"
                    " int64 INTEGER, double INTEGER);"
      *             " int64 INTEGER, double real);"
                   DELIMITED BY SIZE INTO SQL-TEXT
           PERFORM EXECUTE-NON-QUERY THRU EXECUTE-NON-QUERY-EX
           .
       DB-CRE-TBL-EX.
           EXIT.

      *    *** CREATE INDEX
       DB-CRE-INDEX.

           INITIALIZE SQL-TEXT
           STRING 
             "CREATE INDEX IF NOT EXISTS idx_users_age ON users(age);"
           DELIMITED BY SIZE INTO SQL-TEXT

           PERFORM EXECUTE-NON-QUERY THRU EXECUTE-NON-QUERY-EX
           .
       DB-CRE-INDEX-EX.
           EXIT.

      *    *** データ書き込み (INSERT)
       DB-INSERT.

           ADD     1           TO      WK-ID

           MOVE    "N"         TO      WCR-SIGN  (1)
           MOVE    "N"         TO      WCR-ZERO  (1)
           MOVE    20          TO      WCR-FROM2 (1)
           MOVE    60          TO      WCR-TO2   (1)

           MOVE    "RND"       TO      WCR-ID
           MOVE    99          TO      WCR-IDX
           CALL    "COBRND"    USING   WCR-COBRND-AREA
           MOVE    WCR-S-NAME8 (I) TO  WK-NAME2
           MOVE    WCR-NUM (01) TO     WK-AGE
           COMPUTE BIND-INT64-VAL = WCR-RND (01) * 10000
           COMPUTE BIND-DBL-VAL   = WCR-RND (02) 
           COMPUTE BIND-INT64-VAL2 = BIND-DBL-VAL * 10000


      *> 1. SQL文の末尾にヌル文字を付加して準備（PREPARE）する
           INITIALIZE INSERT-SQL-NULL
           STRING INSERT-SQL       DELIMITED BY "  "
                  X"00"            DELIMITED BY SIZE
                  INTO INSERT-SQL-NULL

           CALL "sqlite3_prepare_v2" USING
               BY VALUE DB-HANDLE,
               BY REFERENCE INSERT-SQL-NULL,
               BY VALUE -1,
               BY REFERENCE STMT-HANDLE,
               BY VALUE 0
               RETURNING DB-STATUS
           END-CALL

           IF DB-STATUS = 0  *> SQLITE_OK
               *> ------------------------------------------------------
               *> 2. 1番目の「?」に ID（WK-ID）をバインド
               *> ------------------------------------------------------
               CALL "sqlite3_bind_int" USING
                   BY VALUE STMT-HANDLE,
                   BY VALUE 1,                 *> 1番目の「?」
                   BY VALUE WK-ID            *> BINARY-LONGの変数をそのまま！
                   RETURNING DB-STATUS
               END-CALL

               *> ------------------------------------------------------
               *> 3. 2番目の「?」に 名前（LK-NAME）をバインド
               *> ------------------------------------------------------
               INITIALIZE WK-NAME-NULL
               STRING WK-NAME2   DELIMITED BY " "
                      X"00"        DELIMITED BY SIZE
                      INTO WK-NAME-NULL

               CALL "sqlite3_bind_text" USING
                   BY VALUE STMT-HANDLE,
                   BY VALUE 2,                 *> 2番目の「?」
                   BY REFERENCE WK-NAME-NULL,
                   BY VALUE -1,
                   BY VALUE 0
                   RETURNING DB-STATUS
               END-CALL

               *> ------------------------------------------------------
               *> 4. 3番目の「?」に 年齢（WK-AGE）をバインド
               *> ------------------------------------------------------
               CALL "sqlite3_bind_int" USING
                   BY VALUE STMT-HANDLE,
                   BY VALUE 3,                 *> 3番目の「?」
                   BY VALUE WK-AGE           *> BINARY-LONGの変数をそのまま！
                   RETURNING DB-STATUS
               END-CALL

               CALL "sqlite3_bind_int64" USING
                   BY VALUE STMT-HANDLE,
                   BY VALUE 4,
                   BY VALUE BIND-INT64-VAL
                   RETURNING DB-STATUS
               END-CALL

      *    *** double だと、INSERT,SELECTでエラーになるため、
      *    *** INT64を使い、*10000 等にして小数点を整数にしてINSERTする

      *         CALL "sqlite3_bind_double" USING
      *             BY VALUE STMT-HANDLE,
      *             BY VALUE 5,
      *             BY VALUE BIND-DBL-VAL
      *             RETURNING DB-STATUS
      *         END-CALL

               CALL "sqlite3_bind_int64" USING
                   BY VALUE STMT-HANDLE,
                   BY VALUE 5,
                   BY VALUE BIND-INT64-VAL2
                   RETURNING DB-STATUS
               END-CALL


               *> 5. SQLを実行（STEP）する
               CALL "sqlite3_step" USING
                   BY VALUE STMT-HANDLE
                   RETURNING DB-STATUS
               END-CALL

               IF DB-STATUS = 101  *> SQLITE_DONE (成功)
      *             DISPLAY "ID: " WK-ID " の登録に成功しました。"
      *             CONTINUE
                   ADD 1 TO WK-INSERT-CNT
               ELSE
                   DISPLAY "INSERT実行エラー: " DB-STATUS
               END-IF

               *> 6. 後片付け（FINALIZE）
               CALL "sqlite3_finalize" USING
                   BY VALUE STMT-HANDLE
               END-CALL
           ELSE
               DISPLAY WK-PGM-NAME " INSERT準備エラー DB-STATUS=" 
                       DB-STATUS
           END-IF

           .
       DB-INSERT-EX.
           EXIT.

      *    *** DBクローズ
       DB-CLOSE.
           CALL "sqlite3_close" USING
               BY VALUE DB-HANDLE
               RETURNING DB-STATUS
           END-CALL
           .
       DB-CLOSE-EX.
           EXIT.

      *    *** >データの書き込み、変更、削除用 (戻り値を伴わないSQL)
       EXECUTE-NON-QUERY.

           INITIALIZE SQL-TEXT-NULL
           STRING SQL-TEXT DELIMITED BY "  "
                  X"00"    DELIMITED BY SIZE
                  INTO SQL-TEXT-NULL

      *    *** >SQLのコンパイル (PREPARE)
           CALL "sqlite3_prepare_v2" USING
               BY VALUE DB-HANDLE,
               BY REFERENCE SQL-TEXT-NULL,
               BY VALUE -1,
               BY REFERENCE STMT-HANDLE,
               BY VALUE 0
               RETURNING DB-STATUS
           END-CALL

      *    *** >(以下そのまま)

           IF      DB-STATUS   =       SQLITE-OK
      *    *** >SQLの実行 (STEP)
                   CALL "sqlite3_step" USING
                       BY VALUE STMT-HANDLE
                       RETURNING DB-STATUS
                   END-CALL

      *    *** >後片付け (FINALIZE)
                   CALL "sqlite3_finalize" USING
                       BY VALUE STMT-HANDLE
                   END-CALL
           ELSE
                   DISPLAY  WK-PGM-NAME
                            " EXECUTE-NON-QUERY"
                            " DB-STATUS=" DB-STATUS
                            " SQL-TEXT=" SQL-TEXT
           END-IF
           .
       EXECUTE-NON-QUERY-EX.
           EXIT.

       *    *** >データの読み込み用 (SELECT文)
       DB-SELECT.

           INITIALIZE SQL-TEXT-NULL
           STRING SQL-TEXT DELIMITED BY "  "
                  X"00"    DELIMITED BY SIZE
                  INTO SQL-TEXT-NULL

           CALL "sqlite3_prepare_v2" USING
               BY VALUE DB-HANDLE,
               BY REFERENCE SQL-TEXT-NULL,
               BY VALUE -1,
               BY REFERENCE STMT-HANDLE,
               BY VALUE 0
               RETURNING DB-STATUS
           END-CALL

           IF DB-STATUS = SQLITE-OK
      *    *** >【修正ポイント】ループに入る前にまず最初の1行目を読み込みます
               CALL "sqlite3_step" USING
                   BY VALUE STMT-HANDLE
                   RETURNING DB-STATUS
               END-CALL

               IF   DB-STATUS = 100
                   ADD 1 TO WK-SELECT-CNT
               END-IF

      *    *** >DB-STATUS が SQLITE-ROW (100) である限りループを回します
               PERFORM WITH TEST BEFORE UNTIL DB-STATUS NOT = SQLITE-ROW
                   
      *    *** >1列目 (ID) を数値として取得
                   CALL "sqlite3_column_int" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 0
                       RETURNING WK-ID
                   END-CALL

      *    *** >2列目 (NAME) を文字列ポインタとして取得し、COBOL変数へ転記
                   CALL "sqlite3_column_text" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 1
                       RETURNING TEXT-POINTER
                   END-CALL

                   SET ADDRESS OF LK-NAME TO TEXT-POINTER

      *    *** >3列目 (AGE) を数値として取得
                   CALL "sqlite3_column_int" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 2
                       RETURNING WK-AGE
                   END-CALL

      *    *** >4列目 (int64) は今まで通り完璧なのでそのまま
                   CALL "sqlite3_column_int64" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 3
                       RETURNING BIND-INT64-VAL
                   END-CALL

      *    *** >5列目 (int64) は今まで通り完璧なのでそのまま
                   CALL "sqlite3_column_int64" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 4
                       RETURNING BIND-INT64-VAL2
                   END-CALL

      *             DISPLAY "ID: " WK-ID 
      *                     " | NAME: " LK-NAME
      *                     " | AGE: " WK-AGE

                   MOVE     SPACE      TO      POT1-REC
                   MOVE     WK-ID      TO      POT1-ID
                   UNSTRING LK-NAME
                            DELIMITED BY X"00"
                            INTO
                            POT1-NAME
                   END-UNSTRING
                   MOVE     WK-AGE     TO      POT1-AGE
                   MOVE     BIND-INT64-VAL TO  POT1-INT64-VAL
                   COMPUTE  POT1-DBL-VAL = BIND-INT64-VAL2 / 10000
                   WRITE    POT1-REC
                   ADD      1          TO      WK-POT1-CNT

      *     MOVE    "P"         TO      WFD-ID
      *     MOVE    "UTF8"      TO      WFD-KANJI
      *     CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
      *                                 POT1-REC

      *    *** >【修正ポイント】ループの最後で、次の行を読み込みます
                   CALL "sqlite3_step" USING
                       BY VALUE STMT-HANDLE
                       RETURNING DB-STATUS
                   END-CALL

                   IF   DB-STATUS = 100
                      ADD 1 TO WK-SELECT-CNT
                   END-IF

               END-PERFORM

      *    *** >最後に必ず解放する
               CALL    "sqlite3_finalize" USING
                   BY VALUE STMT-HANDLE
               END-CALL
           ELSE
               DISPLAY WK-PGM-NAME " SELECT準備エラー DB-STATUS="
                       DB-STATUS " SQL-TEXT=" SQL-TEXT
           END-IF
           .
       DB-SELECT-EX.
           EXIT.

       DB-SEARCH-SELECT.

           *> 1. SQL文の準備（PREPARE）
           INITIALIZE SELECT-SQL-NULL
           STRING SELECT-SQL       DELIMITED BY "  "
                  X"00"            DELIMITED BY SIZE
                  INTO SELECT-SQL-NULL

           CALL "sqlite3_prepare_v2" USING
               BY VALUE DB-HANDLE,
               BY REFERENCE SELECT-SQL-NULL,
               BY VALUE -1,
               BY REFERENCE STMT-HANDLE,
               BY VALUE 0
               RETURNING DB-STATUS
           END-CALL

           DISPLAY "SEARCH-SELECT DB-STATUS=" DB-STATUS

           IF DB-STATUS = 0  *> SQLITE_OK
               *> ------------------------------------------------------
               *> 2. SQL文の「WHERE age = ?」の「?」に 45（SEARCH-AGE）をバインド
               *> ------------------------------------------------------
      *         MOVE    J2          TO      WK-SEARCH-AGE1
               MOVE    40          TO      WK-SEARCH-AGE1
               MOVE    45          TO      WK-SEARCH-AGE2

               CALL "sqlite3_bind_int" USING
                   BY VALUE STMT-HANDLE,
                   BY VALUE 1,                 *> 1番目の「?」
                   BY VALUE WK-SEARCH-AGE1     *> 変数の中身（40）を直接渡す
                   RETURNING DB-STATUS
               END-CALL

               CALL "sqlite3_bind_int" USING
                   BY VALUE STMT-HANDLE,
                   BY VALUE 2,                 *> 2番目の「?」
                   BY VALUE WK-SEARCH-AGE2     *> 変数の中身（45）を直接渡す
                   RETURNING DB-STATUS
               END-CALL

               *> 3. データが存在する間、PERFORMループで回す
               *> （前回のループ不具合を修正した安全な構造です）
               CALL "sqlite3_step" USING
                   BY VALUE STMT-HANDLE
                   RETURNING DB-STATUS
               END-CALL

               IF   DB-STATUS = 100
                   ADD 1 TO WK-SELECT-CNT
               END-IF

               PERFORM WITH TEST BEFORE UNTIL DB-STATUS NOT = 100  *> SQLITE_ROW
                   
                   *> id列の取得
                   CALL "sqlite3_column_int" USING
                       BY VALUE STMT-HANDLE, BY VALUE 0
                       RETURNING WK-ID
                   END-CALL

                   *> name列の取得（前回成功した安全な1文字転記ループ）
                   CALL "sqlite3_column_text" USING
                       BY VALUE STMT-HANDLE, BY VALUE 1
                       RETURNING TEXT-POINTER
                   END-CALL

                   SET ADDRESS OF LK-NAME TO TEXT-POINTER

                   *> age列の取得
                   CALL "sqlite3_column_int" USING
                       BY VALUE STMT-HANDLE, BY VALUE 2
                       RETURNING WK-AGE
                   END-CALL

                   CALL "sqlite3_column_int64" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 3
                       RETURNING BIND-INT64-VAL
                   END-CALL

      *    *** >4列目 (int64) は今まで通り完璧なのでそのまま
                   CALL "sqlite3_column_int64" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 3
                       RETURNING BIND-INT64-VAL
                   END-CALL

      *    *** >5列目 (double) を数値として直接取得
                   CALL "sqlite3_column_int64" USING
                       BY VALUE STMT-HANDLE,
                       BY VALUE 4
                       RETURNING BIND-INT64-VAL2
                   END-CALL

      *    *** >5列目 (double) を数値として直接取得
      *             CALL "sqlite3_column_double" USING
      *                 BY VALUE STMT-HANDLE,
      *                 BY VALUE 4
      *                 RETURNING BIND-DBL-VAL
      *             END-CALL

                   *> 画面表示
      *             DISPLAY "【検索ヒット】ID: " WK-ID 
      *                     " | NAME: " LK-NAME 
      *                     " | AGE: " WK-AGE

                   MOVE     SPACE      TO      POT1-REC
                   MOVE     WK-ID      TO      POT1-ID
                   UNSTRING LK-NAME
                           DELIMITED BY X"00"
                           INTO
                           POT1-NAME
                   END-UNSTRING
                   MOVE     WK-AGE     TO      POT1-AGE
                   MOVE     J2         TO      POT1-SEARCH
                   MOVE     WK-AGE     TO      POT1-AGE
                   MOVE     BIND-INT64-VAL TO  POT1-INT64-VAL
                   COMPUTE  POT1-DBL-VAL = BIND-INT64-VAL2 / 10000
      *             MOVE     BIND-DBL-VAL TO    POT1-DBL-VAL
                   WRITE    POT1-REC
                   ADD      1          TO      WK-POT1-CNT

                   *> 次の行を読み込む
                   CALL "sqlite3_step" USING
                       BY VALUE STMT-HANDLE
                       RETURNING DB-STATUS
                   END-CALL

                   IF   DB-STATUS = 100
                      ADD 1 TO WK-SELECT-CNT
                   END-IF
               END-PERFORM

               *> 4. 後片付け
               CALL "sqlite3_finalize" USING
                   BY VALUE STMT-HANDLE
               END-CALL
           ELSE
              DISPLAY WK-PGM-NAME " SEARCH SELECT準備エラー DB-STATUS="
                      DB-STATUS " SELECT-SQL=" SELECT-SQL
           END-IF
           .
       DB-SEARCH-SELECT-EX.
           EXIT.

      *    *** CLOSE
       S900-10.

           CLOSE   PIN1-F
                   POT1-F

      *    *** DBクローズ
           PERFORM DB-CLOSE    THRU    DB-CLOSE-EX

           MOVE    "C"         TO      WFD-ID
           CALL    "FILEDUMP"  USING   WFD-FILEDUMP-AREA
                                       POT1-REC

           MOVE    "END"       TO      WCR-ID
           CALL    "COBRND"    USING   WCR-COBRND-AREA

           DISPLAY WK-PGM-NAME " END"
           MOVE    WK-PIN1-CNT TO      WK-PIN1-CNT-E
           DISPLAY WK-PGM-NAME " PIN1   件数 = " WK-PIN1-CNT-E
                   " (" WK-PIN1-F-NAME ")"
           MOVE    WK-POT1-CNT TO      WK-POT1-CNT-E
           DISPLAY WK-PGM-NAME " POT1   件数 = " WK-POT1-CNT-E
                   " (" WK-POT1-F-NAME ")"

           MOVE    WK-INSERT-CNT TO    WK-INSERT-CNT-E
           DISPLAY WK-PGM-NAME " INSERT 件数 = " WK-INSERT-CNT-E

           MOVE    WK-SELECT-CNT TO    WK-SELECT-CNT-E
           DISPLAY WK-PGM-NAME " SELECT 件数 = " WK-SELECT-CNT-E

           MOVE    "E"         TO      WDT-DATE-TIME-ID
           CALL    "DATETIME"  USING   WDT-DATETIME-AREA
           .
       S900-EX.
           EXIT.
