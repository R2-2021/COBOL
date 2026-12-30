REM MISSAV 女優等拡大　自動実行
REM コマンド プロンプトで実行の時>C.TEST140  ％ => ％％ にする必要がある、
REM A:女優、G:ジャンル、K;検索、L:レーベル、M:メーカー、S:シリーズ、T:ｔａｇ、Y:ページ無し
REM 更新するファイルバックアップCOPYする



copy /y TEST54.PIN2  TEST54X.PIN2
copy /y TEST103.PRM1 TEST103X.PRM1
copy /y C.TEST104_1A.bat C.TEST104_1AX.bat
TEST140 "https://missav.ai/dm87/ja/actresses/%E4%B8%80%E6%9D%A1%E3%81%BF%E3%81%8A?filters=individual&sort=views&page=" 20 一条みお A PA



copy /y TEST103.PRM1 TEST103X.PRM1
copy /y C.TEST104_1G.bat C.TEST104_1GX.bat
TEST140 "" 26 美少女 G PA



copy /y TEST103.PRM1 TEST103X.PRM1
copy /y C.TEST104_1K.bat C.TEST104_1KX.bat
rem TEST140 "" 26 童顔 K PA
TEST140 "https://missav.ai/ja/search/%E5%85%AB%E6%8E%9B%E3%81%BE%E3%82%8B" 2 八掛まる K PN



copy /y TEST103.PRM1 TEST103X.PRM1
copy /y C.TEST104_1L.bat C.TEST104_1LX.bat
TEST140 "" 26 X L PA



copy /y TEST103.PRM1 TEST103X.PRM1
copy /y C.TEST104_1M.bat C.TEST104_1MX.bat
TEST140 "https://missav.ai/dm2/ja/makers/%E3%83%89%E3%82%B0%E3%83%9E?filters=individual&sort=views&page=" 26 ドグマ M PA



copy /y TEST103.PRM1 TEST103X.PRM1
copy /y C.TEST104_1S.bat C.TEST104_1SX.bat
TEST140 "" 26 X S PA



copy /y TEST103.PRM1 TEST103X.PRM1
copy /y C.TEST104_1T.bat C.TEST104_1TX.bat
TEST140 "" 26 X T PA



copy /y TEST54.PIN2  TEST54X.PIN2
copy /y TEST103.PRM1 TEST103X.PRM1
copy /y C.TEST104_1Y.bat C.TEST104_1YX.bat
REM TEST140 "https://missav.ai/ja/manx-035" 1 白羽舞菜_MANX-035 Y PN
TEST140 "https://missav.ai/ja/fc2-ppv-4573738" 1 八掛まる_FC2-PPV-4573738 Y PN



REM TEST140 "" 26 女優名     A PA
REM TEST140 "" 26 ジャンル名 G PA
REM TEST140 "" 26 検索名     K PA
REM TEST140 "" 26 レーベル名 L PA
REM TEST140 "" 26 メーカー名 M PA
REM TEST140 "" 26 シリーズ名 S PA
REM TEST140 "" 26 ｔａｇ名   T PA
REM TEST140 "" 26 ページ無し Y PN



REM 下記はプログラム内で出力
REM copy /y TEST140.POT2 TEST54.PIN2
REM copy /y TEST140.POT3 TEST103.PRM1
REM copy /y TEST140.POT4 C.TEST104_1A(-Y).bat



REM デバック用 DA
REM TEST140 "https://" 2 北川まほ_SORA-542 Y DN
REM TEST140 "https://" 2 二の宮すずか A DA
REM TEST140 "https://" 2 二の宮すずか_SQTE-403 Y DN
REM TEST140 "https://" 2 双葉良香_KTR-014 Y DN
REM TEST140 "https://" 2 双葉良香_dasd-423 Y DN
REM TEST140 "https://" 2 天乃のあ_GMEM-108 Y DN
REM TEST140 "https://" 2 美ノ嶋めぐり_ABF-103 Y DN
REM TEST140 "https://" 2 七嶋舞_BGN-064 Y DN
REM TEST140 "https://" 2 七嶋舞 A DA
