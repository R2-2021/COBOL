REM MissAV スマホ用にimage 抽出するインプットデータ作成
REM REM A:女優、G:ジャンル、K;検索、L:レーベル、M:メーカー、S:シリーズ、T:ｔａｇ、Y:頁無し
REM TEST103.PRM1 <= 女優名等のファイル



REM TEST153 はPIN1のコピー不要、直接、.\TEST103.PIN1_BACKUP\TEST103.ＭｉｓｓＡＶ　早美れむ.PIN1 を参照する
TEST153 A00001
REM python download.py
REM C:\Users\koko\OneDrive\ドキュメント\COBOL\image *.jpg Send Anywhere でスマホ、タブレットに送信後、
REM move /y C:\Users\koko\OneDrive\ドキュメント\COBOL\image\*.jpg C:\Users\koko\OneDrive\ドキュメント\COBOL\image\送信済\
REM スマホのSend Anywhere フォルダーから*.jpg を YouTubeAX\image に移動する

CD TEST103.PIN1_BACKUP
COPY "C:\Users\koko\OneDrive\ドキュメント\COBOL\TEST103.PIN1_BACKUP\TEST103.ＭｉｓｓＡＶ　伊織ひなの.PIN1" ..
CD ..
TEST104 A00053 BK
TEST53 032 02
TEST54
REM   DEL "TEST103.ＭｉｓｓＡＶ　早美れむ.PIN1"
