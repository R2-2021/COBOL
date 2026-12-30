import os
import time
import csv
import urllib.request

# 1. 設定
# CSV_FILE = "list.csv"      # 読み込むCSVファイル名
CSV_FILE = "TEST153.POT1"      # 読み込むCSVファイル名
SAVE_DIR = "image"         # 画像を保存するフォルダ名

# 2. 保存先フォルダの作成（存在しない場合のみ自動作成）
if not os.path.exists(SAVE_DIR):
    os.makedirs(SAVE_DIR)
    print(f"「{SAVE_DIR}」フォルダを作成しました。")

# 3. CSVファイルを読み込んでダウンロードを実行
try:
    with open(CSV_FILE, mode="r", encoding="utf-8") as f:
        # 辞書形式で読み込む（1行目のヘッダー名でデータを指定できる）
        reader = csv.DictReader(f)
        
        for i, row in enumerate(reader, start=1):
            url = row.get("url")
            filename = row.get("filename")
            
            # データが空の場合はスキップ
            if not url or not filename:
                print(f"【行 {i}】データが不完全なためスキップしました。")
                continue
            
            # 保存するフルパスを設定 (例: image/xxx.jpg)
            save_path = os.path.join(SAVE_DIR, filename)
            
            print(f"【{i}件目】ダウンロード中: {filename} ...")
            
            try:
                # 相手のサーバーに拒否されないよう、一般的なブラウザのふりをする設定
                req = urllib.request.Request(
                    url, 
                    headers={'User-Agent': 'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36'}
                )
                
                # 画像をダウンロードして保存
                with urllib.request.urlopen(req) as response:
                    with open(save_path, "wb") as out_file:
                        out_file.write(response.read())
                
                print(f"  => 成功: {save_path} に保存しました。")
                
                # 相手のサーバーに負荷をかけないよう、1秒待機（マナー＆エラー防止）
                time.sleep(1)
                
            except Exception as e:
                print(f"  => [エラー] ダウンロードに失敗しました。理由: {e}")

    print("\nすべての処理が終了しました。")

except FileNotFoundError:
    print(f"[エラー] CSVファイル '{CSV_FILE}' が見つかりません。スクリプトと同じ場所に配置してください。")
