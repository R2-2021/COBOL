import csv
import os
import time
from selenium import webdriver

# input_csv = "urls.csv"
# file_path = os.path.join("MissAV.X.html")

  # 読み込むCSVファイル名
input_csv = "TEST147.POT2.csv"
  # 保存するHTMLファイル名
file_path = "MissAV.PAGEGET.html"


try:
    with open(input_csv, "r", encoding="utf-8") as f:
        reader = csv.reader(f)

        for index, row in enumerate(reader):
            # 2列目（インデックス1）が存在するかチェック
            if len(row) < 2:
                continue

            # 2列目からURLを取得
            url = row[1].strip()

            if not url.startswith(("http://", "https://")):
                print(f"スキップ ({index+1}行目): 無効なURLです -> {url}")
                continue

            print(f"\n取得中 ({index+1}行目): {url}")

            # 毎回ブラウザの初期化を行う
            options = webdriver.ChromeOptions()
            options.add_argument("--disable-blink-features=AutomationControlled")
            # 画面上にチェックボックス（私はロボットではありません）を出すため、通常モードで起動
            driver = webdriver.Chrome(options=options)

            try:
                # ページ移動
                driver.get(url)

                print(
                    "Cloudflare等の確認（私はロボットではありません等）を必要に応じて行ってください。"
                )
                print(
                    "確認が終わり、目的のページが表示されるまで待機します（5秒）..."
                )

                # 手動でクリックを入れる時間として、少し長めに20秒待機を設定しています
                # スムーズに突破できている場合は、数字を 10 や 5 に減らしても大丈夫です
                time.sleep(5)

                # HTMLの取得
                html = driver.page_source

                # 1件目は新規作成 'w'、2件目以降は追記 'a'
                mode = "w" if index == 0 else "a"

                with open(file_path, mode, encoding="utf8") as file:
                    file.write(f"\n<!-- START OF HTML FROM: {url} -->\n")
                    file.write(html)
                    file.write(f"\n<!-- END OF HTML FROM: {url} -->\n")

                print(f"✅ 保存完了 ({mode}モード)")

            except Exception as e:
                print(f"❌ 取得失敗 ({url}): {e}")

            finally:
                # 1件ごとに必ずブラウザを閉じて、痕跡とクッキーをリセット
                driver.quit()
                time.sleep(2)

except FileNotFoundError:
    print(f"エラー: 入力ファイル '{input_csv}' が見つかりません。")

finally:
    print("\nすべてのURLの処理が完了しました。")
