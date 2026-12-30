import csv
import time
import requests

# 読み込むCSVファイル名
CSV_FILE = 'fetch_html_list.csv'

# アクセスブロック回避用のUser-Agent設定
HEADERS = {
    'User-Agent': 'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36'
}

def main():
    # CSVファイルを読み込み（Excel作成のUTF-8 BOM付きにも対応するため utf-8-sig を指定）
    with open(CSV_FILE, mode='r', encoding='utf-8-sig') as f:
        reader = csv.DictReader(f)
        
        for row in reader:
            url = row['url'].strip()
            filename = row['filename'].strip()
            mode = row['mode'].strip().lower() # 'w' または 'a'

            # モードのバリデーション（不正な値ならスキップ）
            if mode not in ('w', 'a'):
                print(f"[スキップ] 無効なモードです ({mode}): {url}")
                continue

            try:
                print(f"取得中: {url} -> {filename} (モード: {mode})")
                response = requests.get(url, headers=HEADERS, timeout=10)
                response.raise_for_status() # 404や500エラー時に例外を発生させる
                
                # 文字化け対策（サイト側のエンコーディングを自動判別）
                response.encoding = response.apparent_encoding

                # 指定されたモード（w または a）でファイルに書き込み
                with open(filename, mode=mode, encoding='utf-8') as out_f:
                    out_f.write(response.text)
                    # 追加モード(a)のとき見やすいように改行を入れる場合は下のコメントを外す
                    # if mode == 'a':
                    #     out_f.write('\n')

                # 連続アクセスによるサーバー負荷軽減のため1秒待機
                time.sleep(1)

            except requests.exceptions.RequestException as e:
                print(f"[エラー] {url} の取得に失敗しました: {e}")

if __name__ == '__main__':
    main()
