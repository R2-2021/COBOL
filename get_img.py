import sys
import os
import urllib.request

def main():
    # 引数チェック
    if len(sys.argv) < 2:
        sys.exit(1)

    raw_arg = sys.argv[1].strip()
    if "," not in raw_arg:
        sys.exit(1)

    # "url,xx.jpg" を分割
    url, filename = raw_arg.split(",", 1)
    url = url.strip()
    filename = filename.strip()

    if not url or not filename:
        sys.exit(1)

    try:
        # imageフォルダがなければ作成
        os.makedirs("image", exist_ok=True)
        save_path = os.path.join("image", filename)

        # User-Agentを付与してダウンロード（403エラー対策）
        req = urllib.request.Request(
            url,
            headers={"User-Agent": "Mozilla/5.0"}
        )
        with urllib.request.urlopen(req, timeout=15) as res:
            data = res.read()
            if not data:
                sys.exit(1)
            with open(save_path, "wb") as f:
                f.write(data)

        # 正常終了 (COBOLの RETURN-CODE = 0)
        sys.exit(0)

    except Exception as e:
        # エラー内容を標準エラーに出力し、終了コード 1 を返す
        sys.stderr.write(f"Download Error ({filename}): {e}\n")
        sys.exit(1)

if __name__ == "__main__":
    main()
