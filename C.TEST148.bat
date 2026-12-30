REM    *** TEST148 用 PIN3 追加 データ作成
REM    *** 不要なスペースカットして項目取り出し

REM TEST148.PIN1 はMissAV 無修正.html 上の見出しであいうえお順に並んでいない
REM 所をコピー＆ペーストしておく
REM MissAV 無修正.html 上 女優名の表示あいうえお順でブレイクしたい女優のみ
REM ふりがな追加後、TEST149.PIN3 へ追加する

TEST148
COBSORT COBSORT.T027.PRM1
REM ダブリカット
TEST71 
