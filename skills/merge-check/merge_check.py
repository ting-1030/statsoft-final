"""
merge_check.py  資料合併檢查（對應 skills/merge-check/SKILL.md）

用途：在做任何分析之前，檢查三張工作表能不能安全地用「球員」合併。
發現重複鍵、對不上的名字等「會讓結果悄悄出錯」的問題時，回報並停止，不進行合併。

使用：python skills/merge-check/merge_check.py <excel 路徑> [--key 球員] [--out 報告.csv]
結束代碼：0 = 沒有錯誤（可有警告）；1 = 有錯誤，不可進行分析
"""
import argparse
import os
import sys
import pandas as pd

SHEETS = ["球員基本資料表", "球員數據資料表", "商業價值分析表"]


def run(path, key="球員"):
    findings = []                      # (等級, 項目, 說明)

    def add(level, item, msg):
        findings.append((level, item, msg))

    if not os.path.exists(path):
        add("ERROR", "檔案", f"找不到檔案：{path}")
        return findings, None

    xl = pd.ExcelFile(path)
    missing = [s for s in SHEETS if s not in xl.sheet_names]
    if missing:
        add("ERROR", "工作表", f"缺少工作表：{missing}")
        return findings, None

    tables = {s: pd.read_excel(path, sheet_name=s) for s in SHEETS}

    # 1. 鍵欄位存在、名字前後空白
    for s, df in tables.items():
        if key not in df.columns:
            add("ERROR", f"{s}", f"沒有鍵欄位「{key}」")
            continue
        n_space = int((df[key].astype(str) != df[key].astype(str).str.strip()).sum())
        if n_space:
            add("ERROR", f"{s}", f"{n_space} 個名字前後有空白，會造成對不上")
    if any(f[0] == "ERROR" for f in findings):
        return findings, None

    # 2. 重複鍵（會讓合併後列數膨脹）
    base = tables[SHEETS[0]]
    for s, df in tables.items():
        dup = df[df[key].duplicated(keep=False)][key].unique().tolist()
        if dup:
            naive = len(base.merge(df, on=key, how="inner"))
            add("ERROR", f"{s}", f"重複的{key}：{dup[:5]}（共 {len(dup)} 個）；"
                                 f"若繼續合併，列數會變成 {naive}，原本是 {len(base)}")

    # 3. 對不上的名字
    base_keys = set(base[key])
    for s in SHEETS[1:]:
        keys = set(tables[s][key])
        only_base, only_other = sorted(base_keys - keys), sorted(keys - base_keys)
        if only_base or only_other:
            add("ERROR", f"{SHEETS[0]} vs {s}",
                f"基本資料有、{s}沒有：{only_base[:5]}；{s}有、基本資料沒有：{only_other[:5]}")

    # 4. 有錯誤就停止，不合併
    if any(f[0] == "ERROR" for f in findings):
        add("STOP", "合併", "已停止：請先修正上述錯誤，再進行合併與分析（不產生任何圖表或模型）")
        return findings, None

    # 5. 合併並檢查列數
    merged = (tables[SHEETS[0]].merge(tables[SHEETS[1]], on=key, how="inner")
              .merge(tables[SHEETS[2]], on=key, how="inner"))
    if len(merged) != len(base):
        add("ERROR", "合併", f"合併後 {len(merged)} 列，應為 {len(base)} 列")
        return findings, None
    add("OK", "合併", f"合併後 {len(merged)} 列、{merged.shape[1]} 欄，與原始列數相同")

    # 6. 缺失值與數值合理性（警告，不停止，但必須記錄）
    na = merged.isna().sum()
    for col, n in na[na > 0].items():
        add("WARN", "缺失值", f"{col} 有 {n} 筆缺失，需在資料字典記錄處理規則")
    for col in ["進球", "助攻", "上場時間(m)", "身價"]:
        if col in merged.columns and (merged[col] < 0).any():
            add("ERROR", "數值", f"{col} 有負值")
    if "身價" in merged.columns and (merged["身價"] <= 0).any():
        add("ERROR", "數值", "身價有 0 或負值，無法取對數")
    return findings, merged


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("path")
    ap.add_argument("--key", default="球員")
    ap.add_argument("--out", default=None)
    a = ap.parse_args()

    findings, merged = run(a.path, a.key)
    print(f"檢查檔案：{a.path}")
    for lvl, item, msg in findings:
        print(f"[{lvl}] {item}：{msg}")
    n_err = sum(1 for f in findings if f[0] == "ERROR")
    print("結果：" + ("通過（可進行分析）" if n_err == 0 else f"未通過（{n_err} 項錯誤，已停止）"))
    if a.out:
        os.makedirs(os.path.dirname(a.out) or ".", exist_ok=True)
        pd.DataFrame(findings, columns=["level", "item", "message"]).to_csv(
            a.out, index=False, encoding="utf-8-sig")
    sys.exit(1 if n_err else 0)


if __name__ == "__main__":
    main()
