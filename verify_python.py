"""
verify_python.py  Python 獨立核對（對應 analysis.R 的最終模型 m3）

做三件事：
  1. 用 pandas 重新讀取並合併三份資料，檢查列數與重複名字
  2. 用 statsmodels 重跑最終迴歸模型 m3，與 R 的結果比對
  3. 把每一項檢查寫成測試表 output/python_verification.csv

使用方式（在專案資料夾執行）：
  pip install pandas openpyxl statsmodels numpy
  python verify_python.py
"""
import os
import sys
import numpy as np
import pandas as pd
import statsmodels.formula.api as smf

FILE = "data/球員身價分析報告_五大聯賽前鋒完整版.xlsx"
OUT = "output"
os.makedirs(OUT, exist_ok=True)

# ---- R（analysis.R）輸出的參考值，用來比對 ----
R_COEF = {
    "Intercept": -0.290231,
    "age_c": -0.046545,
    "I(age_c ** 2)": -0.012772,
    "contract_years": 0.114361,
    "goals": -0.001478,
    "assists": 0.021737,
    "minutes_k": 0.293750,
    "log_wiki": 1.035144,
    "league[T.Laliga]": -0.153755,
    "league[T.Ligue 1]": -0.067331,
    "league[T.Premier League]": 0.071362,
    "league[T.Serie A]": -0.018206,
    "I(log_wiki ** 2)": -0.085226,
}
R_R2, R_ADJ_R2 = 0.7001, 0.695
R_CV_RMSE = 0.823          # R 版為「全部預測合併後」的 RMSE
R_AGE_MEDIANS = {"≤24": 8.0, "25-29": 10.0, "≥30": 2.8}


def read_and_merge(path):
    tm = pd.read_excel(path, sheet_name="球員基本資料表").rename(columns={
        "球員": "player", "年齡": "age", "剩餘合約年限": "contract_years", "效力聯賽": "league"})
    fb = pd.read_excel(path, sheet_name="球員數據資料表").rename(columns={
        "球員": "player", "進球": "goals", "助攻": "assists",
        "上場時間(m)": "minutes", "身價": "value_m"})
    fb = fb.drop(columns=[c for c in fb.columns if c.startswith("欄")])
    wiki = pd.read_excel(path, sheet_name="商業價值分析表")
    wiki.columns = ["player", "wiki_views_10k"]
    return tm, fb, wiki


def check_unique(df, name):
    """名字重複會讓合併後列數變多，所以先擋下來。"""
    dup = df["player"].duplicated().sum()
    if dup > 0:
        raise ValueError(f"{name} 有 {dup} 個重複的球員名稱，合併會使列數膨脹")


def merge_three(tm, fb, wiki):
    for df, nm in [(tm, "tm"), (fb, "fb"), (wiki, "wiki")]:
        check_unique(df, nm)
    out = tm.merge(fb, on="player", how="inner").merge(wiki, on="player", how="inner")
    if len(out) != len(tm):
        raise ValueError(f"合併後列數 {len(out)} 與原始列數 {len(tm)} 不同")
    return out


def add_vars(df):
    d = df.copy()
    d["log_value"] = np.log(d["value_m"])
    d["log_wiki"] = np.log1p(d["wiki_views_10k"])
    d["age_c"] = d["age"] - d["age"].mean()
    d["minutes_k"] = d["minutes"] / 1000
    d["league"] = pd.Categorical(d["league"])      # 第一個字母序水準（Bundesliga）為基準
    d["age_group"] = pd.cut(d["age"], bins=[0, 24, 29, np.inf], labels=["≤24", "25-29", "≥30"])
    return d


M3 = ("log_value ~ age_c + I(age_c**2) + contract_years + goals + assists + "
      "minutes_k + log_wiki + league + I(log_wiki**2)")


def cv_rmse(formula, d, k=10, seed=123):
    """10 折交叉驗證，回傳「全部預測合併後」的 RMSE（與 analysis.R 同定義）。"""
    rng = np.random.default_rng(seed)
    folds = rng.permutation(np.tile(np.arange(k), int(np.ceil(len(d) / k)))[:len(d)])
    pred = np.zeros(len(d))
    for i in range(k):
        fit = smf.ols(formula, data=d[folds != i]).fit()
        pred[folds == i] = fit.predict(d[folds == i])
    return float(np.sqrt(np.mean((d["log_value"].to_numpy() - pred) ** 2)))


results = []


def record(tid, desc, expected, actual, ok, tol=""):
    results.append({"test_id": tid, "description": desc, "expected": expected,
                    "actual": actual, "tolerance": tol, "result": "PASS" if ok else "FAIL"})


# ------------------------------------------------------------------
# T01 合併：列數 = 721、沒有對不上的球員
# ------------------------------------------------------------------
tm, fb, wiki = read_and_merge(FILE)
merged = merge_three(tm, fb, wiki)
unmatched = len(set(tm.player) - set(fb.player)) + len(set(tm.player) - set(wiki.player))
record("T01", "合併後列數等於原始列數，且沒有對不上的球員",
       "721 列、0 位未配對", f"{len(merged)} 列、{unmatched} 位未配對",
       len(merged) == 721 and unmatched == 0)

# ------------------------------------------------------------------
# T02 失敗情境：重複名字必須被擋下（用合成資料）
# ------------------------------------------------------------------
tm_dup = pd.concat([tm, tm.iloc[[0]]], ignore_index=True)     # 多加一筆重複的 Kai Havertz
naive_rows = len(tm_dup.merge(fb, on="player", how="inner"))   # 若不檢查，列數會變 722
try:
    merge_three(tm_dup, fb, wiki)
    blocked = False
except ValueError:
    blocked = True
record("T02", "（合成資料）基本資料有重複球員名稱時，合併前檢查應報錯，不能默默讓列數變多",
       "報錯；若不檢查列數會變 722", f"報錯={blocked}；不檢查時列數={naive_rows}",
       blocked and naive_rows == 722)

# ------------------------------------------------------------------
# T03、T04 Python 重跑 m3，與 R 比對
# ------------------------------------------------------------------
d = add_vars(merged)
m3 = smf.ols(M3, data=d).fit()
diffs = {k: abs(m3.params[k] - v) for k, v in R_COEF.items()}
max_key = max(diffs, key=diffs.get)
record("T03", "Python 的 m3 迴歸係數與 R 一致（13 個係數）",
       "最大絕對差 < 0.0001", f"最大絕對差 = {diffs[max_key]:.2e}（{max_key}）",
       diffs[max_key] < 1e-4, "1e-4")
record("T04", "Python 的 R² 與調整後 R² 與 R 一致",
       f"R²={R_R2}, adj R²={R_ADJ_R2}",
       f"R²={m3.rsquared:.4f}, adj R²={m3.rsquared_adj:.4f}",
       abs(m3.rsquared - R_R2) < 5e-4 and abs(m3.rsquared_adj - R_ADJ_R2) < 5e-4, "0.0005")

# ------------------------------------------------------------------
# T05 年齡組身價中位數
# ------------------------------------------------------------------
med = d.groupby("age_group", observed=True)["value_m"].median().to_dict()
ok = all(abs(med[g] - v) < 1e-9 for g, v in R_AGE_MEDIANS.items())
record("T05", "年齡組身價中位數與 R 一致", "≤24=8.0, 25-29=10.0, ≥30=2.8",
       ", ".join(f"{g}={med[g]}" for g in ["≤24", "25-29", "≥30"]), ok)

# ------------------------------------------------------------------
# T06 邊界情境：上場時間 = 0 的球員不應造成缺失值
# ------------------------------------------------------------------
zero_min = int((d["minutes"] == 0).sum())
na_in_model = int(d[["log_value", "age_c", "contract_years", "goals", "assists",
                     "minutes_k", "log_wiki"]].isna().sum().sum())
zero_wiki_ok = bool(np.isfinite(d.loc[d["wiki_views_10k"] == 0, "log_wiki"]).all())
record("T06", "邊界情境：上場時間為 0、瀏覽量為 0 的球員，變數轉換後不產生缺失或無限值",
       "5 位上場 0 分鐘；模型欄位缺失值 0；log1p(0)=0",
       f"{zero_min} 位上場 0 分鐘；缺失值 {na_in_model}；log1p 有限={zero_wiki_ok}",
       zero_min == 5 and na_in_model == 0 and zero_wiki_ok)

# ------------------------------------------------------------------
# T07 交叉驗證 RMSE：兩種語言亂數不同，用容差比較
# ------------------------------------------------------------------
cv = cv_rmse(M3, d)
record("T07", "10 折交叉驗證 RMSE 與 R 相近（R 與 Python 亂數演算法不同，不要求分組完全相同）",
       f"約 {R_CV_RMSE}（±0.03）", f"{cv:.3f}", abs(cv - R_CV_RMSE) < 0.03, "0.03")

# ------------------------------------------------------------------
res = pd.DataFrame(results)
res.to_csv(os.path.join(OUT, "python_verification.csv"), index=False, encoding="utf-8-sig")
pd.set_option("display.max_colwidth", 80, "display.width", 200)
print(res[["test_id", "expected", "actual", "result"]].to_string(index=False))
n_fail = int((res["result"] == "FAIL").sum())
print(f"\n共 {len(res)} 項，通過 {len(res) - n_fail} 項，失敗 {n_fail} 項")
sys.exit(1 if n_fail else 0)
