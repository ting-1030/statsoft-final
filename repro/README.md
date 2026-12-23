# 重現說明 (Reproducibility)

完整重現步驟、環境需求、預期結果與獨立重跑紀錄請見根目錄之 [README.md](../README.md)。

- R 執行入口：`analysis.R`（環境鎖定：`renv.lock`）
- Python 獨立驗證：`verify_python.py`（套件需求：`requirements.txt`）
- AI Skill 合併檢查：`skills/merge-check/merge_check.py`
