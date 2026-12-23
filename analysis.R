# =====================================================================
# analysis.R  職業足球員市場身價之影響因素分析（最終版）
# 第 32 組 G32｜統計二 姜佳佑、林御庭、陳昶佑
#
# 使用方式：
#   1. 用 RStudio 開啟專案資料夾（File > Open Project，或 Session > Set Working Directory）
#   2. 確認 data/ 內有「球員身價分析報告_五大聯賽前鋒完整版.xlsx」
#   3. 整份 Source，或由上往下逐段執行
# 輸出：
#   data/clean/players_merged.csv   合併並清理後的資料
#   output/                         所有表格與圖
# =====================================================================


# ---------------------------------------------------------------------
# 0. 準備：套件、路徑、亂數種子
# ---------------------------------------------------------------------
required_pkgs <- c("readxl", "dplyr", "ggplot2", "car", "sandwich", "lmtest")
missing_pkgs  <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) {
  stop("請先安裝套件：install.packages(c(",
       paste0('"', missing_pkgs, '"', collapse = ", "), "))")
}

library(readxl)
library(dplyr)
library(ggplot2)
library(car)       # vif()
library(sandwich)  # 穩健標準誤
library(lmtest)    # coeftest()

file_path <- "data/球員身價分析報告_五大聯賽前鋒完整版.xlsx"
stopifnot(file.exists(file_path))

dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)
dir.create("output",     recursive = TRUE, showWarnings = FALSE)

set.seed(123)   # 所有隨機步驟（交叉驗證分組）都使用同一個種子

# 存圖函式：有 ragg 就用它（中文不會變方框），否則用預設
save_plot <- function(p, filename, w = 7, h = 5) {
  path <- file.path("output", filename)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(path, p, width = w, height = h, dpi = 150, device = ragg::agg_png)
  } else {
    ggsave(path, p, width = w, height = h, dpi = 150)
  }
}


# ---------------------------------------------------------------------
# 1. 讀取三份資料（三個來源）
#    球員基本資料表   -> Transfermarkt：年齡、合約年限、聯賽
#    球員數據資料表   -> FBref：進球、助攻、上場時間、身價
#    商業價值分析表   -> 維基百科：25/26 瀏覽量（萬次）
# ---------------------------------------------------------------------
tm <- read_excel(file_path, sheet = "球員基本資料表") %>%
  rename(player = 球員, age = 年齡,
         contract_years = 剩餘合約年限, league = 效力聯賽)

fb <- read_excel(file_path, sheet = "球員數據資料表") %>%
  select(-any_of("欄1")) %>%                      # 去掉全空欄位
  rename(player = 球員, goals = 進球, assists = 助攻,
         minutes = `上場時間(m)`, value_m = 身價)

wiki <- read_excel(file_path, sheet = "商業價值分析表") %>%
  rename(player = 球員, wiki_views_10k = `25/26維基百科瀏覽量（萬次）`)


# ---------------------------------------------------------------------
# 2. 合併前檢查 + 合併（用球員名字當連接鍵）
# ---------------------------------------------------------------------
# 名字重複會讓合併後的列數變多，所以先擋下來
stopifnot(!anyDuplicated(tm$player),
          !anyDuplicated(fb$player),
          !anyDuplicated(wiki$player))

n_tm_only_fb   <- nrow(anti_join(tm, fb,   by = "player"))
n_tm_only_wiki <- nrow(anti_join(tm, wiki, by = "player"))

df <- tm %>%
  inner_join(fb,   by = "player") %>%
  inner_join(wiki, by = "player")

# 合併後列數必須等於原本列數
stopifnot(nrow(df) == nrow(tm))

merge_log <- data.frame(
  item  = c("tm 列數", "fb 列數", "wiki 列數",
            "tm 有但 fb 沒有", "tm 有但 wiki 沒有", "合併後列數"),
  value = c(nrow(tm), nrow(fb), nrow(wiki),
            n_tm_only_fb, n_tm_only_wiki, nrow(df))
)
print(merge_log)
write.csv(merge_log, "output/merge_log.csv", row.names = FALSE, fileEncoding = "UTF-8")


# ---------------------------------------------------------------------
# 3. 清理與新增變數
# ---------------------------------------------------------------------
df <- df %>%
  mutate(
    league    = factor(league),
    log_value = log(value_m),                 # 身價右偏，取對數
    log_wiki  = log1p(wiki_views_10k),        # 瀏覽量有 0，用 log(1 + x)
    age_c     = age - mean(age),              # 年齡置中（降低 age 與 age^2 的共線性）
    minutes_k = minutes / 1000,               # 上場時間改以「千分鐘」為單位
    age_group = cut(age, breaks = c(0, 24, 29, Inf),
                    labels = c("≤24", "25-29", "≥30"))
  )

# 品質紀錄：缺失值與特殊值
cat("\n各欄缺失值：\n"); print(colSums(is.na(df)))
cat("\n上場時間為 0 的球員：\n")
print(df %>% filter(minutes == 0) %>% select(player, minutes, value_m))

# 建模用到的欄位不能有缺失
model_cols <- c("log_value", "age_c", "contract_years", "goals", "assists",
                "minutes_k", "log_wiki", "league")
stopifnot(!anyNA(df[model_cols]))

write.csv(df, "data/clean/players_merged.csv", row.names = FALSE, fileEncoding = "UTF-8")
d <- df   # 之後都用 d


# ---------------------------------------------------------------------
# 4. 敘述統計
# ---------------------------------------------------------------------
num_vars <- c("value_m", "age", "contract_years", "goals",
              "assists", "minutes", "wiki_views_10k")

desc <- data.frame(
  variable = num_vars,
  n      = sapply(d[num_vars], function(x) sum(!is.na(x))),
  mean   = sapply(d[num_vars], mean,   na.rm = TRUE),
  sd     = sapply(d[num_vars], sd,     na.rm = TRUE),
  median = sapply(d[num_vars], median, na.rm = TRUE),
  min    = sapply(d[num_vars], min,    na.rm = TRUE),
  max    = sapply(d[num_vars], max,    na.rm = TRUE),
  row.names = NULL
)
desc[, -1] <- round(desc[, -1], 2)
print(desc)
write.csv(desc, "output/table_descriptive.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("\n各聯賽人數：\n"); print(table(d$league))


# ---------------------------------------------------------------------
# 5. 相關係數（Pearson 與 Spearman）與散佈圖
#    有離群值，所以兩種都報
# ---------------------------------------------------------------------
cor_p <- round(cor(d[num_vars], use = "pairwise.complete.obs"), 3)
cor_s <- round(cor(d[num_vars], use = "pairwise.complete.obs", method = "spearman"), 3)
print(cor_p); print(cor_s)
write.csv(cor_p, "output/table_cor_pearson.csv",  fileEncoding = "UTF-8")
write.csv(cor_s, "output/table_cor_spearman.csv", fileEncoding = "UTF-8")

# 各變數與身價的相關，由大到小整理
cor_value <- data.frame(
  variable = setdiff(num_vars, "value_m"),
  pearson  = cor_p["value_m", setdiff(num_vars, "value_m")],
  spearman = cor_s["value_m", setdiff(num_vars, "value_m")],
  row.names = NULL
) %>% arrange(desc(abs(pearson)))
print(cor_value)
write.csv(cor_value, "output/table_cor_with_value.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 單一變數的檢定與 95% 信賴區間
print(cor.test(d$goals, d$value_m))
print(cor.test(d$wiki_views_10k, d$value_m))

# 散佈圖（身價用對數軸）
p_goals <- ggplot(d, aes(goals, value_m)) +
  geom_point(alpha = 0.4) + geom_smooth(method = "lm", formula = y ~ x) +
  scale_y_log10() +
  labs(x = "進球數", y = "身價（百萬歐元，對數軸）",
       title = paste0("進球數與身價（n = ", nrow(d), "）"))
save_plot(p_goals, "fig_goals_vs_value.png")

p_wiki <- ggplot(d, aes(wiki_views_10k + 0.01, value_m)) +
  geom_point(alpha = 0.4) + geom_smooth(method = "lm", formula = y ~ x) +
  scale_x_log10() + scale_y_log10() +
  labs(x = "維基百科瀏覽量（萬次，對數軸）", y = "身價（百萬歐元，對數軸）",
       title = paste0("維基瀏覽量與身價（n = ", nrow(d), "）"))
save_plot(p_wiki, "fig_wiki_vs_value.png")


# ---------------------------------------------------------------------
# 6. 年齡假設：分組比較
# ---------------------------------------------------------------------
age_tab <- d %>% group_by(age_group) %>%
  summarise(n = n(), median_value = median(value_m),
            mean_value = round(mean(value_m), 2), .groups = "drop")
print(age_tab)
write.csv(age_tab, "output/table_age_groups.csv", row.names = FALSE, fileEncoding = "UTF-8")

print(kruskal.test(value_m ~ age_group, data = d))
print(pairwise.wilcox.test(d$value_m, d$age_group, p.adjust.method = "holm"))

p_age <- ggplot(d, aes(age_group, value_m)) +
  geom_boxplot() + scale_y_log10() +
  labs(x = "年齡組", y = "身價（百萬歐元，對數軸）",
       title = paste0("年齡組與身價（n = ", nrow(d), "）"))
save_plot(p_age, "fig_age_group_boxplot.png")


# ---------------------------------------------------------------------
# 7. 迴歸模型與比較
#    m_base : 只放進球（基準）
#    m_perf : 進球 + 助攻 + 上場時間（只有場上表現）
#    m2     : 加入年齡（含平方）、合約年限、維基瀏覽量、聯賽
#    m3     : m2 再加「瀏覽量平方」→ 最終模型
# ---------------------------------------------------------------------
m_base <- lm(log_value ~ goals, data = d)
m_perf <- lm(log_value ~ goals + assists + minutes_k, data = d)
m2 <- lm(log_value ~ age_c + I(age_c^2) + contract_years + goals +
           assists + minutes_k + log_wiki + league, data = d)
m3 <- update(m2, . ~ . + I(log_wiki^2))

# 10 折交叉驗證：用沒參與擬合的資料算預測誤差（對數身價的 RMSE）
make_folds <- function(n, k = 10, seed = 123) {
  set.seed(seed); sample(rep(1:k, length.out = n))
}
cv_pred <- function(formula, data, k = 10, seed = 123) {
  folds <- make_folds(nrow(data), k, seed)
  p <- numeric(nrow(data))
  for (i in 1:k) {
    fit <- lm(formula, data = data[folds != i, ])
    p[folds == i] <- predict(fit, newdata = data[folds == i, ])
  }
  p
}
cv_rmse <- function(formula, data, k = 10, seed = 123) {
  p <- cv_pred(formula, data, k, seed)
  sqrt(mean((data$log_value - p)^2))
}

models <- list("基準：進球" = m_base, "場上表現" = m_perf,
               "m2 完整模型" = m2, "m3 加瀏覽量平方（最終）" = m3)
compare <- data.frame(
  model   = names(models),
  adj_R2  = sapply(models, function(m) summary(m)$adj.r.squared),
  AIC     = sapply(models, AIC),
  CV_RMSE = sapply(models, function(m) cv_rmse(formula(m), d)),
  row.names = NULL
)
compare[, -1] <- round(compare[, -1], 3)
print(compare)
write.csv(compare, "output/table_model_comparison.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 逐項移除：看哪個因素貢獻最大（以最終模型為基準）
m3_nowiki <- update(m3, . ~ . - log_wiki - I(log_wiki^2))
m3_noage  <- update(m3, . ~ . - age_c - I(age_c^2))
m3_nolg   <- update(m3, . ~ . - league)
abl_models <- list("最終模型" = m3, "移除維基瀏覽量" = m3_nowiki,
                   "移除年齡" = m3_noage, "移除聯賽" = m3_nolg)
ablation <- data.frame(
  model   = names(abl_models),
  adj_R2  = sapply(abl_models, function(m) summary(m)$adj.r.squared),
  CV_RMSE = sapply(abl_models, function(m) cv_rmse(formula(m), d)),
  row.names = NULL
)
ablation[, -1] <- round(ablation[, -1], 3)
print(ablation)
write.csv(ablation, "output/table_ablation.csv", row.names = FALSE, fileEncoding = "UTF-8")


# ---------------------------------------------------------------------
# 8. 最終模型 m3：係數、檢定、診斷
# ---------------------------------------------------------------------
cat("\n===== 最終模型 m3 摘要 =====\n"); print(summary(m3))

# 殘差有輕微異質變異，所以同時報告穩健標準誤（HC3）
rb <- coeftest(m3, vcov = vcovHC(m3, type = "HC3"))
final_tab <- data.frame(term = rownames(rb), estimate = rb[, 1],
                        se_robust = rb[, 2], t = rb[, 3], p = rb[, 4],
                        row.names = NULL)
print(final_tab)
write.csv(final_tab, "output/table_final_model.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 共線性（age 與 age^2、log_wiki 與其平方的 VIF 偏高是多項式造成的，可忽略）
print(vif(m3))

# 聯賽整體是否有貢獻
print(anova(update(m3, . ~ . - league), m3))

# 身價高峰年齡、瀏覽量轉折點
b3 <- coef(m3)
peak_age <- mean(d$age) - b3["age_c"] / (2 * b3["I(age_c^2)"])
turn_wiki <- -b3["log_wiki"] / (2 * b3["I(log_wiki^2)"])
cat(sprintf("\n身價高峰年齡約 %.1f 歲\n", peak_age))
cat(sprintf("瀏覽量轉折點：log(1+x) = %.2f，約 %.0f 萬次\n", turn_wiki, exp(turn_wiki) - 1))

# 診斷圖與影響點
png("output/fig_diagnostics.png", width = 1000, height = 800, res = 120)
par(mfrow = c(2, 2)); plot(m3); par(mfrow = c(1, 1))
dev.off()
cd <- cooks.distance(m3)
cat("\nCook's distance 最大值：", round(max(cd), 4), "（小於 0.5 表示沒有強影響點）\n")


# ---------------------------------------------------------------------
# 9. 預測身價與候選名單（用交叉驗證預測值，不用參與擬合的資料）
#    預測身價 = exp(預測的對數身價)，是「中位數」估計
# ---------------------------------------------------------------------
d$cv_pred  <- cv_pred(formula(m3), d)
d$cv_resid <- d$log_value - d$cv_pred

# 校準：實際 vs 預測的斜率，理想是 1
print(coef(lm(log_value ~ cv_pred, data = d)))

s <- sd(d$cv_resid)
d_pred <- d %>% mutate(
  pred_value = exp(cv_pred),
  gap_m = pred_value - value_m,          # 正值：模型預測高於市場身價
  flag = case_when(cv_resid >  1.96 * s ~ "高於模型",
                   cv_resid < -1.96 * s ~ "低於模型",
                   TRUE ~ "區間內")
)
print(table(d_pred$flag))

# 候選名單：身價低於模型、上場夠多、金額差距有意義
candidates <- d_pred %>%
  filter(flag == "低於模型", minutes >= 1000, gap_m >= 2) %>%
  arrange(desc(gap_m)) %>%
  select(player, league, age, minutes, value_m, pred_value, gap_m)
print(candidates)
write.csv(candidates, "output/table_candidates_below_model.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 市場身價高於模型的球員
above <- d_pred %>% filter(flag == "高於模型") %>% arrange(gap_m) %>%
  select(player, league, age, minutes, value_m, pred_value, gap_m)
print(above)
write.csv(above, "output/table_above_model.csv", row.names = FALSE, fileEncoding = "UTF-8")

write.csv(d_pred %>% filter(flag != "區間內"), "output/flagged_players.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 實際 vs 預測 圖
p_pred <- ggplot(d_pred, aes(pred_value, value_m, colour = flag)) +
  geom_point(alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = 2) +
  scale_x_log10() + scale_y_log10() +
  labs(x = "模型預測身價（百萬歐元，交叉驗證）", y = "實際身價（百萬歐元）",
       colour = "", title = paste0("實際身價與預測身價（n = ", nrow(d_pred), "）"))
save_plot(p_pred, "fig_actual_vs_cvpred.png")


# ---------------------------------------------------------------------
# 10. 保存執行環境（可重現）
# ---------------------------------------------------------------------
writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")
cat("\n完成。結果在 output/，清理後資料在 data/clean/\n")
