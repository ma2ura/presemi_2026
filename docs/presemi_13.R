# tidyverseパッケージを読み込む
pacman::p_load(tidyverse, modelsummary, ggthemes)

# データを読み込む
df <- read_csv("data/ch10_fundamental_analysis.csv")

# データを確認
glimpse(df)


# 分析するための変数を作成
df <- df |>
  arrange(firm_id, year) |> # 企業ごとに年次で並び替え
  group_by(firm_id) |> # 企業ごとに分析
  mutate(# 新変数作成
    roa = operating_income / total_assets, # ROA
    roa_next = lead(roa), # 1年先のROA
    ocf_ta = ocf / total_assets,
    icf_ta = icf / total_assets,
    fcf_ta = fcf / total_assets
  ) |>
  ungroup() |>
  drop_na() # 欠損値を削除

glimpse(df)

summary(df)

# 回帰分析を行った結果をresultに格納
result <- lm(
  roa_next ~ ocf_ta + icf_ta + fcf_ta + sales ,
  data = df
)
# 回帰分析の結果を詳細にみる
summary(result)

# もっと回帰分析の結果を綺麗に表示させる
pacman::p_load(modelsummary)
modelsummary(list("Model 1" = result), output = "html")

# オプションを付けて綺麗な表にする。
modelsummary(
  list("Model" = result),
  output = "html",
  stars = c(`***` = 0.01, `**` = 0.05, `*` = 0.1),
  gof_omit = "AIC|BIC|Log|F|Deviance|RMSE"
)
