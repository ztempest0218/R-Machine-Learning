# Rによる機械学習 — 勾配ブースティングとXGBoost
# Last Updated: 2026-11-22
# リポジトリのルートを作業ディレクトリとして実行する

# データの準備
# 初回のみ実行する
# install.packages(c("xgboost", "recipes", "caret", "gmodels", "yardstick"))
library(xgboost)
library(recipes)
library(caret)
library(gmodels)

# データを読み込み、使う変数を選ぶ
passengers <- read.csv("data/titanic/train.csv", na.strings = c("", "NA"))
passengers <- passengers[c("Survived", "Sex", "Pclass", "Age",
                           "Fare", "SibSp", "Parch", "Embarked")]

# 列名を小文字に統一する
names(passengers) <- tolower(names(passengers))

# 目的変数とカテゴリ変数を因子にする
passengers$survived <- factor(passengers$survived, levels = c(0, 1),
                              labels = c("Lost", "Survived"))
passengers$pclass <- factor(passengers$pclass, levels = 1:3)
passengers$sex <- factor(passengers$sex)
passengers$embarked <- factor(passengers$embarked, levels = c("C", "Q", "S"))

# 生存予測に使う特徴量を指定する
predictors <- c("sex", "pclass", "age", "fare", "sibsp", "parch", "embarked")

# 前回と同じデータ分割を使う
set.seed(2026)
train_id <- sample(seq_len(nrow(passengers)), size = floor(0.8 * nrow(passengers)))
ship_train <- passengers[train_id, ]
ship_validation <- passengers[-train_id, ]

# 学習データの中央値と最頻値で欠損値を補う
rec <- recipe(survived ~ ., data = ship_train) %>%
  step_impute_median(all_numeric_predictors()) %>%
  step_impute_mode(all_nominal_predictors()) %>%
  prep(training = ship_train)

ship_train_imputed <- bake(rec, new_data = ship_train)
ship_validation_imputed <- bake(rec, new_data = ship_validation)

# XGBoostでモデルを学習
# 特徴量Xとラベルy
train_features <- ship_train_imputed[, predictors]
train_label <- ship_train_imputed$survived

initial_model <- xgboost(
  x = train_features,   # 特徴量
  y = train_label,      # 正解ラベル（死亡・生存）
  learning_rate = 0.2,  # 学習率
  max_depth = 3,        # 木の深さの上限
  nrounds = 10,         # 木の本数
  base_score = 0.5      # 初期生存確率
)

# 検証データで初期モデルを評価
# 検証データを予測する
validation_features <- ship_validation_imputed[, predictors]
initial_prediction <- predict(initial_model, validation_features, type = "class")
actual <- ship_validation$survived

# 混同行列
CrossTable(actual, initial_prediction,
           dnn = c("Actual", "Predicted"),
           prop.r = TRUE, prop.c = FALSE, prop.t = FALSE, prop.chisq = FALSE)

# 正解率
mean(initial_prediction == actual)

# 交差検証の準備
# 各分割で学習する補完ルール
cv_recipe <- recipe(survived ~ ., data = ship_train) %>%
  step_impute_median(all_numeric_predictors()) %>%
  step_impute_mode(all_nominal_predictors()) %>%
  step_dummy(all_nominal_predictors())  # caretのxgbTree用にカテゴリ変数を数値列にする

# 比較するすべての設定で同じ5分割を使う
set.seed(2026)
cv_folds <- createFolds(ship_train$survived, k = 5, returnTrain = TRUE)

# 対数損失で設定を比べる
cv_control <- trainControl(method = "cv", number = 5, index = cv_folds,
                           classProbs = TRUE, summaryFunction = mnLogLoss)

# ハイパーパラメーターの比較
# 比較するハイパーパラメーターの候補
trees <- c(10, 25, 50, 100, 200)  # 木の本数
depths <- c(1, 3)                 # 木の深さ
eta <- c(0.05, 0.20)              # 学習率
lambda <- c(0, 1)                 # L2正則化の強さ
alpha <- c(0, 1)                  # L1正則化の強さ

cv_results <- data.frame()

# 5つのハイパーパラメーターの組み合わせを順に試す
for (t in trees) {
  for (d in depths) {
    for (e in eta) {
      for (l in lambda) {
        for (a in alpha) {
          # 今回の候補と固定するパラメーター
          settings <- data.frame(
            nrounds = t,          # 木の本数
            max_depth = d,        # 木の深さ
            eta = e,              # 学習率
            lambda = l,           # L2正則化の強さ
            alpha = a,            # L1正則化の強さ
            gamma = 0,            # 分岐に必要な最小利得
            colsample_bytree = 1, # 特徴量の抽出割合
            min_child_weight = 1, # 子ノードの曲率合計の下限
            subsample = 1         # データの抽出割合
          )
          # 5分割交差検証で対数損失を求める
          set.seed(2026)
          cv_model <- train(cv_recipe, data = ship_train, method = "xgbTree",
                            trControl = cv_control, tuneGrid = settings,
                            metric = "logLoss", maximize = FALSE)
          # 結果を記録する
          cv_results <- rbind(cv_results, cv_model$results)
        }
      }
    }
  }
}
cv_results
best_cv <- cv_results[which.min(cv_results$logLoss), names(settings)]
best_cv

# 選んだ設定で予測
# 選んだ設定でモデルを学習する
set.seed(2026)
cv_xgboost <- train(cv_recipe, data = ship_train, method = "xgbTree",
                    trControl = cv_control, tuneGrid = best_cv,
                    metric = "logLoss", maximize = FALSE)

# 検証データを予測する
cv_pred <- predict(cv_xgboost, newdata = ship_validation)

# 正解率
mean(cv_pred == actual)

# 混同行列
CrossTable(actual, cv_pred,
           dnn = c("Actual", "Predicted"),
           prop.r = TRUE, prop.c = FALSE, prop.t = FALSE, prop.chisq = FALSE)

