## ----quiz-library-------------------------------------------------------------
# 初回のみ実行する
# install.packages(c("ggplot2", "scatterplot3d", "kernlab", "rpart", "glmnet"))
# install.packages(c("caret", "recipes", "patchwork"))

library(ggplot2)
library(scatterplot3d)
library(kernlab)
library(caret)
library(recipes)
library(patchwork)


## ----quiz-read----------------------------------------------------------------
# 架空の学生の成績データ（期末試験は 0 = Fail、1 = Pass）
scores <- data.frame(
  id = 1:16,
  quiz1 = c(3, 8, 4, 5, 9, 2, 6, 4, 8, 9, 6, 7, 3, 6, 7, 9),
  quiz2 = c(4, 7, 7, 5, 9, 3, 9, 10, 3, 6, 4, 6, 6, 8, 2, 8),
  pass = factor(c(0, 1, 0, 0, 1, 0, 1, 1, 0, 1, 0, 1, 0, 1, 0, 1),
                labels = c("Fail", "Pass"))
)


## ----quiz-scatter, fig.show='hide'--------------------------------------------
# 合否ラベル（pass）ごとに散布図を出す
ggplot(scores, aes(x = quiz1, y = quiz2, color = pass, shape = pass)) +
  geom_point(size = 5) +
  theme_minimal()




## ----quiz-fit, include=FALSE--------------------------------------------------
student <- data.frame(quiz1=9.5, quiz2=3)

# 決定木（第7回）
tree <- rpart::rpart(pass ~ quiz1 + quiz2, data=scores, method="class",
                     minsplit=2, minbucket=1, cp=0, xval=0)

# ロジスティック回帰（第5回）。完全分離するのでL2正則化を加える
x <- as.matrix(scores[c("quiz1", "quiz2")])
logit <- glmnet::glmnet(x, scores$pass, family="binomial",
                        alpha=0, lambda=0.05, standardize=FALSE)

# 線形SVM（今回）
svm_fit <- ksvm(pass ~ quiz1 + quiz2, data=scores,
                      kernel="vanilladot", kpar=list(), C=10, scaled=FALSE, tol=1e-7)


## ----quiz-predict, include=FALSE----------------------------------------------
# 各モデルで合否を予測する
classify <- function(students) {
  prob <- predict(logit, newx=as.matrix(students[c("quiz1", "quiz2")]),
                  type="response")
  data.frame(
    決定木 = predict(tree, newdata=students, type="class"),
    ロジスティック回帰 = ifelse(as.numeric(prob) >= 0.5, "Pass", "Fail"),
    線形SVM = predict(svm_fit, newdata=students)
  )
}
print(classify(student))

# 背景を塗るために細かな格子を作り、各点で予測する
ticks <- seq(0, 10, by=0.05)
grid <- expand.grid(quiz1=ticks, quiz2=ticks)
pred <- classify(grid)
regions <- rbind(
  data.frame(grid, model="決定木", result=pred$決定木),
  data.frame(grid, model="ロジスティック回帰", result=pred$ロジスティック回帰),
  data.frame(grid, model="線形SVM", result=pred$線形SVM)
)
regions$model <- factor(regions$model, levels=names(pred))


## ----quiz-boundary, include=FALSE---------------------------------------------
# 背景と決定境界の上に、16人の成績とAさんの点を重ねる
draw_regions <- function(person) {
  ggplot(regions, aes(quiz1, quiz2)) +
    geom_raster(aes(fill=result)) +
    geom_contour(aes(z=as.numeric(result == "Pass")),
                 breaks=0.5, colour="#3B5668") +
    scale_fill_manual(values=c("Fail"="#FCE8E6", "Pass"="#DFF4F4"),
                      guide="none") +
    geom_point(data=scores, aes(colour=pass, shape=pass), size=2.5) +
    geom_point(data=person, shape=21, fill="#FFD438", size=2.45, stroke=0.55) +
    geom_text(data=person, label="A", nudge_x=-0.55, nudge_y=0.36,
              size=3, fontface="bold") +
    facet_wrap(~ model, nrow=1) +
    scale_x_continuous(breaks=seq(0, 10, 2)) +
    scale_y_continuous(breaks=seq(0, 10, 2)) +
    coord_fixed(xlim=c(-0.25, 10.25), ylim=c(-0.25, 10.25), expand=FALSE) +
    labs(x="quiz1", y="quiz2", colour="pass", shape="pass") +
    theme_minimal() + theme(legend.position="bottom", panel.spacing=unit(1.8, "lines"),
                            strip.text=element_text(size=16))
}
print(draw_regions(student))


## ----quiz-try, include=FALSE--------------------------------------------------
# Aさんは同じ位置に置いたまま、境界だけを動かす
for (cut in c(12, 12.8)) {
  print(ggplot(scores, aes(quiz1, quiz2)) +
          geom_point(aes(color=pass, shape=pass), size=3) +
          theme_minimal() +
          geom_point(data=student, color="gold", size=4) +
          geom_text(data=student, label="A", nudge_x=0.5) +
          geom_abline(intercept=cut, slope=-1) +
          ggtitle(paste("合計", cut, "点の線")))
}




## ----quiz-3d-data, fig.show='hide'--------------------------------------------
# 3次元の散布図で使う小テスト3の点数
scores$quiz3 <- c(3, 7, 4, 4, 8, 2, 7, 8, 3, 7, 4, 6, 4, 7, 3, 8)

# 3次元の散布図を描く
scatterplot3d(scores$quiz1, scores$quiz2, scores$quiz3,
              color = as.numeric(scores$pass),
              pch = ifelse(scores$pass == "Pass", 17, 16), xlab = "quiz1", ylab = "quiz2", zlab = "quiz3")




## ----quiz-totals--------------------------------------------------------------
total <- scores$quiz1 + scores$quiz2
max(total[scores$pass == "Fail"])
min(total[scores$pass == "Pass"])


## ----svm-margin-illustration, echo=FALSE, fig.width=6.3, fig.height=5.2, out.width="76%", fig.alt="不合格の3番と9番、合格の12番から合計12点の直線までの垂直距離はいずれも約0.71。"----
sv <- scores[sort(SVindex(svm_fit)), ]
delta <- (12 - sv$quiz1 - sv$quiz2) / 2
sv$xend <- sv$quiz1 + delta
sv$yend <- sv$quiz2 + delta
# 点から決定境界への垂線を3本描く
ink <- "#3B5668"
# 第1章と同じように、合否に応じて点と補助線を色分けする
guides <- unique(data.frame(pass = sv$pass, total = sv$quiz1 + sv$quiz2))
ggplot(scores, aes(quiz1, quiz2)) +
  annotate("polygon", x = c(0,0,12,12), y = c(11,13,1,-1), fill = "#DFEEF4", alpha = .7) +
  geom_abline(data = guides, aes(slope = -1, intercept = total, colour = pass),
              linetype = 2, linewidth = .55, show.legend = FALSE) +
  geom_abline(slope = -1, intercept = 12, colour = ink, linewidth = .85) +
  geom_segment(data = sv, aes(xend = xend, yend = yend, colour = pass),
               linewidth = 1.35, show.legend = FALSE) +
  geom_point(aes(colour = pass, shape = pass), size = 5) +
  geom_point(data = sv, shape = 1, size = 8.7, stroke = .8, colour = ink) +
  annotate("text", x = c(3.15, 7.15, 7.98), y = c(7, 3, 6),
           label = c("No.3","No.9","No.12"), size = 3.65, fontface = "bold") +
  annotate("segment", x = 1.65, y = 7.53, xend = 3.74, yend = 7.14, colour = ink, linewidth = .4) +
  annotate("text", x = .1, y = 7.85, label = "サポートベクトル",
           hjust = 0, size = 3.65, colour = ink) +
  annotate("segment", x = 3.65, y = 2.05, xend = 6.05, yend = 5.95, colour = ink, linewidth = .4) +
  annotate("text", x = 3.55, y = 1.72, label = "決定境界", size = 3.8, colour = ink) +
  annotate("segment", x = 9.4, y = 4.03, xend = 8.27, yend = 3.27, colour = ink, linewidth = .4) +
  annotate("text", x = 9.88, y = 4.56, label = "最大マージン\n距離  0.71",
           lineheight = 1.12, size = 3.55, colour = ink) +
  scale_x_continuous(breaks = seq(0, 10, 2)) +
  scale_y_continuous(breaks = seq(0, 10, 2)) +
  coord_equal(xlim = c(0, 11.1), ylim = c(0, 10.55), expand = FALSE) +
  theme_minimal()


## ----quiz-linear-svm----------------------------------------------------------
# 線形SVMで2回の小テストの点数（X）から期末試験の合否（y）を予測する
svm_fit <- ksvm(pass ~ quiz1 + quiz2, data = scores,
                kernel = "vanilladot", kpar = list(), C = 1000, scaled = FALSE)


## ----quiz-prediction----------------------------------------------------------
student <- data.frame(quiz1 = 9.5, quiz2 = 3)
predict(svm_fit, newdata = student)


## ----support-students---------------------------------------------------------
sort(scores$id[SVindex(svm_fit)])


## ----add-students-------------------------------------------------------------
# 17番と18番のデータ
student17 <- data.frame(id = 17, quiz1 = 5, quiz2 = 4, pass = "Pass")
student18 <- data.frame(id = 18, quiz1 = 7, quiz2 = 8, pass = "Fail")

# 18人分のデータにまとめる
mixed <- rbind(scores[, names(student17)], student17, student18)


## ----mixed-classes, echo=FALSE, fig.width=8.4, fig.height=4.45, fig.alt="左は16人、右は合格の17番と不合格の18番を加えた18人。合計12点の境界では17番と18番のスラックはともに4。"----
before <- "Before"
after <- "After"
both <- rbind(transform(mixed[1:16, ], panel = before), transform(mixed, panel = after))
both$panel <- factor(both$panel, levels = c(before, after))
added <- subset(both, id > 16)
# 前章の判別関数で、自分のクラスのマージンまでの不足を求める
added$y <- ifelse(added$pass == "Pass", 1, -1)
added$slack <- pmax(0, 1 - added$y * (added$quiz1 + added$quiz2 - 12))
added$shift <- added$y * added$slack / 2

region_grid <- expand.grid(quiz1 = seq(1, 10, length.out = 180),
                           quiz2 = seq(1, 10, length.out = 180),
                           panel = levels(both$panel))
region_grid$result <- ifelse(region_grid$quiz1 + region_grid$quiz2 >= 12, "Pass", "Fail")

ggplot(both, aes(quiz1, quiz2)) +
  geom_raster(data = region_grid, aes(quiz1, quiz2, fill = result),
              inherit.aes = FALSE, show.legend = FALSE) +
  scale_fill_manual(values = c(Fail = "#FCE8E6", Pass = "#DFF4F4")) +
  geom_abline(data = added, aes(slope = -1, intercept = 12 + y, colour = pass),
              linetype = 2, linewidth = .55, show.legend = FALSE) +
  geom_abline(slope = -1, intercept = 12, colour = "#3B5668", linewidth = .8) +
  geom_point(aes(colour = pass, shape = pass), size = 4.1) +
  geom_segment(data = added, aes(xend = quiz1 + shift, yend = quiz2 + shift),
               arrow = grid::arrow(length = grid::unit(2.6, "mm"), type = "closed"),
               colour = "#A36909", linewidth = .85) +
  geom_point(data = added, aes(colour = pass, shape = pass), size = 4.1,
             show.legend = FALSE) +
  geom_point(data = added, shape = 1, size = 7.8, colour = "#314958", stroke = .9) +
  geom_text(data = added, aes(label = paste0("No.", id)), nudge_y = ifelse(added$id == 17, -.85, .85),
            fontface = "bold", size = 3.7) +
  geom_text(data = added, aes(x = quiz1 - 0.55*y, y = quiz2 - 1.46*y,
                              label = paste("Slack =", slack)),
            colour = "#8D5500", size = 3.65, fontface = "bold") +
  facet_wrap(~panel, nrow = 1) +
  scale_x_continuous(breaks = seq(2,10,2)) +
  scale_y_continuous(breaks = seq(2,10,2)) +
  coord_equal(xlim = c(1,10), ylim = c(1,10)) +
  theme_minimal() +
  theme(strip.text = element_text(size = 13))




## ----soft-models, include=FALSE-----------------------------------------------
# 0.01から1まで対数目盛りで41通りのCを用意する
costs_quiz <- signif(10^seq(-2, 0, length.out = 41), 3)
fit_linear <- function(C) {
  ksvm(pass ~ quiz1 + quiz2, data = mixed, kernel = "vanilladot",
       kpar = list(), C = C, scaled = FALSE, tol = 1e-7)
}
fits <- lapply(costs_quiz, fit_linear)


## ----soft-weights, include=FALSE----------------------------------------------
# 各直線の係数とスラック変数を求める
geometry <- function(model) {
  w <- drop(crossprod(coef(model)[[1]], xmatrix(model)[[1]]))
  b <- -kernlab::b(model)
  score <- w[1]*mixed$quiz1 + w[2]*mixed$quiz2 + b
  y <- ifelse(mixed$pass == "Pass", 1, -1)
  xi <- pmax(0, 1 - y*score)
  data.frame(w1 = w[[1]], w2 = w[[2]], b = b, width = 1/sqrt(sum(w^2)),
             penalty = sum(w^2)/2, loss = sum(xi))
}
fit_stats <- data.frame(C = costs_quiz, do.call(rbind, lapply(fits, geometry)))
fit_stats$total <- with(fit_stats, penalty + C*loss)
round(fit_stats[c(1, 21, 41), ], 3)




## ----kernel-quiz-data, include=FALSE------------------------------------------
quiz <- mixed




## ----personality-data---------------------------------------------------------
# データを読み込む
personality <- read.csv("data/personality/train.csv", na.strings = "")

# 500人を無作為に抽出する
set.seed(2026)
personality <- personality[sample(nrow(personality), 500), ]

# 目的変数と2つの特徴量を選ぶ
personality <- personality[c("Personality", "Time_spent_Alone", "Friends_circle_size")]

# 目的変数を内向型・外向型の2水準の因子に変換する
personality$Personality <- factor(personality$Personality)


## ----personality-folds--------------------------------------------------------
rec <- recipe(Personality ~ ., data = personality) %>%
  # 欠損値を中央値で補う
  step_impute_median(all_numeric_predictors()) %>%
  # 数値を標準化する
  step_normalize(all_numeric_predictors()) %>%
  # 変動しない変数を除く
  step_zv(all_predictors())


## ----personality-split--------------------------------------------------------
# 5分割の交差検証サンプルを用意する
set.seed(2026)
folds <- createFolds(personality$Personality, k = 5, returnTrain = TRUE)
control <- trainControl(method = "cv", number = 5, index = folds)


## ----personality-candidates---------------------------------------------------
# カーネルとハイパーパラメーターの候補
kernels <- c("Linear", "Polynomial", "RBF", "Sigmoid")
costs <- c(0.1, 1, 10, 100)
gammas <- c(0.01, 0.1, 1, 10)
degrees <- c(2, 3, 4)


## ----personality-caret-model--------------------------------------------------
# 4種類のカーネルを同じ手順で使うための設定
svm_method <- getModelInfo("svmLinear", regex = FALSE)[[1]]

svm_method$fit <- function(x, y, wts, param, lev, last, classProbs, ...) {
  kernlab::ksvm(x = as.matrix(x), y = y, C = param$C, ...)
}

# カーネルを指定する。共通のCはksvm()に直接渡す
make_kernel <- function(k, g, d) {
  switch(k,
    Linear = vanilladot(),
    Polynomial = polydot(degree = d, scale = 0.1, offset = 1),
    RBF = rbfdot(sigma = g),
    Sigmoid = tanhdot(scale = 0.01, offset = 0))
}


## ----personality-cv-----------------------------------------------------------
cv_results <- data.frame()
best <- data.frame()

for (k in kernels) {
  for (c in costs) {
    for (g in gammas) {
      for (d in degrees) {
        # 同じ設定での学習を飛ばす
        if (k != "RBF" && g != gammas[1]) next
        if (k != "Polynomial" && d != degrees[1]) next

        # 同じ5分割で学習・評価する
        set.seed(2026)
        cv_model <- train(rec, data = personality, method = svm_method,
                          trControl = control, tuneGrid = data.frame(C = c),
                          metric = "Accuracy", kernel = make_kernel(k, g, d),
                          scaled = FALSE)

        # 設定と平均正解率を記録する
        cv_results <- rbind(cv_results, data.frame(
          kernel = k, C = c,
          gamma = if (k == "RBF") g else NA,
          degree = if (k == "Polynomial") d else NA,
          Accuracy = cv_model$results$Accuracy))
      }
    }
  }

  # このカーネルで平均正解率が最も高い設定を選ぶ
  choices <- subset(cv_results, kernel == k)
  best <- rbind(best, choices[which.max(choices$Accuracy), ])
}


## ----personality-best---------------------------------------------------------
# 保存されたカーネルごとのハイパーパラメーター
best


## ----personality-plot-data----------------------------------------------------
scatter <- ggplot(personality, aes(Time_spent_Alone, Friends_circle_size)) +
  geom_point(aes(colour = Personality, shape = Personality), alpha = 0.6, na.rm = TRUE) +
  scale_colour_manual(values = c("#008C92", "#CB4B45")) +
  labs(x = "Time alone (hours/day)", y = "Number of close friends",
       colour = NULL, shape = NULL) +
  theme_minimal()


## ----personality-plot---------------------------------------------------------
rec_fit <- prep(rec, training = personality)
train_data <- bake(rec_fit, new_data = NULL)

# 交差検証で選んだ設定で学習し直す
plot_svm <- function(k) {
  b <- subset(best, kernel == k)
  model <- ksvm(Personality ~ ., data = train_data, C = b$C,
                kernel = make_kernel(k, b$gamma, b$degree), scaled = FALSE)

  # 決定境界を描くため、0.1刻みの座標で決定関数の値を求める
  grid <- expand.grid(Time_spent_Alone = seq(0, 11, 0.1),
                      Friends_circle_size = seq(0, 15, 0.1))
  grid_x <- bake(rec_fit, new_data = grid)
  grid$score <- drop(predict(model, grid_x, type = "decision"))

  scatter + geom_contour(data = grid, aes(z = score), breaks = 0, colour = "grey20") +
    ggtitle(k)
}


## ----personality-boundaries, fig.width=8, fig.height=7, fig.alt="Observed time alone and number of close friends, with a fitted SVM decision boundary for each kernel."----
wrap_plots(plot_svm("Linear"), plot_svm("Polynomial"),
           plot_svm("RBF"), plot_svm("Sigmoid"),
           ncol = 2, guides = "collect", axes = "collect") &
  theme(legend.position = "bottom")

