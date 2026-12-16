# install.packages("scatterplot3d")  # 初回のみ
library(ggplot2)
library(scatterplot3d)

# 架空の学生の成績データ（期末試験は 0 = Fail、1 = Pass）
scores <- data.frame(
  id = 1:16,
  quiz1 = c(3, 8, 4, 5, 9, 2, 6, 4, 8, 9, 6, 7, 3, 6, 7, 9),
  quiz2 = c(4, 7, 7, 5, 9, 3, 9, 10, 3, 6, 4, 6, 6, 8, 2, 8),
  pass = factor(c(0, 1, 0, 0, 1, 0, 1, 1, 0, 1, 0, 1, 0, 1, 0, 1),
                labels = c("Fail", "Pass"))
)

# 合否ラベル（pass）ごとに散布図を出す
ggplot(scores, aes(x = quiz1, y = quiz2, color = pass, shape = pass)) +
  geom_point(size = 5) +
  theme_minimal()

# 初回のみ install.packages(c("rpart", "glmnet", "e1071"))
student <- data.frame(quiz1=9.5, quiz2=3)

# 決定木（第7回）
tree <- rpart::rpart(pass ~ quiz1 + quiz2, data=scores, method="class",
                     minsplit=2, minbucket=1, cp=0, xval=0)

# ロジスティック回帰（第5回）。完全分離するのでL2正則化を加える
x <- as.matrix(scores[c("quiz1", "quiz2")])
logit <- glmnet::glmnet(x, scores$pass, family="binomial",
                        alpha=0, lambda=0.05, standardize=FALSE)

# 線形SVM（今回）
svm_fit <- e1071::svm(pass ~ quiz1 + quiz2, data=scores,
                      kernel="linear", cost=10, scale=FALSE, tolerance=1e-7)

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

# 背景と決定境界の上に、16人の成績とAさんの点を重ねる
draw_regions <- function(person) {
  ggplot(regions, aes(quiz1, quiz2)) +
    geom_raster(aes(fill=result)) +
    geom_contour(aes(z=as.numeric(result == "Pass")),
                 breaks=0.5, colour="#3B5668") +
    scale_fill_manual(values=c("Fail"="#DCEEF4", "Pass"="#FCE9D5"),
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
