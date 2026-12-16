csv_path <- "data/svm/lunch.csv"
if (!file.exists(csv_path)) csv_path <- file.choose()
lunch <- read.csv(csv_path)

# 0と1を二つのグループの名前に置き換える
lunch$sold_out <- factor(lunch$sold_out, levels=c(0, 1),
                         labels=c("残りあり", "完売"))
print(head(lunch))
print(table(lunch$sold_out))

# install.packages(c("ggplot2", "rpart", "glmnet", "e1071"))
library(ggplot2)
today <- data.frame(first=18, second=14)

# 20日分の実績と、今日の位置を同じ図に描く
sales_plot <- ggplot(lunch, aes(x=first, y=second)) +
  geom_point(aes(colour=sold_out, shape=sold_out), size=3) +
  geom_point(data=today, shape=23, fill="#FFCF44", size=4) +
  scale_colour_manual(values=c("#116A86", "#B64A0B")) +
  scale_shape_manual(values=c(16, 17)) +
  coord_fixed(xlim=c(5, 25), ylim=c(5, 25), expand=FALSE) +
  labs(x="前半15分（食）", y="後半15分（食）",
       colour="13時の結果", shape="13時の結果") +
  theme_bw() + theme(legend.position="bottom")
print(sales_plot)

print(sales_plot + geom_abline(intercept=32, slope=-1, linetype=2))

# 決定木
tree <- rpart::rpart(sold_out ~ first + second, data=lunch, method="class",
                     minsplit=2, minbucket=1, cp=0, xval=0)

# ロジスティック回帰（第3回のL2正則化を使う）
x <- as.matrix(lunch[c("first", "second")])
logit <- glmnet::glmnet(x, lunch$sold_out, family="binomial",
                        alpha=0, lambda=0.05, standardize=FALSE)

# 線形SVM
svm_fit <- e1071::svm(sold_out ~ first + second, data=lunch,
                      kernel="linear", cost=10, scale=FALSE, tolerance=1e-7)

# 入力した各行について三つのモデルの予測を求める
classify <- function(days) {
  prob <- predict(logit, newx=as.matrix(days[c("first", "second")]),
                  type="response")
  data.frame(
    決定木 = predict(tree, newdata=days, type="class"),
    ロジスティック回帰 = ifelse(as.numeric(prob) >= 0.5, "完売", "残りあり"),
    線形SVM = predict(svm_fit, newdata=days)
  )
}
print(classify(today))

# 5食から25食まで0.1刻みで、横と縦の全組み合わせを作る
ticks <- seq(5, 25, by=0.1)
grid <- expand.grid(first=ticks, second=ticks)
pred <- classify(grid)

# 各モデルの予測に座標を付けて縦に並べる
regions <- rbind(
  data.frame(grid, model="決定木", result=pred$決定木),
  data.frame(grid, model="ロジスティック回帰", result=pred$ロジスティック回帰),
  data.frame(grid, model="線形SVM", result=pred$線形SVM)
)
regions$model <- factor(regions$model, levels=names(pred))

# 背景と境界線を描き、実際の20日と今日の点を重ねる
draw_regions <- function(new_day) {
  ggplot(regions, aes(first, second)) +
    geom_raster(aes(fill=result)) +
    geom_contour(aes(z=as.numeric(result == "完売")),
                 breaks=0.5, colour="#3B5668") +
    scale_fill_manual(values=c("残りあり"="#DCEEF4", "完売"="#FCE9D5"),
                      guide="none") +
    geom_point(data=lunch, aes(colour=sold_out, shape=sold_out), size=2.5) +
    geom_point(data=new_day, shape=23, fill="#FFCF44", size=3.5) +
    scale_colour_manual(values=c("#116A86", "#B64A0B")) +
    scale_shape_manual(values=c(16, 17)) +
    facet_wrap(~ model, nrow=1) +
    coord_fixed(xlim=c(5, 25), ylim=c(5, 25), expand=FALSE) +
    labs(x="前半15分（食）", y="後半15分（食）",
         colour="13時の結果", shape="13時の結果") +
    theme_bw() + theme(legend.position="bottom", panel.spacing=unit(1.8, "lines"))
}
print(draw_regions(today))

another_day <- data.frame(first=18, second=10)
print(classify(another_day))
print(draw_regions(another_day))