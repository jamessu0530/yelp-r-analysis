# =====================================================================
# Yelp 餐廳資料集 - 資料分析與預測專題
# 對應課堂內容：summary() / cor() / ggplot() / lm() / predict()
#                rpart() / table()
# =====================================================================
# 作者：你的名字
# 資料來源：Yelp restaurant dataset (cleaned_yelp_restaurants.csv)
# =====================================================================


# ---------------------------------------------------------------------
# 【步驟 0】安裝並載入需要用到的套件
# ---------------------------------------------------------------------
# 如果還沒安裝過，先把下面那行的「#」拿掉執行一次即可
# install.packages(c("ggplot2", "rpart", "rpart.plot", "dplyr", "readr"))

library(ggplot2)      # 畫圖
library(rpart)        # 決策樹模型
library(rpart.plot)   # 決策樹視覺化
library(dplyr)        # 資料處理（select、filter、mutate ...）
library(readr)        # 讀取 CSV 更快、更穩定


# ---------------------------------------------------------------------
# 【步驟 1】讀取 CSV 資料
# ---------------------------------------------------------------------
# 如果你的檔案放在「工作目錄」裡，可以直接用檔名讀取
# 用 setwd() 設定工作目錄，或在 RStudio 右上角 Session > Set Working Directory
# setwd("C:/Users/你的名字/Desktop/rstudio")   # Windows 範例
# setwd("/Users/jamessu/Desktop/大三下/rstudio") # Mac 範例

yelp <- read.csv("cleaned_yelp_restaurants.csv",
                 stringsAsFactors = FALSE,   # 字串先不要自動轉成 factor
                 encoding = "UTF-8")         # 防止中文亂碼

# 也可以用 readr 套件讀（速度比較快）：
# yelp <- read_csv("cleaned_yelp_restaurants.csv")


# ---------------------------------------------------------------------
# 【步驟 2】用 str() / head() / summary() 初步認識資料
# ---------------------------------------------------------------------

# str()：顯示每個欄位的型態（數值、字串、factor...）和前幾筆值
str(yelp)

# head()：看前 6 筆資料，確認讀進來的內容對不對
head(yelp)

# tail()：看最後 6 筆（可有可無）
tail(yelp)

# summary()：對數值欄位給出最小值、Q1、中位數、平均、Q3、最大值
#            對類別欄位給出長度等基本資訊
summary(yelp)

# 看看資料總筆數與欄位數
dim(yelp)        # 回傳：c(資料筆數, 欄位數)
nrow(yelp)       # 資料筆數
ncol(yelp)       # 欄位數
colnames(yelp)   # 所有欄位名稱


# ---------------------------------------------------------------------
# 【步驟 3】檢查 NA 遺漏值
# ---------------------------------------------------------------------

# 整份資料總共有幾個 NA
sum(is.na(yelp))

# 每個欄位各有幾個 NA（最常用！）
colSums(is.na(yelp))

# 如果 WiFi_Status 是用字串 "No Info" 代表遺漏，要另外處理
table(yelp$WiFi_Status)   # 先看 WiFi_Status 的各種值有哪些

# 把 "No Info" 視為遺漏值並移除（或保留，看你的分析目的）
yelp$WiFi_Status[yelp$WiFi_Status == "No Info"] <- NA

# 把 stars 或 review_count 為 NA 的列刪掉（這兩個欄位之後要做模型）
yelp_clean <- yelp[!is.na(yelp$stars) & !is.na(yelp$review_count), ]

# 確認清理後的筆數
nrow(yelp_clean)


# ---------------------------------------------------------------------
# 【步驟 4】相關性分析：cor()
# ---------------------------------------------------------------------
# cor() 只能用在「數值型」欄位
# 我們看 stars（評價星等）和 review_count（評論數）是否有相關

cor(yelp_clean$stars, yelp_clean$review_count)
# 結果在 -1 ~ 1 之間：
#   接近  1：正相關（一個變大，另一個也變大）
#   接近 -1：負相關（一個變大，另一個變小）
#   接近  0：幾乎沒有線性關係

# 也可以一次算多個數值欄位的相關矩陣
cor(yelp_clean[, c("stars", "review_count")])


# ---------------------------------------------------------------------
# 【步驟 5】用 ggplot2 畫圖
# ---------------------------------------------------------------------

# (1) stars 的分布長條圖
ggplot(yelp_clean, aes(x = stars)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Yelp 餐廳星等分布",
       x = "星等 (stars)",
       y = "餐廳數量") +
  theme_minimal()

# (2) review_count 的直方圖（評論數通常極度偏態，用 log 比較好看）
ggplot(yelp_clean, aes(x = review_count)) +
  geom_histogram(bins = 50, fill = "tomato", color = "white") +
  scale_x_log10() +                       # 取對數讓資料比較均勻
  labs(title = "評論數分布（取 log10）",
       x = "review_count (log10)",
       y = "餐廳數量") +
  theme_minimal()

# (3) stars 與 review_count 的散佈圖 + 線性趨勢線
ggplot(yelp_clean, aes(x = review_count, y = stars)) +
  geom_point(alpha = 0.3, color = "gray40") +
  geom_smooth(method = "lm", color = "blue") +   # 加上 lm 的趨勢線
  scale_x_log10() +
  labs(title = "評論數 vs 星等",
       x = "review_count (log10)",
       y = "stars") +
  theme_minimal()

# (4) 各州（state）的餐廳數量 Top 10
top_states <- yelp_clean %>%
  count(state, sort = TRUE) %>%
  slice_head(n = 10)

ggplot(top_states, aes(x = reorder(state, n), y = n)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +                          # 翻轉成橫向長條圖
  labs(title = "餐廳數量最多的 10 個州",
       x = "州 (state)", y = "餐廳數量") +
  theme_minimal()


# ---------------------------------------------------------------------
# 【步驟 6】線性回歸模型：lm()
# ---------------------------------------------------------------------
# 問題：能不能用 review_count 來預測 stars？
# 公式寫法：  目標變數 ~ 解釋變數

model_lm <- lm(stars ~ review_count, data = yelp_clean)

# 看模型摘要：截距、斜率、p-value、R-squared 等
summary(model_lm)
# Coefficients 那一行：
#   Estimate = 斜率（每增加 1 個 review，stars 預期變動多少）
#   Pr(>|t|) = p-value，小於 0.05 通常代表顯著
# R-squared：模型解釋了多少變異（越接近 1 越好）


# ---------------------------------------------------------------------
# 【步驟 7】用 predict() 做預測
# ---------------------------------------------------------------------
# 隨便造幾筆「新資料」來丟給模型預測
new_data <- data.frame(review_count = c(10, 100, 500, 1000))

pred_stars <- predict(model_lm, newdata = new_data)
pred_stars

# 把預測結果跟原資料合在一起看
cbind(new_data, predicted_stars = round(pred_stars, 2))


# ---------------------------------------------------------------------
# 【步驟 8】建立分類欄位：stars >= 4 為 "High"，否則為 "Low"
# ---------------------------------------------------------------------

yelp_clean$rating_class <- ifelse(yelp_clean$stars >= 4, "High", "Low")

# 轉成 factor，rpart 比較喜歡這個型態
yelp_clean$rating_class <- as.factor(yelp_clean$rating_class)

# 看看 High / Low 各有幾筆
table(yelp_clean$rating_class)
prop.table(table(yelp_clean$rating_class))   # 看比例


# ---------------------------------------------------------------------
# 【步驟 9】切割 train / test 資料集（70% 訓練、30% 測試）
# ---------------------------------------------------------------------

set.seed(123)   # 固定亂數種子，讓每次切出來的結果一樣（方便重現）

n <- nrow(yelp_clean)
train_index <- sample(seq_len(n), size = round(0.7 * n))

train_data <- yelp_clean[train_index, ]
test_data  <- yelp_clean[-train_index, ]

# 確認切割後的筆數
nrow(train_data)
nrow(test_data)


# ---------------------------------------------------------------------
# 【步驟 10】用 rpart 建立決策樹
# ---------------------------------------------------------------------
# 用 review_count 和 WiFi_Status 來預測 rating_class

tree_model <- rpart(
  rating_class ~ review_count + WiFi_Status,
  data   = train_data,
  method = "class",            # 分類樹（如果要回歸樹寫 "anova"）
  control = rpart.control(cp = 0.005)   # cp 越小，樹越複雜
)

# 印出文字版的樹結構
print(tree_model)

# 看每個節點的分裂細節
summary(tree_model)


# ---------------------------------------------------------------------
# 【步驟 11】視覺化決策樹
# ---------------------------------------------------------------------

rpart.plot(tree_model,
           type  = 2,           # 節點顯示樣式
           extra = 104,         # 顯示機率與資料比例
           fallen.leaves = TRUE,
           main = "決策樹：預測餐廳是 High 還是 Low")


# ---------------------------------------------------------------------
# 【步驟 12】用測試集做預測，計算 confusion matrix 與 accuracy
# ---------------------------------------------------------------------

# 在測試集上預測類別
pred_class <- predict(tree_model, newdata = test_data, type = "class")

# 混淆矩陣（confusion matrix）
# 列：實際值；欄：預測值
cm <- table(實際 = test_data$rating_class,
            預測 = pred_class)
print(cm)

# 計算正確率 accuracy = (對角線總和) / (全部)
accuracy <- sum(diag(cm)) / sum(cm)
cat("模型準確率 Accuracy =", round(accuracy * 100, 2), "%\n")


# ---------------------------------------------------------------------
# 【步驟 13】（加分）小結與延伸方向
# ---------------------------------------------------------------------
# 1. 從 lm() 結果可以看 review_count 是否顯著影響 stars
# 2. 從 cor() 可以看兩個數值欄位的線性關聯強度
# 3. 從決策樹可以看哪一個變數是「最重要」的分裂依據
# 4. 想提升 accuracy 可以：
#    - 加更多解釋變數（categories、city、state）
#    - 試試看 randomForest（library(randomForest)）
#    - 處理類別不平衡（High / Low 比例差很多時）
# =====================================================================
