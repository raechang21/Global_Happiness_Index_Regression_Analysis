# ==========================================
# 統計專案：從國家角度分析幸福指數與各變數之關係
# ==========================================

# 匯入套件
library(tidyverse)
library(MASS)
library(car)
library(knitr)

# ================================================================================================================
# 第零階段：資料匯入
cat("\n=========================================\n")
cat("      Phase 0: 資料匯入與分類\n")

# 讀取 CSV 大表
df <- read_csv("World_Happiness_Index.csv")

# =================================================================================================================
# 第一階段: 未開發國家 (Least Developed) 
cat("\n=========================================\n")
cat("      Phase 1: 未開發國家分析與排除評估\n")

# ------------------------------------------------------------------------------------------------------------------
# 0. 將資料集分割出未開發國家

df_least <- df %>% filter(Category == "Least")

# ------------------------------------------------------------------------------------------------------------------
# 1. 建立全變數模型 (Full Model) 與空模型（Null Model）為後續進行模型建立使用

model_least_full <- lm(Happiness_Index ~ Salaries + Working_Hours + Tertiary_Rate + 
                         Population + GDP_per_capita + Life_Expectancy, 
                       data = df_least)
model_least_null <- lm(Happiness_Index ~ 1, data = df_least)

cat("初步探索全變數模型探索\n")
summary(model_least_full)
cat("此處可發現雖然 R-square 數值大於 0.3，但各變數的 P-value 皆極大，顯示潛在的共線性或相互干擾。\n")

# ------------------------------------------------------------------------------------------------------------------
# 2. 判斷共線性 (VIF & Correlation Matrix)

cat("\n自變數相關係數矩陣\n\n")
# A. 自變數相關係數矩陣（僅選取自變數）
df_least_x <- df_least %>% dplyr::select(where(is.numeric), -Happiness_Index)
# 計算並印出相關係數矩陣
cor_matrix_least <- cor(df_least_x)
print(round(cor_matrix_least, 2))

cat("\n進行高度相關變數對 (|r| > 0.6) 之 VIF 檢定\n\n")

# B. 將矩陣轉為長表格以進行條件篩選
cor_least_df <- as.data.frame(as.table(cor_matrix_least)) %>%
  filter(Var1 != Var2) %>% # 排除對角線 (自己與自己的相關 r=1)
  filter(as.character(Var1) < as.character(Var2)) %>% # 排除重複配對 (保留 A-B, 排除 B-A)
  filter(abs(Freq) > 0.6) %>% # 核心條件：篩選絕對值大於 0.6 者
  arrange(desc(abs(Freq)))

if(nrow(cor_least_df) > 0) {
  colnames(cor_least_df) <- c("變數 1", "變數 2", "相關係數") # 幫表格重新命名
  vif_list <- numeric(nrow(cor_least_df))# 建立一個空的向量，用來暫存等一下算出來的 VIF 值
  
# C. 利用 For 迴圈計算 VIF，並存入向量中
  for(i in 1:nrow(cor_least_df)) {
    var1 <- as.character(cor_least_df$`變數 1`[i])
    var2 <- as.character(cor_least_df$`變數 2`[i])
    formula_bivariate <- as.formula(paste("Happiness_Index ~", var1, "+", var2)) # 動態生成迴歸方程式字串
    vif_values <- vif(lm(formula_bivariate, data = df_least)) # 建立區域模型並計算 VIF，提取第一個數值並四捨五入至小數點後兩位
    vif_list[i] <- round(vif_values[1], 2)
  }
  
# D. 將計算出的 VIF 向量作為新欄位加入表格中，並統一小數點格式（兩位小數點）
  cor_least_df$VIF <- vif_list
  cor_least_df$`相關係數` <- round(cor_least_df$`相關係數`, 2)
  print(kable(cor_least_df, align = "c", format = "markdown")) # 直接印出最終整理好的完整表格
  
  cat("\n[結論]: 經雙變數 VIF 檢定，若上述 VIF 數值均未大於 10，則排除成對共線性 (Pairwise Collinearity) 之疑慮。\n")
  
} else {
  cat("未發現絕對值大於 0.6 的變數配對，無需進行雙變數 VIF 檢定。\n")
}

# ------------------------------------------------------------------------------------------------------------------
# 3. Model Building

# A. 獨立執行三種 Model Building
# 以 AIC 為準則，上限為全變數模型
model_least_fwd <- stepAIC(model_least_null, 
                         direction = "forward", 
                         scope = list(lower = model_least_null, upper = model_least_full),
                         trace = FALSE)
model_least_both <- stepAIC(model_least_null,
                          direction = "both",
                          scope = list(lower = model_least_null, upper = model_least_full),
                          trace = FALSE)
model_least_bwd <- stepAIC(model_least_full,
                         direction = "backward",
                         trace = FALSE)

# B. 提取各模型篩選出的變數名稱
vars_least_both <- attr(terms(model_least_both), "term.labels")
vars_least_bwd <- attr(terms(model_least_bwd), "term.labels")
vars_least_fwd <- attr(terms(model_least_fwd), "term.labels")
cat("\n[結果摘要]\n")
cat("未開發國家 - Stepwise Regression 變數清單: ", paste(vars_least_both, collapse = ", "), "\n")
cat("未開發國家 - Backward Elimination 變數清單: ", paste(vars_least_bwd, collapse = ", "), "\n")
cat("未開發國家 - Forward Elimination 變數清單: ", paste(vars_least_fwd, collapse = ", "), "\n\n")
cat("由上可知，僅有 Forward Elimination 篩出變數(Salaries, Working Hours)，其摘要如下：")
summary(model_least_fwd)
cat("\n然而其模型的 P-value 依然過大，不適合使用現有數據進行模型的建立，故以下將針對未開發國家的諸項原因，排除對其做後續分析\n")

cat("1. 樣本數與自由度嚴重不足：\n")
cat("   該組別樣本數僅 9 個國家。在執行多元線性迴歸時，殘差自由度 (df = n - k - 1) 趨近於零，將導致變異數估計極度不穩定，Standard Error嚴重膨脹。\n\n")

cat("2. Spurious Fit 與 Overfitting 的問題：\n")
cat("   即便 R-square 數值 > 0.3，然各變數 P-value 皆未達顯著水準，發生 Spurious Fit 與 Overfitting。\n\n")

cat("3. Forward Selection 之無效性：\n")
cat("   透過 Forward Elimination 納入的變數，參數之 P-value 依然過大，喪失統計推論價值，且 SSE 減少幅度不具統計意義。因此在極小樣本下，此法無法找出具統計推論價值之變數組合。\n\n")

cat("結論：為確保本研究推論之嚴謹性與準確度，正式將未開發國家自主要分析中剔除。\n")
cat("======================================================\n")
# 正式建立後續分析所需之過濾後資料集
cat("正式建立後續分析所需之過濾後的資料集。\n")
df_filtered <- df %>% filter(Category != "Least")

# ------------------------------------------------------------------------------------------------------------------




# ==================================================================================================================
# 第二階段：開發中國家分析 (Developing Countries)

cat("\n=========================================\n")
cat("      Phase 2: 開發中國家分析\n")

# 0. 將資料集分割出開發中國家
df_developing <- df_filtered %>% filter(Category == "Developing")

# ------------------------------------------------------------------------------------------------------------------
# 1. 建立全變數模型 (Full Model) 與空模型（Null Model）為後續進行模型建立使用

model_ing_full <- lm(Happiness_Index ~ Salaries + Working_Hours + Tertiary_Rate + Population + GDP_per_capita + Life_Expectancy, data = df_developing)
model_ing_null <- lm(Happiness_Index ~ 1, data = df_developing)

cat("初步探索全變數模型探索\n")
summary(model_ing_full)
cat("此處可發現雖然 R-square 數值大於 0.3，但各變數的 P-value 皆極大，顯示潛在的共線性或相互干擾。\n")

# ------------------------------------------------------------------------------------------------------------------
# 2. 判斷共線性 (VIF & Correlation Matrix)

cat("\n自變數相關係數矩陣\n\n")
# A. 自變數相關係數矩陣（僅選取自變數）
df_ing_x <- df_developing %>% dplyr::select(where(is.numeric), -Happiness_Index)
# 計算並印出相關係數矩陣
cor_matrix_developing <- cor(df_ing_x)
print(round(cor_matrix_developing, 2))

cat("\n進行高度相關變數對 (|r| > 0.6) 之 VIF 檢定\n\n")

# B. 將矩陣轉為長表格以進行條件篩選
cor_developing_df <- as.data.frame(as.table(cor_matrix_developing)) %>%
  filter(Var1 != Var2) %>% # 排除對角線 (自己與自己的相關 r=1)
  filter(as.character(Var1) < as.character(Var2)) %>% # 排除重複配對 (保留 A-B, 排除 B-A)
  filter(abs(Freq) > 0.6) %>% # 核心條件：篩選絕對值大於 0.6 者
  arrange(desc(abs(Freq)))

if(nrow(cor_developing_df) > 0) {
  colnames(cor_developing_df) <- c("變數 1", "變數 2", "相關係數") # 幫表格重新命名
  vif_list <- numeric(nrow(cor_developing_df))# 建立一個空的向量，用來暫存等一下算出來的 VIF 值
  
  # C. 利用 For 迴圈計算 VIF，並存入向量中
  for(i in 1:nrow(cor_developing_df)) {
    var1 <- as.character(cor_developing_df$`變數 1`[i])
    var2 <- as.character(cor_developing_df$`變數 2`[i])
    formula_bivariate <- as.formula(paste("Happiness_Index ~", var1, "+", var2)) # 動態生成迴歸方程式字串
    vif_values <- vif(lm(formula_bivariate, data = df_developing)) # 建立區域模型並計算 VIF，提取第一個數值並四捨五入至小數點後兩位
    vif_list[i] <- round(vif_values[1], 2)
  }
  
  # D. 將計算出的 VIF 向量作為新欄位加入表格中，並統一小數點格式（兩位小數點）
  cor_developing_df$VIF <- vif_list
  cor_developing_df$`相關係數` <- round(cor_developing_df$`相關係數`, 2)
  print(kable(cor_developing_df, align = "c", format = "markdown")) # 直接印出最終整理好的完整表格
  
  cat("\n[結論]: 經雙變數 VIF 檢定，若上述 VIF 數值均未大於 10，則排除成對共線性之疑慮。\n")
  
} else {
  cat("未發現絕對值大於 0.6 的變數配對，無需進行雙變數 VIF 檢定。\n")
}

# ------------------------------------------------------------------------------------------------------------------
# 3. Model Building

# A. 獨立執行三種 Model Building
# 以 AIC 為準則，上限為全變數模型
model_ing_fwd <- stepAIC(model_ing_null,
                         direction = "forward",
                         scope = list(lower = model_ing_null, upper = model_ing_full),
                         trace = FALSE)
model_ing_bwd <- stepAIC(model_ing_full,
                         direction = "backward",
                         trace = FALSE)
model_ing_both <- stepAIC(model_ing_null,
                          direction = "both",
                          scope = list(lower = model_ing_null, upper = model_ing_full),
                          trace = FALSE)

# B. 提取各模型篩選出的變數名稱
vars_ing_fwd <- attr(terms(model_ing_fwd), "term.labels")
vars_ing_bwd <- attr(terms(model_ing_bwd), "term.labels")
vars_ing_both <- attr(terms(model_ing_both), "term.labels")
cat("\n[結果摘要]\n")
cat("開發中國家 - Stepwise Regression 變數清單: ", paste(vars_ing_both, collapse = ", "), "\n")
cat("開發中國家 - Backward Elimination 變數清單: ", paste(vars_ing_bwd, collapse = ", "), "\n")
cat("開發中國家 - Forward Elimination 變數清單: ", paste(vars_ing_fwd, collapse = ", "), "\n\n")

# C. 取聯集 (Union)
vars_ing_union <- unique(c(vars_ing_fwd, vars_ing_bwd, vars_ing_both))
cat("\n將上方三種模型的變數取聯集：", paste(vars_ing_union, collapse = ", "), "\n")

# D. 建立聯集最終模型
formula_ing_union <- as.formula(paste("Happiness_Index ~", paste(vars_ing_union, collapse = " + ")))
model_ing_final <- lm(formula_ing_union, data = df_developing)

cat("\n[開發中國家 - 聯集模型摘要]\n")
print(summary(model_ing_final))

# ------------------------------------------------------------------------------------------------------------------





# ====================================================================================================================
# 第三階段：已開發國家分析 (Developed Countries)

cat("\n=========================================\n")
cat("      Phase 3: 已開發國家分析結果\n")

# 0. 將資料集分割出已開發國家
df_developed <- df_filtered %>% filter(Category == "Developed")

# ------------------------------------------------------------------------------------------------------------------
# 1. 建立全變數模型 (Full Model) 與空模型（Null Model）為後續進行模型建立使用

model_ed_full <- lm(Happiness_Index ~ Salaries + Working_Hours + Tertiary_Rate + Population + GDP_per_capita + Life_Expectancy, data = df_developed)
model_ed_null <- lm(Happiness_Index ~ 1, data = df_developed)

cat("初步探索全變數模型探索\n")
summary(model_ed_full)
cat("此處可發現雖然 R-square 數值大於 0.3，但各變數的 P-value 皆極大，顯示潛在的共線性或相互干擾。\n")

# ------------------------------------------------------------------------------------------------------------------
# 2. 判斷共線性 (VIF & Correlation Matrix)

cat("\n自變數相關係數矩陣\n\n")
# A. 自變數相關係數矩陣（僅選取自變數）
df_ed_x <- df_developed %>% dplyr::select(where(is.numeric), -Happiness_Index)
# 計算並印出相關係數矩陣
cor_matrix_developed <- cor(df_ed_x)
print(round(cor_matrix_developed, 2))

cat("\n進行高度相關變數對 (|r| > 0.6) 之 VIF 檢定\n\n")

# B. 將矩陣轉為長表格以進行條件篩選
cor_developed_df <- as.data.frame(as.table(cor_matrix_developed)) %>%
  filter(Var1 != Var2) %>% # 排除對角線 (自己與自己的相關 r=1)
  filter(as.character(Var1) < as.character(Var2)) %>% # 排除重複配對 (保留 A-B, 排除 B-A)
  filter(abs(Freq) > 0.6) %>% # 核心條件：篩選絕對值大於 0.6 者
  arrange(desc(abs(Freq)))

if(nrow(cor_developed_df > 0)) {
  colnames(cor_developed_df) <- c("變數 1", "變數 2", "相關係數") # 幫表格重新命名
  vif_list <- numeric(nrow(cor_developed_df))# 建立一個空的向量，用來暫存等一下算出來的 VIF 值
  
  # C. 利用 For 迴圈計算 VIF，並存入向量中
  for(i in 1:nrow(cor_developed_df)) {
    var1 <- as.character(cor_developed_df$`變數 1`[i])
    var2 <- as.character(cor_developed_df$`變數 2`[i])
    formula_bivariate <- as.formula(paste("Happiness_Index ~", var1, "+", var2)) # 動態生成迴歸方程式字串
    vif_values <- vif(lm(formula_bivariate, data = df_developed)) # 建立區域模型並計算 VIF，提取第一個數值並四捨五入至小數點後兩位
    vif_list[i] <- round(vif_values[1], 2)
  }
  
  # D. 將計算出的 VIF 向量作為新欄位加入表格中，並統一小數點格式（兩位小數點）
  cor_developed_df$VIF <- vif_list
  cor_developed_df$`相關係數` <- round(cor_developed_df$`相關係數`, 2)
  print(kable(cor_developed_df, align = "c", format = "markdown")) # 直接印出最終整理好的完整表格
  
  cat("\n[結論]: 經雙變數 VIF 檢定，若上述 VIF 數值均未大於 10，則排除成對共線性之疑慮。\n")
  
} else {
  cat("未發現絕對值大於 0.6 的變數配對，無需進行雙變數 VIF 檢定。\n")
}

# ------------------------------------------------------------------------------------------------------------------
# 3. Model Building

# A. 獨立執行三種 Model Building
# 以 AIC 為準則，上限為全變數模型
model_ed_fwd <- stepAIC(model_ed_null,
                         direction = "forward",
                         scope = list(lower = model_ed_null, upper = model_ed_full),
                         trace = FALSE)
model_ed_bwd <- stepAIC(model_ed_full,
                         direction = "backward",
                         trace = FALSE)
model_ed_both <- stepAIC(model_ed_null,
                          direction = "both",
                          scope = list(lower = model_ed_null, upper = model_ed_full),
                          trace = FALSE)

# B. 提取各模型篩選出的變數名稱
vars_ed_fwd <- attr(terms(model_ed_fwd), "term.labels")
vars_ed_bwd <- attr(terms(model_ed_bwd), "term.labels")
vars_ed_both <- attr(terms(model_ed_both), "term.labels")
cat("\n[結果摘要]\n")
cat("已開發國家 - Stepwise Regression 變數清單: ", paste(vars_ed_both, collapse = ", "), "\n")
cat("已開發國家 - Backward Elimination 變數清單: ", paste(vars_ed_bwd, collapse = ", "), "\n")
cat("已開發國家 - Forward Elimination 變數清單: ", paste(vars_ed_fwd, collapse = ", "), "\n\n")

# C. 取聯集 (Union)
vars_ed_union <- unique(c(vars_ed_fwd, vars_ed_bwd, vars_ed_both))
cat("\n將上方三種模型的變數取聯集：", paste(vars_ed_union, collapse = ", "), "\n")

# D. 建立聯集最終模型
formula_ed_union <- as.formula(paste("Happiness_Index ~", paste(vars_ed_union, collapse = " + ")))
model_ed_final <- lm(formula_ed_union, data = df_developed)

cat("\n[開發中國家 - 聯集模型摘要]\n")
print(summary(model_ed_final))

# ------------------------------------------------------------------------------------------------------------------

