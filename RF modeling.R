#======10倍交叉FR========
# ---------------------------
# 1. 加载所需的库
# ---------------------------
library(randomForest)
library(caret)
library(pROC)

# ---------------------------
# 2. 读入数据
# ---------------------------
setwd("./")

abdtable_raw <- read.table("qiime2_all_abd.txt", 
                           header = TRUE, 
                           row.names = 1, 
                           sep = "\t")

metatable <- read.table("meta_for_RF.txt", 
                        header = TRUE, 
                        row.names = 1, 
                        sep = "\t")

# 如果要移除某一列，比如 "Cgender"，则：
metatable <- metatable[, !colnames(metatable) %in% "Cgender"]

# ---------------------------
# 3. 设置交叉验证和评估指标
# ---------------------------
# 这里假设是二分类。如果是二分类，需要确保 metatable[, i] 只有两个水平。
# 如果是多分类，可以使用 multiClassSummary 或者别的指标。
fitControl <- trainControl(
  method = "cv",             # 使用交叉验证
  number = 10,                # 10 折
  summaryFunction = twoClassSummary,   # 二分类的评估函数
  classProbs = TRUE,         # 需要类别概率来计算ROC
  savePredictions = TRUE
)

# ---------------------------
# 4. 开始循环对每个因子做模型
# ---------------------------
n <- dim(metatable)[2]       # 找到 feature 数量（即 meta 的列数）
results <- list()            # 用于存储每个因子10次重复的AUC

for (i in 1:n) {
  # 存放当前因子重复建模的 AUC
  auc_values <- numeric(10)
  
  cat("正在处理因子:", colnames(metatable)[i], "\n")
  
  for (j in 1:10) {
    cat("  重复次数 j =", j, "\n")
    
    # ---------------------------
    # 第一步：初次建模以获取特征重要性
    # ---------------------------
    # 将对应的因子合并到 abdtable
    abdtable <- abdtable_raw
    abdtable[, "status"] <- metatable[, i]
    # 去除 NA
    temptable <- na.exclude(abdtable)
    
    # 用 randomForest 建模
    rf_initial <- randomForest(
      as.factor(status) ~ .,
      data = temptable,
      importance = TRUE,
      proximity = TRUE
    )
    
    # 提取特征重要性
    shrink <- data.frame(importance(rf_initial, type = 1))
    # 找到 importance > 0 的特征（列）
    important_features <- rownames(shrink)[shrink$MeanDecreaseAccuracy > 0]
    
    # 如果有重要特征，则基于此重新构建数据表
    if (length(important_features) > 0) {
      # 在 abdtable_raw 中，保留 importance > 0 的列
      selected_abd <- abdtable_raw[, important_features, drop = FALSE]
      # 加上 status 列
      selected_abd[, "status"] <- metatable[, i]
      # 去除 NA
      temptable <- na.exclude(selected_abd)
    } else {
      # 如果没有筛到特征，就继续用原表
      # 但这里还是做一下容错。
      temptable <- na.exclude(abdtable)
    }
    
    # 确保 status 是因子，并且有两个水平
    temptable$status <- as.factor(temptable$status)
    # 如果是二分类，需要检查 levels(temptable$status) 的数量
    # 如果是多分类，需要改 summaryFunction 或使用其他评价指标
    
    # ---------------------------
    # 第二步：10折交叉验证计算 AUC
    # ---------------------------
    # 使用 caret 的 train 进行 5CV
    model_caret <- train(
      status ~ .,
      data = temptable,
      method = "rf",
      trControl = fitControl,
      metric = "ROC",      # 以 ROC 作为优化指标
      tuneLength = 3       # 简单设定一个超参数搜索范围
    )
    
    # model_caret$results 中会有不同的 mtry 组合的结果，
    # 找到最高的 AUC 作为该重复的表现
    best_idx <- which.max(model_caret$results$ROC)
    bestAUC <- model_caret$results$ROC[best_idx]
    
    # 保存 AUC
    auc_values[j] <- bestAUC
  }
  
  # 将该因子的 10 个重复 AUC 存到 results
  results[[colnames(metatable)[i]]] <- auc_values
}

# ---------------------------
# 5. 整理结果并输出
# ---------------------------
# 这里与您之前输出的方式略有不同，可根据需要自行调整
# 如果仍想要类似的宽格式输出，可用如下方式：
output <- do.call(cbind, results)
colnames(output) <- names(results)
row.names(output) <- paste0("Repeat_", 1:10)

write.table(
  output,
  file = "RandomForestResults_all_10CV.txt",
  sep = "\t",
  quote = FALSE,
  col.names = NA
)

#======5倍交叉FR，男女分开进行========

# ---------------------------
# 1. 加载所需的库
# ---------------------------
library(randomForest)
library(caret)
library(pROC)

# ---------------------------
# 2. 读入数据
# ---------------------------

abdtable_raw <- read.table(
  "qiime2_all_abd.txt",
  header = TRUE,
  row.names = 1,
  sep = "\t"
)

metatable <- read.table(
  "meta_for_RF.txt",
  header = TRUE,
  row.names = 1,
  sep = "\t"
)

# 移除 Cgender 列用于通用建模
metatable_no_gender <- metatable[, !colnames(metatable) %in% "Cgender"]

# ---------------------------
# 3. 设置交叉验证和评估指标
# ---------------------------
# 如果是二分类，需要 summaryFunction = twoClassSummary、classProbs = TRUE
# 如果是多分类，请改用其他 summaryFunction（例如 multiClassSummary）或自定义。
fitControl <- trainControl(
  method = "cv",              # 交叉验证
  number = 10,                 # 10 折
  summaryFunction = twoClassSummary,
  classProbs = TRUE,          # 需要类别概率来计算ROC
  savePredictions = TRUE
)

# ---------------------------
# 4. 分别对男女生进行建模并循环不同的因子
# ---------------------------
# n：去掉 Cgender 后剩余特征（列）的个数
n <- ncol(metatable_no_gender)

# 用于存储所有结果（列表）
results <- list()

for (gender in c("Female", "Male")) {
  cat("========\n开始处理性别:", gender, "\n========\n")
  # 筛选指定性别的行
  gender_rows <- metatable$Cgender == gender
  
  # 从去掉Cgender的表中取得相应性别数据
  gender_table <- metatable_no_gender[gender_rows, , drop = FALSE]
  # abdtable 也只包含相应性别的数据行
  abdtable_sub <- abdtable_raw[gender_rows, , drop = FALSE]
  
  # 对每个 factor（列）进行建模
  for (i in 1:n) {
    factor_name <- colnames(metatable_no_gender)[i]
    cat("  -- 正在处理因子:", factor_name, "\n")
    
    # 用于存放本因子、在本性别下，重复 10 次的 AUC
    auc_values <- numeric(10)
    
    for (rep in 1:10) {
      cat("    重复建模第", rep, "次\n")
      # ---------------------------
      # 第一步：初次建模获取特征重要性
      # ---------------------------
      tmp_abd <- abdtable_sub
      tmp_abd[,"status"] <- gender_table[, i]  # 在子集 ABD 表添加状态列
      
      # 去除 NA
      tmp_abd <- na.exclude(tmp_abd)
      # 用随机森林初次建模
      rf_initial <- randomForest(
        as.factor(status) ~ .,
        data = tmp_abd,
        importance = TRUE,
        proximity = TRUE
      )
      
      # 提取特征重要性 (MeanDecreaseAccuracy)
      imp_df <- data.frame(importance(rf_initial, type = 1))
      # 找到 importance > 0 的特征名
      important_features <- rownames(imp_df)[imp_df$MeanDecreaseAccuracy > 0]
      
      # 若有重要特征，则基于此进行再次建模
      if (length(important_features) > 0) {
        # 从原子集中筛出重要特征
        selected_abd <- abdtable_sub[, important_features, drop = FALSE]
        selected_abd[,"status"] <- gender_table[, i]
        
        # 去除 NA
        selected_abd <- na.exclude(selected_abd)
        
        # 确保 status 是因子，且如果是二分类，需要有两级
        selected_abd$status <- as.factor(selected_abd$status)
        
        # ---------------------------
        # 第二步：caret 做 10折交叉验证，计算 AUC
        # ---------------------------
        model_caret <- train(
          status ~ ., 
          data = selected_abd,
          method = "rf",
          metric = "ROC",      # 以 ROC 作为评估指标
          trControl = fitControl,
          tuneLength = 3       # 超参数搜索范围
        )
        
        # 在 model_caret$results 中找到最高的 AUC
        best_idx <- which.max(model_caret$results$ROC)
        bestAUC <- model_caret$results$ROC[best_idx]
        auc_values[rep] <- bestAUC
      } else {
        # 如果没有筛到特征，则该次重复的 AUC 设置为 NA 或 0
        auc_values[rep] <- NA_real_
      }
    }
    
    # 将该因子在本 gender 下的 10 次 AUC 存储到 results 列表
    results[[paste(gender, factor_name, sep = "_")]] <- auc_values
    
    cat("  建模完成:", gender, " | ", factor_name, "\n")
  }
}

# ---------------------------
# 5. 整理结果并输出
# ---------------------------
# 与原先类似的输出方式
# 这里每个列表元素是一组10次重复的AUC，
# 用 lapply 转成矩阵，再用 cbind 合并。
output <- do.call(cbind, lapply(results, function(x) {
  matrix(x, ncol = 10, byrow = TRUE)
}))

# 列名：每个列表元素名（如 "Female_xxx"），再加上重复编号
colnames(output) <- paste(
  rep(names(results), each = 10),
  rep(1:10, times = length(results)),
  sep = "_"
)
row.names(output) <- NULL

write.table(
  output,
  "RandomForestResults_gender_10CV.txt",
  sep = "\t",
  quote = FALSE,
  col.names = NA
)