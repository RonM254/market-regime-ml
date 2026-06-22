# ============================================================
# Step 0: Libraries, seeds, and global options
# ============================================================
# install.packages(c("nnet","ggplot2","dplyr","tidyr","caret",
#                    "pROC","corrplot","gridExtra","scales","randomForest"))
library(nnet)
library(ggplot2)
library(dplyr)
library(tidyr)
library(caret)
library(pROC)
library(corrplot)
library(gridExtra)
library(scales)

options(warn = -1)
theme_set(theme_minimal(base_size = 12))
GLOBAL_SEED <- 42
set.seed(GLOBAL_SEED)