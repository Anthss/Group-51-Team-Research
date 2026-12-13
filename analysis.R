# 7COM1079 | Net electricity importer status in Africa and Europe

# 1. Data import ----
global <- read.csv("Global.csv")
head(global)

# 2. Initial exploration -------
print(dim(global))
print(names(global))
str(global)
summary(global)

