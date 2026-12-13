# 7COM1079 | Net electricity importer status in Africa and Europe

# 1. Data import ----
# Keep the original year headings and unavailable entries for inspection.
global <- read.csv("Global.csv", check.names = FALSE, colClasses = "character",
                   na.strings = NULL, fileEncoding = "UTF-8-BOM")

# 2. Initial exploration ----
print(dim(global))
print(names(global))
str(global)
print(unique(global$Features))
print(unique(global$Region))
print(sum(is.na(global)))

