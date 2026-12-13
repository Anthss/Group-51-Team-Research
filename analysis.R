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

# 3. Net import cleaning and selection ----
global$Country <- trimws(global$Country)
global$Region <- trimws(global$Region)
global$Features <- trimws(global$Features)
net_imports <- subset(global, Features == "net imports")
regions <- c("Africa", "Europe")
selected <- subset(net_imports, Region %in% regions, select = c(Country, Region, `2021`))
names(selected) <- c("Area", "Region", "Token")
selected$Token <- trimws(selected$Token)
print(head(selected))
print(table(selected$Region))
selected$NetImports2021 <- suppressWarnings(as.numeric(selected$Token))
areas <- na.omit(selected[, c("Area", "Region", "NetImports2021")])
print(dim(areas))
