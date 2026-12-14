# 7COM1079 | Net electricity importer status in Africa and Europe
# Run the sections in order from the folder containing Global.csv.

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
unavailable <- c("", "--", "ie", "NA", "null")
print(table(Unavailable2021 = trimws(global[["2021"]]) %in% unavailable))

# 3. Cleaning and selection ----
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
print(anyDuplicated(selected$Area))
stopifnot(!anyDuplicated(selected$Area), all(nzchar(selected$Area)))

missing_value <- selected$Token %in% unavailable
print(selected[missing_value, ], quote = TRUE)
print(table(Region = selected$Region, Unavailable = missing_value))
values <- selected$Token
values[missing_value] <- NA
selected$NetImports2021 <- as.numeric(values)
# Stop if conversion lost an unexpected entry.
stopifnot(all(is.finite(selected$NetImports2021[!missing_value])))
areas <- selected[!missing_value, c("Area", "Region", "NetImports2021")]
areas$Region <- factor(areas$Region, levels = regions)
print(dim(areas))
print(colSums(is.na(areas)))
print(summary(areas$NetImports2021))
stopifnot(!anyNA(areas), !anyDuplicated(areas$Area))

# 4. Classification ----
# Only a positive balance means net importer. Zero and negative balances both stay.
status <- ifelse(areas$NetImports2021 > 0, "Net importer", "Non-net-importer")
areas$Status <- factor(status, levels = c("Net importer", "Non-net-importer"))
areas$Sign <- factor(sign(areas$NetImports2021), levels = -1:1,
                     labels = c("Negative", "Zero", "Positive"))
print(head(areas))

# 5. Descriptive statistics ----
print(table(areas$Region))
observed <- table(Region = areas$Region, Status = areas$Status)
print(observed)
# Each row uses its own regional denominator.
proportions <- prop.table(observed, margin = 1)
percentages <- 100 * proportions
print(proportions)
print(round(percentages, 2))
difference <- proportions["Europe", "Net importer"] - proportions["Africa", "Net importer"]
cat("Difference in proportions (Europe minus Africa)", difference, "\n")
cat("Difference in percentage points", round(100 * difference, 2), "\n")
balances <- table(Region = areas$Region, Sign = areas$Sign)
balance_percent <- 100 * prop.table(balances, 1)
print(balances)
print(round(balance_percent, 2))

# 6. Regional bar charts ----
# Transpose so the columns are regions. Reuse each chart for screen and file.
plot_status <- function() {
  barplot(t(percentages), beside = TRUE, ylim = c(0, 100),
          main = "Net electricity importer status by region, 2021",
          xlab = "Region", ylab = "Reporting areas (%)", las = 1,
          col = c("#12658A", "#AC4823"), border = NA, legend.text = TRUE,
          args.legend = list(x = "top", horiz = TRUE, bty = "n", cex = 0.85))
}

plot_balance <- function() {
  
  values <- t(balance_percent)
  
  positions <- barplot(
    values,
    beside = FALSE,
    ylim = c(0, 110),
    main = "Net electricity imports by sign, 2021",
    xlab = "Region",
    ylab = "Reporting areas (%)",
    names.arg = paste0(regions, " (n = ", rowSums(observed), ")"),
    las = 1,
    col = c("#AC4823", "#F3CE63", "#12658A"),
    border = NA,
    legend.text = TRUE,
    args.legend = list(
      x = "top",
      horiz = TRUE,
      bty = "n",
      cex = 0.8
    )
  )
  
  # Calculate the midpoint of each stacked segment
  midpoints <- apply(values, 2, cumsum) - values / 2
  
  # Add percentage labels
  text(
    x = rep(positions, each = nrow(values)),
    y = as.vector(midpoints),
    labels = sprintf("%.1f%%", as.vector(values)),
    col = rep(c("white", "black", "white"),
              times = ncol(values)),
    font = 2,
    cex = 1
  )
}

if (interactive()) plot_status()
png("importer_status.png", width = 2800, height = 1840, res = 400, pointsize = 11)
plot_status()
dev.off()
if (interactive()) plot_balance()
png("import_sign.png", width = 2800, height = 1840, res = 400, pointsize = 11)
plot_balance()
dev.off()

# 7. Equality of regional importer proportions ----
# H0: the proportions are equal. H1: they differ.
alpha <- 0.05
pearson <- chisq.test(observed, correct = FALSE)
print(pearson$observed)
print(pearson$expected)
stopifnot(all(pearson$expected >= 5))
print(pearson, digits = 11)
print(pearson$statistic, digits = 12)
print(pearson$parameter)
print(pearson$p.value, digits = 12)
if (pearson$p.value < alpha) {
  cat("Reject H0 at alpha =", alpha, "\n")
} else {
  cat("Fail to reject H0 at alpha =", alpha, "\n")
}
yates <- chisq.test(observed, correct = TRUE)
print(yates, digits = 11)
cat("Yates check rejects H0 at the same alpha:", yates$p.value < alpha, "\n")
cat("Independence and random sampling are unverified. Interpret inference conditionally.\n")

# 8. Territorial sensitivity (descriptive only) ----
# A includes all areas. B retains UN members. C adds Kosovo back to B.
exceptions <- c("Saint Helena", "Western Sahara", "Faroe Islands", "Gibraltar", "Kosovo")
stopifnot(all(exceptions %in% areas$Area))
members <- subset(areas, !Area %in% exceptions)
with_kosovo <- subset(areas, !Area %in% exceptions | Area == "Kosovo")
counts <- rbind(observed, table(members$Region, members$Status),
                table(with_kosovo$Region, with_kosovo$Status))
shares <- 100 * prop.table(counts, 1)[, "Net importer"]
gaps <- shares[rownames(counts) == "Europe"] - shares[rownames(counts) == "Africa"]
sensitivity <- data.frame(Scenario = rep(c("A", "B", "C"), each = 2),
                          Region = rownames(counts), Importers = counts[, 1],
                          Other = counts[, 2], Total = rowSums(counts),
                          Percent = shares, EuropeMinusAfricaPP = rep(gaps, each = 2))
print(sensitivity, row.names = FALSE)

# Save the tables with region labels and the original column headings.
totals <- addmargins(observed, FUN = list(Total = sum), quiet = TRUE)
percent_table <- round(cbind(percentages, Total = rowSums(percentages)), 2)

writeable_csv <- function(){
  write.csv(areas, "analytical.csv", row.names = FALSE)
  write.csv(data.frame(Region = rownames(totals), unclass(totals), check.names = FALSE),
            "frequencies.csv", row.names = FALSE)
  write.csv(data.frame(Region = regions, percent_table, check.names = FALSE),
            "percentages.csv", row.names = FALSE)
  write.csv(data.frame(Region = regions, pearson$expected, check.names = FALSE),
            "expected_frequencies.csv", row.names = FALSE)
  write.csv(data.frame(Region = regions, unclass(balances)), "balance_counts.csv", row.names = FALSE)
  write.csv(sensitivity, "territorial_sensitivity.csv", row.names = FALSE)
}
