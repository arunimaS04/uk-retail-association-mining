# -------------------------------
# Regional Analysis: Nov–Dec
# -------------------------------

library(arules)
library(readr)
library(ggplot2)
library(dplyr)

retail <- read_csv("online_retail_II.csv")

# -------------------------------
# Data Cleaning
# -------------------------------

# Remove cancellations
retail_clean1 <- retail[!grepl("^C", retail$Invoice), ]

# Remove missing descriptions and negative/zero quantities
retail_clean1 <- subset(retail_clean1, !is.na(Description) & Quantity > 0)

# Standardize product names
retail_clean1$Description <- tolower(trimws(retail_clean1$Description))

# Convert InvoiceDate
retail_clean1$InvoiceDate <- as.POSIXct(retail_clean1$InvoiceDate, format="%Y-%m-%d %H:%M:%S")

# Filter Nov–Dec transactions
retail_nov_dec1 <- subset(retail_clean1, format(InvoiceDate, "%m") %in% c("11","12"))

# -------------------------------
# Define Regions
# -------------------------------
europe_countries <- c("Germany","France","EIRE","Netherlands","Spain","Belgium",
                      "Switzerland","Portugal","Italy","Norway","Poland",
                      "Sweden","Denmark","Finland","Austria","Cyprus","Greece","Malta","Lithuania","Czech Republic")

retail_uk1     <- subset(retail_nov_dec1, Country == "United Kingdom")
retail_europe  <- subset(retail_nov_dec1, Country %in% europe_countries)
retail_row     <- subset(retail_nov_dec1, !(Country %in% c("United Kingdom", europe_countries)))

# -------------------------------
# Helper function: Build transactions & rules
# -------------------------------
build_rules <- function(df, supp=0.005, conf=0.8) {  # increased support & lower confidence for speed
  basket_list <- split(df$Description, df$Invoice)
  items <- as(basket_list, "transactions")
  rules <- apriori(items, parameter = list(supp=supp, conf=conf), control=list(verbose=F))
  return(list(items=items, rules=rules))
}

# -------------------------------
# Run analysis for UK and Europe
# -------------------------------
uk_out   <- build_rules(retail_uk1)
eu_out   <- build_rules(retail_europe)

# -------------------------------
# Handle Rest of World safely
# -------------------------------
if(length(unique(retail_row$Invoice)) > 50){
  row_out <- build_rules(retail_row)
} else {
  cat("Skipping Rest of World: only", length(unique(retail_row$Invoice)), "transactions\n")
  row_out <- NULL
}

# -------------------------------
# Summary
# -------------------------------
cat("UK Transactions:", length(uk_out$items), "Rules:", length(uk_out$rules), "\n")
cat("Europe Transactions:", length(eu_out$items), "Rules:", length(eu_out$rules), "\n")
# -------------------------------
# Inspect top rules by lift (UK & Europe)
# -------------------------------
inspect(sort(uk_out$rules, by="lift")[1:10])
inspect(sort(eu_out$rules, by="lift")[1:10])

# -------------------------------
# Compare top items by frequency (UK & Europe)
# -------------------------------
plot_top_items <- function(items, title) {
  freq <- itemFrequency(items, type="absolute")
  top_items <- sort(freq, decreasing=TRUE)[1:15]
  df <- data.frame(item=names(top_items), frequency=as.numeric(top_items))
  
  ggplot(df, aes(x=reorder(item, frequency), y=frequency)) +
    geom_bar(stat="identity", fill="steelblue") +
    coord_flip() +
    labs(x="Product", y="Frequency", title=title) +
    theme_minimal(base_size=12)
}

# Plot UK and Europe
plot_top_items(uk_out$items, "Top 15 Items - UK (Nov–Dec)")
plot_top_items(eu_out$items, "Top 15 Items - Europe (Nov–Dec)")
