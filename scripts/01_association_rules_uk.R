#Recommendation Systems: Association Mining Rule.

# KPI for Association Mining Rule.


#install.packages("arules")

library(arules)
library(datasets)


# Load dataset
retail <- read_csv("online_retail_II.csv")

# Summary
summary(retail) 

# Preview first rows
head(retail)

# Find rows where Invoice starts with "C" (cancellations)
cancel_invoices <- retail[grep("^C", retail$Invoice), ]

# See first few cancellations
head(cancel_invoices)

# Count unique cancelled invoice numbers
length(unique(cancel_invoices$Invoice))

# Keep only invoices NOT starting with "C" (removing cancellations)
retail_clean <- retail[!grepl("^C", retail$Invoice), ]

# View cleaned dataset
View(retail_clean)

# Frequency table of countries
table(retail$Country)

# From already cleaned dataset, keep only United Kingdom
retail_uk <- retail_clean[retail_clean$Country == "United Kingdom", ]

# Check shape (rows, columns)
dim(retail_uk)

# Peek at first rows
head(retail_uk)

# Count NA values for each column
colSums(is.na(retail_uk))

# Remove rows with missing Description
retail_uk <- retail_uk[!is.na(retail_uk$Description), ]

# Remove rows with missing Customer ID (optional, only if you need customers)
# retail_uk <- retail_uk[!is.na(retail_uk$CustomerID), ]

# Check again for NA values
colSums(is.na(retail_uk))


# Frequency of quantities (first 20 values)
table(retail_uk$Quantity)[1:20]

# How many negative quantities
sum(retail_uk$Quantity < 0)

# How many zero quantities
sum(retail_uk$Quantity == 0)

# How many positive quantities
sum(retail_uk$Quantity > 0)

# Keep only rows with positive Quantity in UK dataset
retail_uk <- retail_uk[retail_uk$Quantity > 0, ]

# Double-check negative quantities removed
sum(retail_uk$Quantity < 0)   # should be 0 now

# Number of unique invoices
length(unique(retail_uk$Invoice))

# Number of unique products (by Description)
length(unique(retail_uk$Description))

# View UK dataset
View(retail_uk)

# Convert InvoiceDate to proper datetime
retail_uk$InvoiceDate <- as.POSIXct(retail_uk$InvoiceDate, format="%Y-%m-%d %H:%M:%S")

# Extract the year
retail_uk$Year <- format(retail_uk$InvoiceDate, "%Y")

# Count how many rows per year
table(retail_uk$Year)

# Filter Oct–Dec
retail_oct_dec <- subset(retail_uk, format(InvoiceDate, "%m") %in% c("10","11","12"))

# Check how many rows
dim(retail_oct_dec)

# Filter Nov–Dec
retail_nov_dec <- subset(retail_uk, format(InvoiceDate, "%m") %in% c("11","12"))

# Check rows
dim(retail_nov_dec)

# Filter Nov–Dec transactions again
retail_nov_dec <- subset(retail_uk, format(InvoiceDate, "%m") %in% c("11","12"))

# Convert Description to lower case
retail_nov_dec$Description <- tolower(retail_nov_dec$Description)

# remove leading/trailing spaces
retail_nov_dec$Description <- trimws(retail_nov_dec$Description)

# View Nov–Dec dataset
View(retail_nov_dec)

# create basket list (Invoice → list of items)
basket_list_nov_dec <- split(retail_nov_dec$Description, retail_nov_dec$Invoice)

# To build Association Rules the Data set should be transactional.
# Convert to transactions object
library(arules)
items_nov_dec <- as(basket_list_nov_dec, "transactions")

# Quick summary of transactions object
class(items_nov_dec)
summary(items_nov_dec)

# Number of items in each transaction
size(items_nov_dec)

# List items in baskets
# Gives list of items in each basket / transaction. 
LIST(items_nov_dec)
LIST(items_nov_dec[1:10])

# Creating new object with transactions >= 7 items
filter_trans <- items_nov_dec[size(items_nov_dec) >= 7]

# No. of such transactions
filter_trans 

# Sizes of transactions (length of basket)
size(filter_trans)

# Item Frequency plot of top 20 items with absolute values
itemFrequencyPlot(items_nov_dec, topN=20, type="absolute")

# Libraries for frequency visualization
library(arules)
library(ggplot2)

# Get item frequencies
freq <- itemFrequency(items_nov_dec, type="absolute")

# Select top 20 items
top_items <- sort(freq, decreasing = TRUE)[1:20]

# Create a data frame for ggplot
df <- data.frame(
  item = names(top_items),
  frequency = as.numeric(top_items)
)

# Plot with ggplot2 for better readability
ggplot(df, aes(x = reorder(item, frequency), y = frequency)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +  
  labs(x = "Product", y = "Frequency", title = "Top 20 Items") +
  theme_minimal(base_size = 12) +
  theme(axis.text.y = element_text(size = 10))

# Creating Association Mining rules with apriori algorithm
# Support = .005 and confidence = 0.8 
rules <- apriori(items_nov_dec, parameter = list(supp = 0.005, conf = 0.8))

# To find total no. of rules generated and other info
summary(rules)# 13369815 rules generated 

# Inspect all rules (too many rules to inspect)
inspect(rules)

# Inspect the first 20 rules
inspect(rules[1:20])

# Generating rules again with lower confidence (0.4)
rules1 <- apriori(items_nov_dec, parameter = list(supp = 0.005, conf = 0.4))
summary(rules1)# 15434549 rules generated.
inspect(rules1[1:20])

# Increasing support level to 0.01
rules3 <- apriori(items_nov_dec, parameter = list(supp = 0.01, conf = 0.8))
summary(rules3) # 496 rules rules generated.
inspect(rules3[1:10])

# How to decide on support and confidence levels? Depends on Business.
# Depends on Business Marketing budget, and other considerations like products they want to push.
# Sorting of rules based on confidence and lift

# Sorting rules in the decreasing order of confidence.
rules_s1 <- sort(rules, by = "confidence", decreasing = TRUE)
inspect(rules_s1[1:50]) 

# Sorting rules in the decreasing order of lift.
rules_s2 <- sort(rules, by = "lift", decreasing = TRUE)
inspect(rules_s2[1:50]) 

# Business Challenge:
# smallfolkart bauble christmas dec sale is low ,
# so you need to find customers who may also buy smallfolkart bauble christmas dec along with other products.

# Targeting Customers

# List of items in transactions
itemLabels(items_nov_dec)

# Creating new rules with "smallfolkart bauble christmas dec" in RHS
rules_smallfolkart <- apriori(items_nov_dec, parameter = list(supp=0.005, conf=0.8),
                              appearance = list(default="lhs", rhs="smallfolkart bauble christmas dec"),
                              control = list(verbose=F))
summary(rules_smallfolkart) # 2514 rules generated.
inspect(rules_smallfolkart[1:20])

# Creating new rules with "white hanging heart t-light holder" in RHS
rules_white <- apriori(items_nov_dec, parameter = list(supp=0.005, conf=0.8),
                       appearance = list(default="lhs", rhs=  "white hanging heart t-light holder" ),
                       control = list(verbose=F))
summary(rules_white) # 173632 rules generated
inspect(rules_white[1:10])

# Creating new rules with "paper chain kit 50's christmas" in RHS
rules_paper_chain <- apriori(items_nov_dec, parameter = list(supp=0.005, conf=0.8),
                             appearance = list(default="lhs", rhs=  "paper chain kit 50's christmas" ),
                             control = list(verbose=F))
summary(rules_paper_chain)# 1329425 generated 
inspect(rules_paper_chain[1:20])

########### End of Script ############################################
