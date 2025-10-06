# UK Retail Association Rule Mining

This project applies **Association Rule Mining** (Apriori algorithm) to a UK retail dataset to uncover product co-purchasing patterns and generate marketing insights.  
The dataset is sourced from [Kaggle](https://www.kaggle.com/datasets/lakshmi25npathi/online-retail-dataset).

---

## Project Overview
**Objective:**  
Identify frequently co-purchased products and generate actionable association rules for marketing and cross-selling strategies.

**Techniques Used:**  
- Data cleaning & preprocessing  
- Transaction basket creation  
- Association rule mining using `arules`  
- Visualization with `ggplot2`  
- Regional segmentation (UK vs Europe)

---

## Requirements

Install required R packages:
```r
install.packages(c("arules", "readr", "ggplot2", "dplyr"))
```

---

## Scripts

**scripts/01_association_rules_uk.R**
- Cleans & filters UK transactions (Nov-Dec)
- Builds Apriori rules
- Finds target product associations
- Plots top frequent products

**scripts/02_regional_analysis.R**
- Segments data by UK / Europe / Rest of World
- Compares rules and top items between regions

## How to Run

- Download dataset from Kaggle and place in `data/` folder
- Open R and run the scripts in order
- View generated plots and rules in outputs/

## Key Insights

- Strong Christmas season product clusters

- High lift for decorations & ornaments

- Regional differences suggest targeted marketing strategies

## Graphs

![Top 20 Items](results/top20.png)


