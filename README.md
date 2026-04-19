# 📱 iPhone India Market Analysis

An end-to-end data analysis project examining iPhone pricing patterns, sales trends, and market behaviour across India. Built entirely in R — covering data cleaning, exploratory analysis, regression modelling, and classification modelling.

---

## 📌 Project Overview

This project analyses a real-world iPhone sales dataset from the Indian market. The goal is to uncover pricing patterns, identify key drivers of sales, and build machine learning models to predict iPhone price class (High / Low).

---

## 📂 Project Structure

```
iphone-india-market-analysis/
├── iphone_india_analysis.R   # Complete analysis script
├── .gitignore                # Excludes large data files
├── LICENSE                   # MIT License
└── README.md                 # Project documentation
```

---

## 🔍 Analysis Pipeline

| Step | Description |
|------|-------------|
| **1. Data Cleaning** | Standardised column names, handled missing values, fixed data types, removed duplicates |
| **2. Exploratory Analysis** | Price distributions, regional comparisons, sales trends, seasonality, revenue over time |
| **3. Regression Modelling** | Predicted iPhone price using GLM (Gaussian) and Ridge/Lasso (glmnet) |
| **4. Classification Modelling** | Predicted price class (High/Low) using Logistic Regression, Decision Tree, and Random Forest |

---

## 📊 Key Visualisations

- Distribution of iPhone prices and units sold
- Price variation across regions and models
- Total sales and revenue trends over time
- Monthly seasonality in sales
- Price vs sales quantity by region
- Random Forest variable importance plot

---

## 🤖 Models Used

- **GLM** — Gaussian regression for price prediction
- **Ridge / Lasso** — Regularised regression via `glmnet`
- **Logistic Regression** — Binary classification (High/Low price)
- **Decision Tree** — Interpretable classification with `rpart`
- **Random Forest** — Ensemble classification with feature importance

---

## 📦 Packages Used

```r
janitor, openxlsx, tidyverse, lubridate, ggplot2,
caret, glmnet, lmtest, car,
rpart, rpart.plot, randomForest, pROC
```

> All packages are auto-installed at the top of the script if not already present.

---

## ▶️ How to Run

1. Clone the repository:
   ```bash
   git clone https://github.com/shafayshahzad/iphone-india-market-analysis.git
   ```
2. Place the dataset files in the same directory:
   - `iphone_india_full.csv`
   - `iphone1.0_cleaned.csv`
3. Open `iphone_india_analysis.R` in RStudio
4. Run the script from top to bottom

---

## 👤 Author

**Muhammad Shafay Rafique**  
[LinkedIn](https://www.linkedin.com/in/muhammad-shafay-rafique-5b894821b/) · [GitHub](https://github.com/shafayshahzad)

---

## 📄 License

This project is licensed under the [MIT License](LICENSE).
