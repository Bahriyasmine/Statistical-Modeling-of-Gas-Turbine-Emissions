# Statistical Analysis of  NOx Emission from Gas Turbine Data  

This project analyzes  NOx emission from gas turbine data (2011–2015) through exploratory data analysis, data preparation, normality testing, statistical tests, correlation analysis, and multiple linear regression.  

The final regression model is deployed as an API using R's plumber package.  

---

## Project Overview  

The goal is to study relationships between gas turbine parameters:  

- **Independent variables:** AFDP, AP, CDP, TEY, TAT, TIT, GTEP, AT, AH  
- **Targets:** NOX

It involves:  
- Data cleaning  
- Normality testing  
- Statistical modeling  
- API deployment for NOX prediction  

---

## Steps Performed  

### 1. Library Installation and Loading  
Installed and loaded R packages:  
`ggplot2`, `tidyr`, `patchwork`, `dplyr`, `VIM`, `e1071`  

---

### 2. Data Import and Consolidation  
- Loaded 2011–2015 datasets with `read.table()`  
- Combined into `fulldata` using `rbind()`  

---

### 3. Exploratory Data Analysis (EDA)  
- Summarized data with `summary()` and checked structure with `str()`  
- Visualized distributions using histograms/bar plots via `analyze_quantitative_variables()`  

---

### 4. Data Preparation  
- Checked missing values with `colSums(is.na())` and `VIM::aggr()` → none initially  
- Replaced outliers with NA using the IQR method; visualized with boxplots  
- Imputed >5% missing values with kNN (k=5)  
- Normalized variables using min-max scaling  

---

### 5. Normality Testing  
- Tested normality with skewness, kurtosis, and Jarque-Bera test  
- Visualized distributions with histograms and density curves  
- Found AFDP, AP, NOX normal; CDP, TEY, TAT, TIT, GTEP, AT, AH non-normal  

---

### 6. Parametric Tests  
- Var.test() on AFDP, AP → p-value < 1.122e-10 (independent variances)  
- No significant Pearson correlations in normal data  

---

### 7. Non-Parametric Tests  
- Kruskal-Wallis tests on non-normal variables  
- TEY, AH (p-value > 0.05) → not significant for NOX

---

### 8. Simple Linear Regression  
- Skipped due to regression assumptions being violated (non-normality)  

---

### 9. Multiple Linear Regression  
- Built model with NOX as target, AFDP and AP as predictors  
- Summary: no significant predictor influence  

---

### 10. Correlation Analysis  
- Computed Spearman correlations for NOX with all variables  
- All variables except NOX and TEY correlated with targets  

---

### 11. Model Deployment  
- Saved model as `linear_model.rds`  
- Created NOX prediction function using AFDP, AP  
- Deployed API with plumber on `0.0.0.0:8000`  

---

## Dependencies  

- R packages: `ggplot2`, `tidyr`, `patchwork`, `dplyr`, `VIM`, `e1071`, `plumber`  

---


## Conclusion  

This project examines gas turbine emissions, identifies key relationships, and deploys a NOX prediction API.  
