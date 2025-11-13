# Crime Rate Analysis in Belgian Municipalities

## Project Overview
This project aims to **identify and analyze factors influencing crime rates** across Belgian municipalities using a high-dimensional dataset. The analysis covers socio-demographic, economic, housing, transportation, and infrastructure variables. The main objective is to build a **linear regression model** to explain variations in `CrimeRate` and to interpret the results in the context of municipal characteristics.

This project was conducted as part of the **High-Dimensional Statistics** course, Academic Year 2025–2026.

---

## Made by
- Ankri Mohamed-Khalil


---

## Repository Structure
crime_rate_project/
│
├── data/
│ ├── raw/ # Original CSV files
│ └── processed/ # Cleaned and imputed datasets
│
├── scripts/ # R scripts
│ ├── 01_data_cleaning.R
│ ├── 02_eda.R
│ ├── 03_modeling.R
│ └── 04_helpers.R
│
├── results/
│ ├── figures/ # Graphs and plots
│ ├── tables/ # Summary tables
│ └── model/ # Saved model objects
│
├── report/
│ ├── report_main.pdf



---

## Data
- **Source:** Belgian Federal Statistical Office (Statbel) and Federal Police websites  
- **Dependent variable:** `CrimeRate` (number of crimes per capita)  
- **Explanatory variables:** socio-economic indicators, housing, transportation, infrastructure, age distribution, etc.  
- **Format:** CSV with headers; missing values included for analysis practice  

**Note:** The original raw dataset is stored in `data/raw` and should not be modified.

---

## Analysis Workflow
1. **Data Cleaning:** Handling missing data, identifying compositional variables, and transforming raw variables. (`scripts/01_data_cleaning.R`)  
2. **Exploratory Data Analysis (EDA):** Summary statistics, correlation analysis, PCA, and graphical models. (`scripts/02_eda.R`)  
3. **Linear Modeling:** Variable selection, fitting linear regression models, checking assumptions, and model interpretation. (`scripts/03_modeling.R`)  
4. **Reporting:** Documenting key results, figures, and tables in `report/report_main.pdf`.  


