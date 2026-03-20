# Credit Risk Modeling – LendingClub (R)

## 📌 Objective

Develop a machine learning model to predict borrower default risk using LendingClub loan data and identify key drivers of default behavior.

---

## 📊 Dataset

* Source: LendingClub (Kaggle)
* Time period: 2007–2018
* Initial size: 2M+ observations, 150+ features
* Final dataset: ~83K observations, 27 variables

The dataset includes financial, behavioral, and demographic features of borrowers.

---

## 🧹 Data Preparation

Key preprocessing steps included:

* Random sampling (100K observations) to reduce computation
* Removal of:

  * Redundant identifiers
  * High-missing-value variables (>30%)
  * High-cardinality categorical variables
* Feature engineering:

  * Average FICO score
  * Credit tenure (months)
  * Loan issue month/year
* Handling missing values and outliers
* Removal of post-loan variables to prevent data leakage

Final dataset contained clean, model-ready features with no missing values.

---

## 📈 Exploratory Data Analysis

Key insights:

* Majority of loans are **fully paid or current**, with a smaller portion defaulting
* **Longer loan terms (60 months)** show higher default risk
* **Debt-to-income ratio increases** with number of credit lines
* Default rates peaked around 2015 and declined afterward
* Average borrower FICO score ≈ 700

---

## 🤖 Models Used

Three classification models were implemented:

* Logistic Regression
* K-Nearest Neighbors (KNN)
* Decision Tree

### Model Selection Criteria:

Focus on **maximizing default detection (recall/sensitivity)** while maintaining reasonable overall performance.

---

## 📊 Model Performance

| Model               | Accuracy | Sensitivity (Recall) | Balanced Accuracy |
| ------------------- | -------- | -------------------- | ----------------- |
| Logistic Regression | 66.05%   | **61.27%**           | 64.26%            |
| KNN                 | 63.17%   | 43.01%               | 55.6%             |
| Decision Tree       | 76.49%   | 27.37%               | 58.03%            |

👉 **Logistic Regression selected as the best model** due to highest ability to detect defaults.

---

## 🔑 Key Predictors of Default

Significant variables influencing default risk:

* ↑ Interest Rate → higher risk
* ↑ Debt-to-Income Ratio → higher risk
* ↑ Credit Inquiries → higher risk
* ↓ Annual Income → lower risk
* ↑ Monthly Installment → higher risk
* ↓ FICO Score → higher risk
* Longer loan term (60 months) → higher risk
* Missing employment data → strong risk signal

---

## ⚙️ Techniques Used

* Data preprocessing & feature engineering
* SMOTE for class imbalance
* Train/test split (70/30)
* Cross-model comparison
* Logistic regression interpretation

---

## 🛠️ Tools & Libraries

* R
* dplyr
* caret
* SMOTE (DMwR / ROSE)

---

## ⚠️ Limitations

* Advanced models (XGBoost, Random Forest) not implemented
* Dataset limited to pre-2018 period
* Macroeconomic trends not fully incorporated
* Imbalanced dataset challenges

---

## 📌 Key Takeaway

Logistic regression, despite being simple, proved highly effective in detecting default risk when optimized for recall.

The project highlights the importance of **feature engineering, class imbalance handling, and model selection based on business objectives** in credit risk modeling.

---

## 🔗 Data Source

https://www.kaggle.com/datasets/wordsforthewise/lending-club
