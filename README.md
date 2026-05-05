# 🚗 Traffic Stability Analysis using Look-Ahead Range (LAR)

## 📌 Overview
This project analyzes the impact of **Look-Ahead Range (LAR)** on traffic flow stability by comparing **human-driven** and **automated vehicle (AV)** lanes.

The analysis includes:
- Descriptive statistics
- Visualization (boxplots, histograms, trends)
- Statistical hypothesis testing
- Regression modeling
- Correlation analysis
- Diminishing returns evaluation

The goal is to understand how increasing LAR affects:
- Speed Variance
- Stability Margin
- Stabilization Time

---

## 📂 Dataset
The script automatically loads multiple CSV files matching:

Each file represents simulation results for different traffic scenarios.

### Key Features Used:
- `Lane_Type` → Human / Automated (with LAR levels)
- `Peak_Speed_Variance`
- `Amplification_Factor`
- `Settling_Time_sec`

---

## ⚙️ Setup & Requirements

### 📦 R Libraries
Install required packages:

```r
install.packages(c("rstatix", "car", "ggplot2", "plotly"))