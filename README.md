# Sales Analysis and Interactive Dashboard

Analysis of revenue concentration and product catalogue behaviour for an online retailer, built with R. The project has two parts: an exploratory analysis (EDA) of UK sales and an interactive Shiny dashboard to explore any country.

![Total revenue by country](figures/01_revenue_by_country.png)

## Key findings


- **The UK dominates revenue:** 84.8% of total revenue, which is why the exploratory analysis focuses on it.
- **Strong seasonality:** revenue peaks in November and is lowest in February.
- **Revenue is concentrated:** 850 products (21.5% of the catalog) generate 80% of UK revenue.
- **A small group of products leads consistently:** 6 products reached the monthly top 5 in at least 3 of 12 months.

## Data

[Online Retail II](https://archive.ics.uci.edu/dataset/502/online+retail+ii) (Chen, D., UCI Machine Learning Repository, CC BY 4.0), downloaded from Kaggle. It contains the transactions of a UK-based online gift retailer. Prices are in pounds sterling.

**Period analysed:** December 2010 to November 2011, giving 12 complete months. The original data ends on 9 December 2011, so the last month is partial and excluded.

### Cleaning

`prepare_data.R` downloads the data and:

- keeps the 12-month period
- removes rows with a missing product description or quantity
- removes rows with a price of zero or less
- keeps only rows with a product code that starts with five digits, which drops non-product entries such as postage and fees

Cancellations (negative quantities) are kept, so they are subtracted from sales and revenue is **net**. Order counts exclude cancelled invoices.

## Analysis (`scripts/EDA.R`)

Focused on the United Kingdom:

1. Revenue by country
2. Monthly revenue trend
3. Top 15 products by revenue
4. Revenue concentration curve: how many products generate 80% of revenue (the list is saved in `data/uk_top_products_80.csv`)
5. Products that are consistently in the monthly top 5
6. When those consistent products sell most

The script also prints summary statistics. Plots are saved in `figures/`.

## Dashboard (`app.R`)

Interactive Shiny dashboard with filters for **country**, **number of top products** and **revenue threshold**.

- KPIs: total revenue, average monthly revenue and the number of products needed to reach the chosen revenue threshold
- Monthly revenue trend
- Revenue concentration curve
- Top products by revenue

With the United Kingdom and an 80% threshold, the dashboard numbers match the EDA.

## Project structure

```
├── app.R                  # Shiny dashboard
├── scripts/
│   ├── prepare_data.R     # Download, clean and aggregate the data
│   └── EDA.R              # Exploratory analysis
├── data/                  # sales.csv, orders.csv (raw files are not tracked)
└── figures/               # Plots produced by EDA.R
```

## How to run

1. Open the project in RStudio, using the `.Rproj` file so the working directory is the project folder.
2. Install the packages:

```r
install.packages(c("tidyverse", "lubridate", "scales", "shiny", "shinydashboard"))
```

3. Prepare the data (downloads about 15 MB):

```r
source("scripts/prepare_data.R")
```

4. Run the analysis:

```r
source("scripts/EDA.R")
```

5. Start the dashboard:

```r
shiny::runApp()
```

## Limitations

- Only one year of data, so seasonal patterns cannot be confirmed across years.
- The product-code filter is a simple rule and may remove a few legitimate or keep a few non-product entries.
- Product names are used as identifiers, so the same product with slightly different descriptions would count as separate items.
- No customer-level analysis; the data has customer IDs, but many are missing.

## Tools

R, tidyverse, ggplot2, Shiny, shinydashboard.