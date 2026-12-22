library(tidyverse)
library(lubridate)

dir.create("data", showWarnings = FALSE)
options(timeout = 600)   # the file is large

if (!file.exists("data/online_retail_II.csv")) {
  download.file(
    "https://www.kaggle.com/api/v1/datasets/download/mashlyn/online-retail-ii-uci",
    "data/raw.zip", mode = "wb"
  )
  unzip("data/raw.zip", exdir = "data")
}

raw <- read_csv("data/online_retail_II.csv",
                col_types = cols(Invoice = "c", StockCode = "c"))

clean <- raw %>%
  mutate(invoice_date = as.Date(InvoiceDate)) %>%
  filter(
    invoice_date >= ymd("2010-12-01"),
    invoice_date <= ymd("2011-11-30"),
    !is.na(Description), !is.na(Quantity), Price > 0,
    str_detect(StockCode, "^\\d{5}")   # drops postage, fees, manual entries
  )

sales <- clean %>%
  group_by(invoice_date, Country, Description) %>%
  summarise(revenue = sum(Quantity * Price), units = sum(Quantity),
            .groups = "drop")

orders <- clean %>%
  filter(!str_starts(Invoice, "C")) %>%
  group_by(invoice_date, Country) %>%
  summarise(orders = n_distinct(Invoice), .groups = "drop")

write_csv(sales, "data/sales.csv")
write_csv(orders, "data/orders.csv")