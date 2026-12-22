library(tidyverse)
library(lubridate)
library(scales)

pound <- "\u00a3"

dir.create("figures", showWarnings = FALSE)

sales <- read_csv("data/sales.csv") %>%
  mutate(year_month = floor_date(invoice_date, "month"))

orders <- read_csv("data/orders.csv")

uk_sales <- sales %>% filter(Country == "United Kingdom")
uk_orders <- orders %>% filter(Country == "United Kingdom")

cat("\n=== DATA OVERVIEW ===\n")
cat("Total UK records:", nrow(uk_sales), "\n")
cat("Date range:", format(range(uk_sales$invoice_date)), "\n")
cat("Total unique products:", n_distinct(uk_sales$Description), "\n\n")


# =============================================================================
# PLOT 1: Total revenue by country (Global context)
# =============================================================================

revenue_by_country <- sales %>%
  group_by(Country) %>%
  summarise(total_revenue = sum(revenue)) %>%
  arrange(desc(total_revenue))

p1 <- revenue_by_country %>%
  slice_head(n = 15) %>%
  ggplot(aes(x = reorder(Country, total_revenue), y = total_revenue)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste0(pound, round(total_revenue / 1000, 1), "K")),
            hjust = -0.1, size = 3) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(prefix = pound, scale = 1e-3, suffix = "K"),
                     expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Total Revenue by Country",
       subtitle = "Top 15 countries, Dec 2010 to Nov 2011",
       x = NULL, y = "Total Revenue") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))

print(p1)
ggsave("figures/01_revenue_by_country.png", p1, width = 10, height = 6, dpi = 300)

# =============================================================================
# PLOT 2: UK Revenue Evolution Over Time
# =============================================================================

uk_monthly_total <- uk_sales %>%
  group_by(year_month) %>%
  summarise(monthly_revenue = sum(revenue))

p2 <- uk_monthly_total %>%
  ggplot(aes(x = year_month, y = monthly_revenue)) +
  geom_line(color = "#c41e3a", linewidth = 1.5) +
  geom_point(color = "#c41e3a", size = 3) +
  scale_y_continuous(labels = dollar_format(prefix = pound, scale = 1e-3, suffix = "K"),
                     limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.1))) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b %Y") +
  labs(title = "UK: Monthly Revenue",
       subtitle = "December 2010 to November 2011",
       x = "Month", y = "Revenue") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank())

print(p2)
ggsave("figures/02_uk_revenue_evolution.png", p2, width = 12, height = 7, dpi = 300)


# =============================================================================
# PLOT 3: UK Top 15 Best-Selling Products
# =============================================================================

uk_top_products <- uk_sales %>%
  group_by(Description) %>%
  summarise(total_revenue = sum(revenue),
            total_units = sum(units)) %>%
  arrange(desc(total_revenue)) %>%
  slice_head(n = 15)

p3<- uk_top_products %>%
  ggplot(aes(x = reorder(Description, total_revenue), y = total_revenue)) +
  geom_col(fill = "#c41e3a") +
  geom_text(aes(label = paste0(pound, round(total_revenue / 1000, 1), "K")),
            hjust = -0.1, size = 3) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(prefix = pound, scale = 1e-3, suffix = "K"),
                     expand = expansion(mult = c(0, 0.15))) +
  labs(title = "UK: Top 15 Products by Revenue",
       subtitle = "December 2010 to November 2011",
       x = NULL, y = "Net revenue") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text.y = element_text(size = 9))

print(p3)
ggsave("figures/03_uk_top15_products.png", p3, width = 10, height = 7, dpi = 300)


# =============================================================================
# PLOT 4: Cumulative Revenue Concentration
# =============================================================================

uk_cumulative <- uk_sales %>%
  group_by(Description) %>%
  summarise(total_revenue = sum(revenue)) %>%
  filter(total_revenue > 0) %>%   # drop products whose returns cancel their sales
  arrange(desc(total_revenue)) %>%
  mutate(cumulative_pct = cumsum(total_revenue) / sum(total_revenue) * 100,
         product_pct = row_number() / n() * 100)

threshold <- 80

n_products <- which(uk_cumulative$cumulative_pct >= threshold)[1]
share <- round(uk_cumulative$product_pct[n_products], 1)

p4 <- ggplot(uk_cumulative, aes(x = product_pct, y = cumulative_pct)) +
  geom_line(color = "#012169", linewidth = 1.5) +
  geom_hline(yintercept = threshold, linetype = "dashed", color = "#c41e3a") +
  geom_vline(xintercept = share, linetype = "dashed", color = "#c41e3a") +
  annotate("point", x = share, y = threshold, size = 4, color = "#c41e3a") +
  scale_x_continuous(labels = percent_format(scale = 1)) +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  labs(title = "UK: Revenue Concentration",
       subtitle = paste0(n_products, " products (", share,
                         "% of the catalogue) generate ", threshold, "% of revenue"),
       x = "Share of products (ranked by revenue)",
       y = "Cumulative share of revenue") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))

print(p4)
ggsave("figures/04_uk_revenue_concentration.png", p4, width = 10, height = 6, dpi = 300)

# Which products make up that share?
top_share <- uk_cumulative %>% slice_head(n = n_products)

cat(n_products, "products make", threshold, "% of UK revenue\n")
View(top_share)
write_csv(top_share, "data/uk_top_products_80.csv")
# =============================================================================
# PLOT 5: Top 5 Product Stability by Month
# =============================================================================

uk_monthly_top5 <- uk_sales %>%
  group_by(year_month, Description) %>%
  summarise(monthly_revenue = sum(revenue), .groups = "drop") %>%
  group_by(year_month) %>%
  slice_max(monthly_revenue, n = 5, with_ties = FALSE) %>%
  mutate(rank = row_number()) %>%
  ungroup()

top5_frequency <- uk_monthly_top5 %>%
  count(Description, name = "months_in_top5", sort = TRUE)

p5 <- top5_frequency %>%
  filter(months_in_top5 >= 3) %>%
  ggplot(aes(x = reorder(Description, months_in_top5), y = months_in_top5)) +
  geom_col(fill = "#012169") +
  coord_flip() +
  scale_y_continuous(breaks = 0:12) +
  labs(title = "UK: Most Consistent Top Products",
       subtitle = "Products in the monthly top 5 (by revenue) in at least 3 of 12 months",
       x = NULL, y = "Months in top 5") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))

print(p5)
ggsave("figures/05_uk_top5_stability.png", p5, width = 10, height = 6, dpi = 300)


# =============================================================================
# PLOT 6: When do the consistent products sell?
# =============================================================================

consistent <- top5_frequency %>% filter(months_in_top5 >= 3)

product_months <- uk_sales %>%
  filter(Description %in% consistent$Description) %>%
  group_by(Description, year_month) %>%
  summarise(revenue = sum(revenue), .groups = "drop") %>%
  complete(Description, year_month = unique(uk_sales$year_month),
           fill = list(revenue = 0)) %>%
  group_by(Description) %>%
  mutate(peak = revenue == max(revenue)) %>%
  ungroup()

p6 <- ggplot(product_months, aes(year_month, revenue, fill = peak)) +
  geom_col() +
  facet_wrap(~ Description, ncol = 2, scales = "free_y") +
  scale_fill_manual(values = c("grey70", "#c41e3a"), guide = "none") +
  scale_y_continuous(labels = dollar_format(prefix = pound)) +
  labs(title = "UK: When Do the Consistent Products Sell?",
       subtitle = "Monthly net revenue, Dec 2010 (left) to Nov 2011 (right); peak month in red",
       x = NULL, y = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank())

print(p6)
ggsave("figures/06_uk_consistent_products_monthly.png", p6,
       width = 12, height = 8, dpi = 300)
# =============================================================================
# SUMMARY STATISTICS
# =============================================================================

cat("\n\n========================================")
cat("\n           ANALYSIS SUMMARY             ")
cat("\n========================================\n")

cat("\n=== SUMMARY STATISTICS (Dec 2010 to Nov 2011) ===\n")

total_revenue <- sum(sales$revenue)
uk_revenue <- sum(uk_sales$revenue)
total_orders <- sum(uk_orders$orders)

peak <- uk_monthly_total %>% slice_max(monthly_revenue, n = 1)
low <- uk_monthly_total %>% slice_min(monthly_revenue, n = 1)

cat("Total revenue, all countries:", pound, comma(round(total_revenue)), "\n")
cat("UK revenue:", pound, comma(round(uk_revenue)),
    "(", round(uk_revenue / total_revenue * 100, 1), "% of total )\n")
cat("UK average monthly revenue:", pound, comma(round(mean(uk_monthly_total$monthly_revenue))), "\n")
cat("UK best month:", format(peak$year_month, "%b %Y"),
    "(", pound, comma(round(peak$monthly_revenue)), ")\n")
cat("UK weakest month:", format(low$year_month, "%b %Y"),
    "(", pound, comma(round(low$monthly_revenue)), ")\n")
cat("UK orders:", comma(total_orders), "\n")
cat("UK average order value:", pound, round(uk_revenue / total_orders, 2), "\n")
cat("UK products sold:", nrow(uk_cumulative), "\n")
cat(n_products, "products (", share, "% ) make", threshold, "% of UK revenue\n")
cat("Products in the monthly top 5 in 3+ months:",
    sum(top5_frequency$months_in_top5 >= 3), "\n")