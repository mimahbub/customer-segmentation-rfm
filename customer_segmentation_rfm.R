#' ---
#' title: "Customer Segmentation of an Online Retailer Using RFM Analysis and K-Means Clustering in R"
#' author: "Md Monirul Islam Mahbub"
#' date: "`r format(Sys.Date(), '%B %d, %Y')`"
#' output: word_document
#' ---

#' **Department of Data Science, Monroe University, King Graduate School**
#'

#+ setup, include=FALSE
# HOW TO RUN
# Open this script in RStudio and choose File > Compile Report (Ctrl+Shift+K)
# to build the Word report. The data file path is set in `data_file` below.
knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE,
                      fig.width = 6.5, fig.height = 3.8, dpi = 150)

# Helpers for formatting numbers, dates, and p-values inside the report text
num       <- function(x) formatC(x, format = "d", big.mark = ",")
money     <- function(x) paste0("\u00a3", formatC(x, format = "f", digits = 0,
                                                  big.mark = ","))
nice_date <- function(x) sub(" 0", " ", format(x, "%B %d, %Y"))
p_label   <- function(p) if (p < 0.001) "p < 0.001" else paste0("p = ", round(p, 3))

# Plain-language label for a correlation coefficient
r_word <- function(r) {
  paste(ifelse(abs(r) >= 0.7, "strong", ifelse(abs(r) >= 0.4, "moderate", "weak")),
        ifelse(r > 0, "positive", "negative"))
}

# Skewness of a numeric vector (the average cubed z-score)
skew <- function(x) mean(((x - mean(x)) / sd(x))^3)

# One colour per chart, and a shared clean look for all of them
chart_cols <- c(monthly = "#0F766E", weekday = "#4F46E5", hour = "#D97706",
                country = "#E11D48", spend = "#7C3AED", spendlog = "#0284C7",
                pareto = "#EA580C", cancel = "#DC2626", rfm_raw = "#DB2777",
                rfm_log = "#65A30D", elbow = "#92400E", silhouette = "#1E40AF")

# Tables: give every column enough room in the Word file. Pandoc sets the column
# widths from the dashes in the line under the header, so this rewrites that line
# to match the longest word in the header and the longest value in each column.
kable <- function(x, ...) {
  out   <- knitr::kable(x, ...)
  lines <- as.character(out)
  sep   <- grep("^\\|[-:|]+\\|$", lines)[1]
  if (is.na(sep) || sep < 2) return(out)
  cells_of <- function(l) strsplit(sub("^\\|", "", sub("\\|$", "", l)), "|", fixed = TRUE)[[1]]
  hdr   <- trimws(cells_of(lines[sep - 1]))
  rows  <- lines[(sep + 1):length(lines)]
  rows  <- lapply(rows[startsWith(rows, "|")], function(l) trimws(cells_of(l)))
  long_word <- function(s) max(nchar(strsplit(s, " ")[[1]]))
  w <- sapply(seq_along(hdr), function(j) {
    vals <- sapply(rows, function(r) r[j])
    max(long_word(hdr[j]) + 8, min(max(nchar(vals)), 36) + 5)
  })
  w   <- pmax(4, round(120 * w / sum(w)))
  old <- cells_of(lines[sep])
  new <- mapply(function(cell, n) {
    paste0(ifelse(startsWith(cell, ":"), ":", "-"), strrep("-", n - 2),
           ifelse(endsWith(cell, ":"), ":", "-"))
  }, old, w)
  out[sep] <- paste0("|", paste(new, collapse = "|"), "|")
  out
}

theme_report <- function() {
  theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          axis.title = element_text(colour = "grey25"),
          axis.text = element_text(colour = "grey35"))
}

#'
#' # Introduction
#'
#' Retailers collect a lot of purchase data, but a long list of invoices does not say much by itself. What a business really wants to know is who its customers are and how they behave. This report works through that question with a real transaction dataset, using R. I follow the six phases of the project rubric, and this part covers the problem understanding phase, the data preparation phase, the exploratory data analysis phase, the setup phase, the modeling phase, and the evaluation phase. The report ends with a short conclusion.

#'
#' # Problem Understanding Phase
#'
#' ## Problem Statement
#'
#' An online retailer serves thousands of customers, but treating all of them the same way is wasteful. A customer who bought last week and spends a lot is not the same as a customer who bought once, two years ago. The business problem in this project is to find groups of customers who behave alike, so that marketing and service effort can be aimed at each group in a sensible way. The statistical problem is an unsupervised learning task. I will measure each customer by recency, frequency, and monetary value (RFM), group the customers with K-Means clustering, and then describe what each group looks like.
#'
#' ## Research Questions
#'
#' Three questions guide the work. First, who are the retailer's most valuable customers, judged by how recently they bought, how often they buy, and how much they spend? Second, how many natural groups of customers exist in the data? Third, how do these groups differ from each other, and what would each group need from the business?
#'
#' ## Dataset Description
#'
#' The data is the Online Retail II dataset from the UCI Machine Learning Repository. It holds the transactions of a UK-based online retailer that sells mainly gift-ware, and many of its customers are wholesalers. The records run from December 1, 2009 to December 9, 2011, and they come in one Excel file with two sheets, one for each period. Each row is one product line on one invoice. Table 1 lists the eight variables.

#+ variable-table, echo=FALSE
variable_table <- data.frame(
  Variable = c("Invoice", "StockCode", "Description", "Quantity",
               "InvoiceDate", "Price", "CustomerID", "Country"),
  Type = c("Text", "Text", "Text", "Number",
           "Date and time", "Number", "Number", "Text"),
  Meaning = c("Invoice number. A leading C marks a cancellation.",
              "Product code.",
              "Product name.",
              "Number of units on the line.",
              "Date and time of the invoice.",
              "Price of one unit, in pounds sterling.",
              "Customer number, when the customer is known.",
              "Country where the customer lives.")
)
kable(variable_table, caption = "Table 1. Variables in the Online Retail II dataset")

#'
#' ## Choice of Method
#'
#' I chose RFM analysis with K-Means because it is simple, common in retail, and easy to explain to someone who is not a statistician. Each customer is reduced to three numbers, and K-Means then looks for groups of customers whose numbers are close together. The method needs one row per customer, which is why most of the data preparation below is about getting from raw invoice lines to clean purchases that can be tied to a known customer.

#'
#' # Data Preparation Phase
#'
#' ## Loading the Data
#'
#' I read both sheets with the readxl package and stacked them into one table. The column Customer ID had a space in its name, so I renamed it to CustomerID to avoid trouble in later code.

#+ load-data
# Install once if needed:
# install.packages(c("readxl", "dplyr", "ggplot2", "scales"))
library(readxl)
library(dplyr)
library(ggplot2)
library(scales)
library(cluster)   # comes with R, no install needed

data_file <- "~/Downloads/online_retail_II.xlsx"

sheet1 <- read_excel(data_file, sheet = "Year 2009-2010")
sheet2 <- read_excel(data_file, sheet = "Year 2010-2011")

retail <- bind_rows(sheet1, sheet2) %>%
  rename(CustomerID = `Customer ID`)

#'
#' ## First Look at the Data
#'
#' The combined table has `r num(nrow(retail))` rows and `r ncol(retail)` columns.

#+ inspect
str(retail)
colSums(is.na(retail))

#+ problem-counts, echo=FALSE
non_product <- c("POST", "D", "DOT", "M", "m",
                 "ADJUST", "B", "S", "AMAZONFEE", "CRUK")
n_dup       <- sum(duplicated(retail))
n_price     <- sum(retail$Price <= 0)
n_cancel    <- sum(grepl("^C", retail$Invoice))
n_noid      <- sum(is.na(retail$CustomerID))
n_nonprod   <- sum(retail$StockCode %in% non_product)

#' The first look showed several things that needed attention. There were `r num(n_dup)` duplicate rows and `r num(n_price)` rows with a price of zero or less. A total of `r num(n_noid)` rows had no customer ID. The Invoice column is stored as text because some invoice numbers start with a letter: C marks a cancelled invoice (`r num(n_cancel)` rows) and A marks an accounting adjustment. Some stock codes were not products at all. For example, POST is postage and D is a discount, and these two stand with the other fee and manual-entry codes for `r num(n_nonprod)` rows.

#'
#' ## Cleaning Steps
#'
#' I removed exact duplicate rows, rows with a price of zero or less, adjustment invoices, and the stock codes that stand for fees or manual entries instead of products. These steps would be needed for any analysis of this dataset. For customer segmentation I made four more choices. I removed rows with no customer ID, because a customer cannot be placed in a group if we do not know who it is. I removed cancelled invoices so that the measures reflect completed purchases. I also kept only rows with a positive quantity. The fourth choice came from checking the largest orders. Several of them had been cancelled later. For example, an order of 60 wicker picnic baskets worth £38,970 and an order of 9,360 T-light holders each had a matching cancellation invoice. Because the cancellation invoices had already been removed, the original orders were still in the table, and they would have made some customers look like big spenders when they actually bought nothing. To deal with this in a general way, I matched each cancellation line to the most recent earlier purchase of the same product, in the same quantity, by the same customer, and removed that purchase as well. Finally, I created a Revenue column, which is quantity times price. Table 2 shows how many rows each step removed.

#+ cleaning
# Each step keeps its own table (r0 to r8) so that Table 2 can count the rows
r0 <- retail                                              # raw data
r1 <- distinct(r0)                                        # exact duplicates
r2 <- filter(r1, Price > 0)                               # zero or negative prices
r3 <- filter(r2, !grepl("^A", Invoice))                   # adjustment invoices
r4 <- filter(r3, !StockCode %in% non_product)             # fee and manual codes
r5 <- filter(r4, !is.na(CustomerID)) %>%                  # unknown customers
  mutate(row_id = row_number())

# Match each cancellation line to the latest earlier purchase of the same
# product, in the same quantity, by the same customer
cancel_lines <- r5 %>%
  filter(grepl("^C", Invoice)) %>%
  transmute(cancel_id = row_number(), CustomerID, StockCode,
            Quantity = -Quantity, cancel_date = InvoiceDate)

purchase_lines <- r5 %>%
  filter(!grepl("^C", Invoice), Quantity > 0) %>%
  select(row_id, CustomerID, StockCode, Quantity, InvoiceDate)

matched <- cancel_lines %>%
  inner_join(purchase_lines, by = c("CustomerID", "StockCode", "Quantity"),
             relationship = "many-to-many") %>%
  filter(InvoiceDate <= cancel_date) %>%
  group_by(cancel_id) %>%
  slice_max(InvoiceDate, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  distinct(row_id)

r6 <- filter(r5, !grepl("^C", Invoice))                   # cancelled invoices
r7 <- filter(r6, Quantity > 0)                            # other non-positive quantities
r8 <- filter(r7, !row_id %in% matched$row_id)             # purchases cancelled later

# Final table: one row per purchased product line, with revenue
retail_final <- r8 %>%
  select(-row_id) %>%
  mutate(CustomerID = as.character(CustomerID),
         Revenue    = Quantity * Price)

#+ cleaning-table, echo=FALSE
kept    <- c(nrow(r0), nrow(r1), nrow(r2), nrow(r3),
             nrow(r4), nrow(r5), nrow(r6), nrow(r7), nrow(r8))
removed <- -diff(kept)

cleaning_log <- data.frame(
  Step = c("Raw data, both sheets combined",
           "Removed duplicate rows",
           "Removed rows with price of zero or less",
           "Removed adjustment invoices (prefix A)",
           "Removed non-product stock codes",
           "Removed rows with no customer ID",
           "Removed cancelled invoices (prefix C)",
           "Removed other rows with quantity of zero or less",
           "Removed purchases that were cancelled later"),
  Rows_removed   = c("-", num(removed)),
  Rows_remaining = num(kept)
)
kable(cleaning_log,
      col.names = c("Step", "Rows removed", "Rows remaining"),
      align = c("l", "r", "r"),
      caption = "Table 2. Rows removed at each cleaning step")

#'
#' ## The Clean Table
#'
#' The matching of cancellations removed `r num(nrow(r7) - nrow(r8))` earlier purchases. After cleaning, the table has `r num(nrow(retail_final))` rows. They cover `r num(n_distinct(retail_final$Invoice))` invoices and `r num(n_distinct(retail_final$CustomerID))` customers, with purchases from `r nice_date(min(retail_final$InvoiceDate))` to `r nice_date(max(retail_final$InvoiceDate))`. Each remaining row is a completed purchase that belongs to a known customer, which is what the RFM measures in the setup phase need.

#+ final-check
dim(retail_final)
summary(retail_final[, c("Quantity", "Price", "Revenue")])

#'
#' ## Critical Discussion of Data Preparation
#'
#' Cleaning always involves choices, and some of mine have a cost. The biggest is the removal of rows with no customer ID, which was about `r round(100 * (nrow(r4) - nrow(r5)) / nrow(r4), 1)` percent of the data after the first cleaning steps. The results will describe only customers who can be identified, and buyers who are not recorded by ID are left out. Removing cancelled invoices keeps the focus on completed purchases, but it also means that returns, which could say something about customer behavior, are not studied here. The matching of cancellations to original purchases only catches cancellations that repeat the original quantity exactly, so purchases that were later cancelled in part may still be in the table. Many customers in this dataset are wholesalers, so a few very large orders are likely, and these could pull the clusters toward them. I will look at this in the exploratory phase and handle it in the setup phase, most likely with a log transformation of the RFM measures. Finally, the data comes from one retailer in one period, so the groups I find describe this business and should not be treated as general rules about online shoppers.

#'
#' # Exploratory Data Analysis Phase
#'
#' Before building any model I want to see what the data looks like. This phase starts with the overall size of the clean data, then looks at time, countries, and products, then at the customers themselves, and it ends with two statistical tests. All figures and tables use the clean table from the previous phase.

#'
#' ## Overview of the Clean Data

#+ eda-overview
invoice_totals <- retail_final %>%
  group_by(Invoice) %>%
  summarise(OrderValue = sum(Revenue), .groups = "drop")

n_cust    <- n_distinct(retail_final$CustomerID)
n_inv     <- nrow(invoice_totals)
total_rev <- sum(retail_final$Revenue)
avg_order <- mean(invoice_totals$OrderValue)

overview <- data.frame(
  Measure = c("Customers", "Invoices", "Products (stock codes)", "Countries",
              "Total revenue", "Average order value"),
  Value   = c(num(n_cust), num(n_inv),
              num(n_distinct(retail_final$StockCode)),
              num(n_distinct(retail_final$Country)),
              money(total_rev), money(avg_order))
)
kable(overview, caption = "Table 3. Overview of the clean data")

vars <- retail_final[, c("Quantity", "Price", "Revenue")]
desc_stats <- data.frame(
  Variable = names(vars),
  Mean     = sapply(vars, mean),
  Median   = sapply(vars, median),
  SD       = sapply(vars, sd),
  Skewness = sapply(vars, skew),
  row.names = NULL
)
kable(desc_stats, digits = 2,
      caption = "Table 4. Summary statistics of the main numeric variables")

#' Table 3 shows that the clean data holds `r num(n_cust)` customers who placed `r num(n_inv)` orders worth `r money(total_rev)` in total, which is an average of `r money(avg_order)` per order. Table 4 gives the usual summary statistics. For all three variables the mean sits well above the median, and the skewness values (`r paste(round(desc_stats$Skewness, 1), collapse = ", ")` for quantity, price, and revenue) are large and positive, so a small number of very large values pull the averages up.

#'
#' ## Sales Over Time

#+ eda-monthly, fig.cap="Figure 1. Monthly revenue"
monthly <- retail_final %>%
  mutate(Month = as.Date(format(InvoiceDate, "%Y-%m-01"))) %>%
  group_by(Month) %>%
  summarise(Revenue = sum(Revenue), .groups = "drop")

ggplot(monthly, aes(Month, Revenue)) +
  geom_area(fill = chart_cols["monthly"], alpha = 0.15) +
  geom_line(colour = chart_cols["monthly"], linewidth = 1) +
  geom_point(colour = chart_cols["monthly"], size = 2) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  scale_y_continuous(labels = label_comma()) +
  labs(x = NULL, y = "Revenue (GBP)") +
  theme_report() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#+ eda-weekday, fig.cap="Figure 2. Number of orders by day of the week"
day_names <- c("Monday", "Tuesday", "Wednesday", "Thursday",
               "Friday", "Saturday", "Sunday")
orders_day <- retail_final %>%
  mutate(DayNum = as.integer(format(InvoiceDate, "%u"))) %>%
  group_by(DayNum) %>%
  summarise(Orders = n_distinct(Invoice), .groups = "drop")
orders_day$Day <- factor(day_names[orders_day$DayNum], levels = day_names)

ggplot(orders_day, aes(Day, Orders)) +
  geom_col(fill = chart_cols["weekday"], width = 0.7) +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(labels = label_comma()) +
  labs(x = NULL, y = "Number of orders") +
  theme_report()

#+ eda-hour, fig.cap="Figure 3. Number of orders by hour of the day"
orders_hour <- retail_final %>%
  mutate(Hour = as.integer(format(InvoiceDate, "%H"))) %>%
  group_by(Hour) %>%
  summarise(Orders = n_distinct(Invoice), .groups = "drop")

ggplot(orders_hour, aes(Hour, Orders)) +
  geom_col(fill = chart_cols["hour"], width = 0.8) +
  scale_x_continuous(breaks = seq(6, 20, by = 2)) +
  scale_y_continuous(labels = label_comma()) +
  labs(x = "Hour of the day", y = "Number of orders") +
  theme_report()

peak_row     <- monthly[which.max(monthly$Revenue), ]
peak_month   <- format(peak_row$Month, "%B %Y")
busiest_day  <- as.character(orders_day$Day[which.max(orders_day$Orders)])
busiest_hour <- orders_hour$Hour[which.max(orders_hour$Orders)]

#' Figure 1 shows monthly revenue. The highest month was `r peak_month`, with `r money(peak_row$Revenue)`. The line moves up and down through the year, so seasonality has to be kept in mind. The last point, December 2011, covers only the first nine days of the month, so its low value is not a real drop. Figures 2 and 3 show when customers place orders: `r busiest_day` is the busiest day of the week, and the busiest hour is `r busiest_hour`:00.

#'
#' ## Countries and Products

#+ eda-countries, fig.cap="Figure 4. Ten largest countries by revenue, outside the United Kingdom"
by_country <- retail_final %>%
  group_by(Country) %>%
  summarise(Revenue = sum(Revenue), .groups = "drop") %>%
  arrange(desc(Revenue))

top_non_uk <- by_country %>%
  filter(Country != "United Kingdom") %>%
  head(10)

ggplot(top_non_uk, aes(reorder(Country, Revenue), Revenue)) +
  geom_col(fill = chart_cols["country"], width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = label_comma()) +
  labs(x = NULL, y = "Revenue (GBP)") +
  theme_report() +
  theme(panel.grid.major.x = element_line(colour = "grey90"),
        panel.grid.major.y = element_blank())

uk_share <- 100 * sum(by_country$Revenue[by_country$Country == "United Kingdom"]) /
  sum(by_country$Revenue)

#+ eda-products
top_products <- retail_final %>%
  group_by(StockCode) %>%
  summarise(Product = Description[!is.na(Description)][1],
            Units = sum(Quantity),
            Revenue = sum(Revenue), .groups = "drop") %>%
  arrange(desc(Revenue)) %>%
  head(10)

kable(top_products, digits = 0, format.args = list(big.mark = ","),
      caption = "Table 5. Ten products with the highest revenue")

#' The United Kingdom brings in `r round(uk_share, 1)` percent of all revenue, so Figure 4 shows only the ten largest countries outside the UK, and `r top_non_uk$Country[1]` leads among them. Because one country dominates so strongly, country is unlikely to be a useful way to separate customers, and it is not part of the RFM measures anyway. Table 5 lists the ten products with the highest revenue, and the top one is `r tolower(top_products$Product[1])`.

#'
#' ## Customer Spending Behavior

#+ eda-customers
customer_summary <- retail_final %>%
  group_by(CustomerID) %>%
  summarise(Orders = n_distinct(Invoice),
            Spend = sum(Revenue),
            Country = first(Country), .groups = "drop")

skew_raw <- skew(customer_summary$Spend)
skew_log <- skew(log(customer_summary$Spend))

#+ eda-spend-raw, fig.cap="Figure 5. Total spend per customer, original scale"
ggplot(customer_summary, aes(Spend)) +
  geom_histogram(bins = 40, fill = chart_cols["spend"],
                 colour = "white", linewidth = 0.2) +
  scale_x_continuous(labels = label_comma()) +
  labs(x = "Total spend per customer (GBP)", y = "Number of customers") +
  theme_report()

#+ eda-spend-log, fig.cap="Figure 6. Total spend per customer, log scale"
ggplot(customer_summary, aes(Spend)) +
  geom_histogram(bins = 40, fill = chart_cols["spendlog"],
                 colour = "white", linewidth = 0.2) +
  scale_x_log10(labels = label_comma()) +
  labs(x = "Total spend per customer (GBP, log scale)", y = "Number of customers") +
  theme_report()

#+ eda-pareto, fig.cap="Figure 7. Share of revenue coming from the top customers"
pareto <- customer_summary %>%
  arrange(desc(Spend)) %>%
  mutate(CumShare = cumsum(Spend) / sum(Spend),
         CustomerShare = row_number() / n())

top20 <- 100 * pareto$CumShare[which(pareto$CustomerShare >= 0.2)[1]]

ggplot(pareto, aes(CustomerShare, CumShare)) +
  geom_area(fill = chart_cols["pareto"], alpha = 0.15) +
  geom_line(colour = chart_cols["pareto"], linewidth = 1.1) +
  geom_vline(xintercept = 0.2, linetype = "dashed", colour = "grey40") +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(x = "Share of customers (largest spenders first)",
       y = "Share of total revenue") +
  theme_report()

#+ eda-repeat
repeat_table <- customer_summary %>%
  mutate(Group = ifelse(Orders == 1, "One order only", "Two or more orders")) %>%
  group_by(Group) %>%
  summarise(Customers = n(), Median_spend = median(Spend), .groups = "drop") %>%
  mutate(Share_percent = 100 * Customers / sum(Customers))

kable(repeat_table, digits = 1, format.args = list(big.mark = ","),
      col.names = c("Group", "Customers", "Median spend (GBP)",
                    "Share of customers (%)"),
      caption = "Table 6. One-time and repeat customers")

pct_one    <- 100 * mean(customer_summary$Orders == 1)
med_orders <- median(customer_summary$Orders)

#' Customer spending is very uneven. The skewness of total spend per customer is `r round(skew_raw, 1)` on the original scale and `r round(skew_log, 1)` after taking logs (Figures 5 and 6), which supports using a log transformation in the setup phase. Figure 7 shows how concentrated the sales are: the top 20 percent of customers bring in `r round(top20, 1)` percent of the revenue. Table 6 splits customers by how often they ordered. About `r round(pct_one, 1)` percent placed only one order, while the median customer placed `r med_orders` orders.

#'
#' ## Returns and Cancellations

#+ eda-returns, fig.cap="Figure 8. Share of invoices that were cancellations, by month"
returns_monthly <- r4 %>%
  mutate(Month = as.Date(format(InvoiceDate, "%Y-%m-01")),
         Cancelled = grepl("^C", Invoice)) %>%
  group_by(Month) %>%
  summarise(Rate = 100 * n_distinct(Invoice[Cancelled]) / n_distinct(Invoice),
            .groups = "drop")

cancel_overall <- 100 * n_distinct(r4$Invoice[grepl("^C", r4$Invoice)]) /
  n_distinct(r4$Invoice)

ggplot(returns_monthly, aes(Month, Rate)) +
  geom_area(fill = chart_cols["cancel"], alpha = 0.12) +
  geom_line(colour = chart_cols["cancel"], linewidth = 1) +
  geom_point(colour = chart_cols["cancel"], size = 2) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  labs(x = NULL, y = "Cancelled invoices (%)") +
  theme_report() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#' I set the cancelled invoices aside during cleaning, but they still carry information. Across the data, about `r round(cancel_overall, 1)` percent of invoices are cancellations, and Figure 8 shows how that share moves from month to month. This is a useful business measure of its own, although I do not use it in the segmentation.

#'
#' ## Largest Orders

#+ eda-largest
largest <- retail_final %>%
  arrange(desc(Revenue)) %>%
  head(10) %>%
  select(Invoice, CustomerID, Country, Description, Quantity, Price, Revenue)

kable(largest, digits = 2, format.args = list(big.mark = ","),
      caption = "Table 7. Ten largest order lines by revenue")

#' Table 7 lists the ten largest order lines by revenue. The largest is worth `r money(largest$Revenue[1])` and is for `r tolower(largest$Description[1])`. Lines this large can come from bulk buying by wholesalers or from a single expensive item, so I keep them in the data for now. They will matter when I build the RFM table, because one big customer can dominate the monetary measure, and I will deal with this in the setup phase.

#'
#' ## Statistical Tests

#+ eda-tests
cor_res <- cor.test(customer_summary$Orders, customer_summary$Spend,
                    method = "spearman", exact = FALSE)

customer_summary$Group <- ifelse(customer_summary$Country == "United Kingdom",
                                 "United Kingdom", "Other countries")
wil_res <- wilcox.test(Spend ~ Group, data = customer_summary)

group_table <- customer_summary %>%
  group_by(Group) %>%
  summarise(Customers = n(), Median_spend = median(Spend), .groups = "drop")

kable(group_table, digits = 0, format.args = list(big.mark = ","),
      col.names = c("Group", "Customers", "Median spend (GBP)"),
      caption = paste("Table 8. Median spend per customer,",
                      "United Kingdom and other countries"))

med_uk    <- group_table$Median_spend[group_table$Group == "United Kingdom"]
med_other <- group_table$Median_spend[group_table$Group == "Other countries"]
sig_text  <- ifelse(wil_res$p.value < 0.05,
                    "a statistically significant difference",
                    "no statistically significant difference")

#' Two tests give the analysis a firmer base. First, the Spearman correlation between the number of orders and the total spend per customer is `r round(cor_res$estimate, 2)` (`r p_label(cor_res$p.value)`), so customers who order more often also tend to spend more, although the relationship is not perfect. Second, because spend is so skewed, I compared UK and non-UK customers with a Wilcoxon rank-sum test and not a t-test. The median spend is `r money(med_uk)` for UK customers and `r money(med_other)` for customers in other countries (Table 8), and the test shows `r sig_text` (`r p_label(wil_res$p.value)`).

#'
#' ## Critical Discussion of the Exploratory Analysis
#'
#' Three findings carry over to the setup phase. Spending is strongly right-skewed, so the RFM measures will be log-transformed before clustering. The United Kingdom dominates the sales, so the segmentation will rely on buying behavior and not on country. And because the data ends on December 9, 2011, I will measure recency from the day after the last invoice. The large wholesale orders stay in the data for now, but I will watch their effect on the clusters closely. The correlation and the group comparison describe this one retailer and show association only, so they do not prove why customers behave the way they do.

#'
#' # Setup Phase
#'
#' This phase turns the clean purchase table into what the clustering needs: one row for each customer, measured on a fair scale, and a sensible number of groups. I do not split the data into training and test sets, because clustering has no outcome to predict. Instead, I check the quality of the groups with silhouette and stability measures.

#'
#' ## Building the RFM Table

#+ setup-rfm
# The day after the last invoice is the "today" used to measure recency
snapshot_date <- as.Date(max(retail_final$InvoiceDate)) + 1

rfm <- retail_final %>%
  group_by(CustomerID) %>%
  summarise(Recency   = as.numeric(snapshot_date - as.Date(max(InvoiceDate))),
            Frequency = n_distinct(Invoice),
            Monetary  = sum(Revenue), .groups = "drop")

kable(head(rfm, 6), digits = 1,
      caption = "Table 9. First rows of the RFM table")

#' Each of the `r num(nrow(rfm))` customers is now one row. Recency is the number of days between the customer's last purchase and `r nice_date(snapshot_date)`, the day after the last invoice, so a small number means a recent buyer. Frequency is the number of invoices, and Monetary is the total amount spent. The typical customer last bought `r median(rfm$Recency)` days before that date, placed `r median(rfm$Frequency)` orders, and spent `r money(median(rfm$Monetary))`. The average spend of `r money(mean(rfm$Monetary))` is well above the median, which again shows how skewed spending is.

#'
#' ## Traditional RFM Scores and Groups

#+ setup-scores
# Score each measure from 1 (worst) to 5 (best); equal values get the same score
score5 <- function(x) pmin(5, ceiling(5 * rank(x, ties.method = "average") / length(x)))

rfm_scores <- rfm %>%
  mutate(R_score = score5(-Recency),
         F_score = score5(Frequency),
         M_score = score5(Monetary),
         Segment = case_when(
           R_score >= 4 & F_score >= 4 ~ "Champions",
           R_score <= 2 & F_score >= 3 ~ "At Risk",
           F_score >= 4                ~ "Loyal",
           R_score >= 4 & F_score <= 2 ~ "Recent",
           R_score <= 2 & F_score <= 2 ~ "Lost",
           TRUE                        ~ "Need attention"))

segment_table <- rfm_scores %>%
  group_by(Segment) %>%
  summarise(Customers        = n(),
            Median_recency   = median(Recency),
            Median_frequency = median(Frequency),
            Median_spend     = median(Monetary), .groups = "drop") %>%
  mutate(Share_percent = 100 * Customers / sum(Customers)) %>%
  arrange(desc(Customers)) %>%
  select(Segment, Customers, Share_percent, Median_recency,
         Median_frequency, Median_spend)

kable(segment_table, digits = 1, format.args = list(big.mark = ","),
      col.names = c("Group", "Customers", "Share of customers (%)",
                    "Median recency (days)", "Median frequency (orders)",
                    "Median spend (GBP)"),
      caption = "Table 10. Customer groups from simple RFM scoring rules")

#' As a simple benchmark, I scored every customer from 1 to 5 on each measure, using quintiles, where 5 is best (most recent, most frequent, highest spend). Customers with the same value get the same score. From the recency and frequency scores I then placed each customer in one of six business groups with plain rules (Table 10). Champions score 4 or 5 on both. At Risk customers used to order regularly (frequency score of 3 or more) but have not ordered lately (recency score of 1 or 2). Loyal customers order often but not very recently. Recent customers bought lately but only once or twice, and Lost customers are both inactive and infrequent. Everyone else is Need attention. The largest group is `r segment_table$Segment[1]`, with `r num(segment_table$Customers[1])` customers (`r round(segment_table$Share_percent[1], 1)` percent). This rule-based view is not the final model. I keep it for the evaluation phase, where K-Means has to show that it finds more than these simple rules do.

#'
#' ## Log Transformation

#+ setup-log
rfm_cols <- c("Recency", "Frequency", "Monetary")

rfm_log <- rfm
rfm_log[rfm_cols] <- lapply(rfm[rfm_cols], log)

skew_table <- data.frame(Measure   = rfm_cols,
                         Original  = sapply(rfm[rfm_cols], skew),
                         After_log = sapply(rfm_log[rfm_cols], skew),
                         row.names = NULL)

kable(skew_table, digits = 2,
      col.names = c("Measure", "Skewness, original", "Skewness, after log"),
      caption = "Table 11. Skewness of the RFM measures before and after the log transformation")

improved <- abs(skew_table$After_log) < abs(skew_table$Original)
near_zero <- abs(skew_table$After_log) < 1

#+ setup-hist-raw, fig.cap="Figure 9. RFM measures, original scale", fig.height=3
ggplot(stack(as.data.frame(rfm[rfm_cols])), aes(values)) +
  geom_histogram(bins = 40, fill = chart_cols["rfm_raw"],
                 colour = "white", linewidth = 0.2) +
  facet_wrap(~ ind, scales = "free", nrow = 1) +
  scale_x_continuous(labels = label_comma()) +
  labs(x = NULL, y = "Number of customers") +
  theme_report() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#+ setup-hist-log, fig.cap="Figure 10. RFM measures, log scale", fig.height=3
ggplot(stack(as.data.frame(rfm_log[rfm_cols])), aes(values)) +
  geom_histogram(bins = 40, fill = chart_cols["rfm_log"],
                 colour = "white", linewidth = 0.2) +
  facet_wrap(~ ind, scales = "free", nrow = 1) +
  labs(x = NULL, y = "Number of customers") +
  theme_report()

#' K-Means works with distances, so a few very large values can pull the groups out of shape. Figure 9 shows how stretched the three measures are on their original scale, and Figure 10 shows them after taking logs. The log transformation brought the skewness closer to zero for `r sum(improved)` of the three measures, and `r sum(near_zero)` of the three end up between -1 and 1, a range that is usually treated as roughly symmetric (Table 11). The transformed values are the ones I use for clustering.

#'
#' ## Correlation Between the Measures

#+ setup-cor
cor_mat <- cor(rfm_log[rfm_cols])

kable(data.frame(Measure = rownames(cor_mat), cor_mat, row.names = NULL),
      digits = 2,
      caption = "Table 12. Correlation between the log-transformed RFM measures")

r_fm <- cor_mat["Frequency", "Monetary"]
r_rf <- cor_mat["Recency", "Frequency"]
r_rm <- cor_mat["Recency", "Monetary"]

#' On the log scale, frequency and monetary value have a `r r_word(r_fm)` correlation (r = `r round(r_fm, 2)`), which is expected, because customers who order more often also spend more in total. Recency and frequency have a `r r_word(r_rf)` correlation (r = `r round(r_rf, 2)`), and recency and monetary value have a `r r_word(r_rm)` one (r = `r round(r_rm, 2)`). `r ifelse(abs(r_fm) >= 0.7, "Because frequency and monetary value overlap so much, the clustering will lean on them more than on recency, and I will keep this in mind when I read the clusters.", "The three measures are not so closely related that one of them would need to be dropped.")`

#'
#' ## Scaling

#+ setup-scale
# Standardize: mean 0 and standard deviation 1 for each measure
rfm_scaled <- as.data.frame(scale(rfm_log[rfm_cols]))

scaled_check <- data.frame(Mean = colMeans(rfm_scaled),
                           SD   = sapply(rfm_scaled, sd))
round(scaled_check, 3)

n_out <- sum(rowSums(abs(rfm_scaled) > 3) > 0)

#' After the log transformation, I standardized each measure so that it has a mean of 0 and a standard deviation of 1. This way no measure dominates only because of its units (days, orders, or pounds). `r num(n_out)` customers (`r round(100 * n_out / nrow(rfm_scaled), 1)` percent) lie more than three standard deviations from the mean on at least one measure. They are real customers, and the log transformation has already pulled their values in, so I keep them and will check their influence on the clusters in the modeling phase.

#'
#' ## Is the Data Suited to Clustering?

#+ setup-hopkins
# Hopkins statistic: about 0.5 means the points are spread at random,
# and values near 1 mean the points form clumps
hopkins_stat <- function(x, m = 500) {
  x <- as.matrix(x)
  n <- nrow(x)
  m <- min(m, n - 1)
  nearest <- function(p, data) min(sqrt(colSums((t(data) - p)^2)))
  
  # real customers: distance to the closest other customer
  idx    <- sample(n, m)
  d_real <- sapply(idx, function(i) nearest(x[i, ], x[-i, , drop = FALSE]))
  
  # random points inside the data range: distance to the closest customer
  random <- sapply(seq_len(ncol(x)), function(j) runif(m, min(x[, j]), max(x[, j])))
  d_rand <- apply(random, 1, nearest, data = x)
  
  sum(d_rand) / (sum(d_rand) + sum(d_real))
}

set.seed(617)
hopkins <- hopkins_stat(rfm_scaled)
hopkins

#' Clustering will always produce groups, even in data that has none, so I first checked whether this data has a real tendency to form clusters. The Hopkins statistic is `r round(hopkins, 2)`. A value of 0.5 would mean the customers are spread at random, and values close to 1 mean they form clear clumps. This result shows `r ifelse(hopkins >= 0.75, "a strong tendency to cluster", ifelse(hopkins > 0.5, "some tendency to cluster, though not a strong one", "no clear tendency to cluster"))`, so `r ifelse(hopkins > 0.5, "it makes sense to go on with K-Means.", "the groups I find should be read with extra care.")`

#'
#' ## Choosing the Number of Groups

#+ setup-k
set.seed(617)
k_values <- 2:8

# K-Means for each k, with 25 random starts to avoid a poor local solution
km_list <- lapply(k_values, function(k) kmeans(rfm_scaled, centers = k,
                                               nstart = 25, iter.max = 50))
wss <- sapply(km_list, function(m) m$tot.withinss)

# Average silhouette on a random sample of customers, to keep it fast
sil_idx  <- sample(nrow(rfm_scaled), min(2000, nrow(rfm_scaled)))
d_sample <- dist(rfm_scaled[sil_idx, ])
avg_sil  <- sapply(km_list, function(m) {
  mean(silhouette(m$cluster[sil_idx], d_sample)[, "sil_width"])
})

k_table <- data.frame(k = k_values, WSS = wss, Silhouette = avg_sil)

# A business can only act on a handful of groups, so choose within 3 to 6
in_range  <- k_values >= 3 & k_values <= 6
best_k    <- k_values[in_range][which.max(avg_sil[in_range])]
overall_k <- k_values[which.max(avg_sil)]

kable(k_table, digits = c(0, 0, 3), format.args = list(big.mark = ","),
      col.names = c("k", "Within-cluster sum of squares", "Average silhouette"),
      caption = "Table 13. Measures for each number of groups")

#+ setup-elbow, fig.cap="Figure 11. Elbow chart: total variation inside the groups"
ggplot(k_table, aes(k, WSS)) +
  geom_line(colour = chart_cols["elbow"], linewidth = 1) +
  geom_point(colour = chart_cols["elbow"], size = 2.5) +
  geom_vline(xintercept = best_k, linetype = "dashed", colour = "grey40") +
  scale_x_continuous(breaks = k_values) +
  scale_y_continuous(labels = label_comma()) +
  labs(x = "Number of groups (k)", y = "Within-cluster sum of squares") +
  theme_report()

#+ setup-silhouette, fig.cap="Figure 12. Average silhouette for each number of groups"
ggplot(k_table, aes(k, Silhouette)) +
  geom_line(colour = chart_cols["silhouette"], linewidth = 1) +
  geom_point(colour = chart_cols["silhouette"], size = 2.5) +
  geom_vline(xintercept = best_k, linetype = "dashed", colour = "grey40") +
  scale_x_continuous(breaks = k_values) +
  labs(x = "Number of groups (k)", y = "Average silhouette") +
  theme_report()

#' I tried every k from 2 to 8. The elbow chart (Figure 11) shows how the variation inside the groups falls as groups are added, and the silhouette chart (Figure 12) shows how well separated the groups are. The average silhouette is highest at k = `r overall_k`, with a value of `r round(max(avg_sil), 2)` (Table 13). Because a business can only act on a handful of groups, I limited the choice to between 3 and 6, and within that range k = `r best_k` has the best silhouette (`r round(max(avg_sil[in_range]), 2)`). I therefore use k = `r best_k` in the modeling phase. The dashed line in both charts marks this choice.

#'
#' ## Are the Groups Stable?

#+ setup-stability
# Adjusted Rand Index: 1 means two groupings are identical, 0 means chance level
adj_rand <- function(a, b) {
  tab      <- table(a, b)
  pairs    <- function(x) sum(choose(x, 2))
  index    <- pairs(tab)
  rows     <- pairs(rowSums(tab))
  cols     <- pairs(colSums(tab))
  expected <- rows * cols / choose(sum(tab), 2)
  (index - expected) / (0.5 * (rows + cols) - expected)
}

# Cluster 80 percent of the customers again, 20 times, and compare each result
# with the groups found on all customers
ref_cluster <- km_list[[which(k_values == best_k)]]$cluster
set.seed(617)
ari_values <- sapply(1:20, function(i) {
  idx <- sample(nrow(rfm_scaled), round(0.8 * nrow(rfm_scaled)))
  km  <- kmeans(rfm_scaled[idx, ], centers = best_k, nstart = 10, iter.max = 50)
  adj_rand(ref_cluster[idx], km$cluster)
})

stability <- data.frame(Statistic = c("Mean", "Lowest", "Highest"),
                        ARI = c(mean(ari_values), min(ari_values), max(ari_values)))

kable(stability, digits = 3,
      caption = "Table 14. Agreement between the groups found on repeated samples")

#' A good set of groups should not change much when the data changes a little. I clustered a random 80 percent of the customers 20 times and compared each result with the groups found on all customers, using the Adjusted Rand Index (Table 14). The mean agreement is `r round(mean(ari_values), 2)`, and the lowest is `r round(min(ari_values), 2)`. A value of 1 means identical groups, so the groups with k = `r best_k` are `r ifelse(mean(ari_values) >= 0.8, "very stable", ifelse(mean(ari_values) >= 0.6, "reasonably stable", "not very stable"))`.

#'
#' ## Critical Discussion of the Setup Phase
#'
#' Several choices in this phase shape the result. The snapshot date makes recency depend on the end of the data, so a customer would look different with a later date. The log transformation and standardization treat the three measures equally, although a business may value them differently. K-Means assumes groups that are roughly round and similar in size, which may not hold for real customer behavior, and the number of groups is partly a matter of judgement. The silhouette was calculated on a random sample of 2,000 customers to keep the computation fast. Finally, the stability check shows whether the groups can be repeated, not whether they are useful, and I judge their usefulness in the evaluation phase.

#'
#' # Modeling Phase
#'
#' In this phase I fit the final K-Means model with k = `r best_k` on the standardized RFM table and describe the groups it finds. Then I test how much the result depends on my choices. I look at three things: whether a simpler split into two groups would be enough, whether the extreme customers distort the groups, and whether a different method, hierarchical clustering, finds the same groups.

#'
#' ## The Final K-Means Model

#+ model-km
# Final model: the same standardized data as in the setup phase, with more starts
set.seed(617)
final_km <- kmeans(rfm_scaled, centers = best_k, nstart = 50, iter.max = 100)

# Number the groups by median spend, so Cluster 1 is always the biggest spenders
renumber <- function(cl, spend = rfm$Monetary) {
  ord <- order(tapply(spend, cl, median), decreasing = TRUE)
  match(cl, ord)
}

# "1 order" or "3 orders", for use inside the text
orders_txt <- function(n) paste(n, ifelse(n == 1, "order", "orders"))

cluster_names <- paste("Cluster", seq_len(best_k))
rfm_km <- rfm %>%
  mutate(Cluster = factor(cluster_names[renumber(final_km$cluster)],
                          levels = cluster_names))

# One colour for each cluster, used in every cluster chart
cluster_cols <- setNames(c("#0F766E", "#E11D48", "#4F46E5",
                           "#D97706", "#65A30D", "#92400E")[seq_len(best_k)],
                         cluster_names)

#' I ran K-Means on the three standardized measures with k = `r best_k` and 50 random starting points, and kept the best of the 50 runs. K-Means gives each group an arbitrary number, so I renumbered the groups by their median spend. Cluster 1 is therefore always the group that spends the most, and the last cluster is the group that spends the least.

#'
#' ## What the Clusters Look Like

#+ model-profile
profile <- rfm_km %>%
  group_by(Cluster) %>%
  summarise(Customers        = n(),
            Revenue          = sum(Monetary),
            Median_recency   = median(Recency),
            Median_frequency = median(Frequency),
            Median_spend     = median(Monetary), .groups = "drop") %>%
  mutate(Customer_share = 100 * Customers / sum(Customers),
         Revenue_share  = 100 * Revenue / sum(Revenue)) %>%
  select(Cluster, Customers, Customer_share, Revenue_share,
         Median_recency, Median_frequency, Median_spend)

kable(profile, digits = 1, format.args = list(big.mark = ","),
      col.names = c("Cluster", "Customers", "Share of customers (%)",
                    "Share of revenue (%)", "Median recency (days)",
                    "Median frequency (orders)", "Median spend (GBP)"),
      caption = "Table 15. Profile of each cluster")

top_cl <- profile[1, ]
low_cl <- profile[nrow(profile), ]
big_cl <- profile[which.max(profile$Customers), ]

#+ model-zchart, fig.cap="Figure 13. Average standardized RFM values in each cluster", fig.height=3.2
# Average of the standardized measures per cluster (0 = the overall average)
z_means <- aggregate(rfm_scaled, by = list(Cluster = rfm_km$Cluster), FUN = mean)
z_long  <- data.frame(Cluster = rep(z_means$Cluster, times = 3),
                      Measure = factor(rep(rfm_cols, each = best_k), levels = rfm_cols),
                      Value   = unlist(z_means[rfm_cols]))

ggplot(z_long, aes(Measure, Value, fill = Cluster)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  facet_wrap(~ Cluster, nrow = 1) +
  scale_fill_manual(values = cluster_cols, guide = "none") +
  labs(x = NULL, y = "Average standardized value") +
  theme_report() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_text(face = "bold"))

#+ model-sharechart, fig.cap="Figure 14. Share of customers and share of revenue in each cluster"
share_long <- data.frame(
  Cluster = rep(profile$Cluster, times = 2),
  Type    = factor(rep(c("Share of customers", "Share of revenue"), each = best_k),
                   levels = c("Share of customers", "Share of revenue")),
  Percent = c(profile$Customer_share, profile$Revenue_share))

ggplot(share_long, aes(Cluster, Percent, fill = Type)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = round(Percent)), position = position_dodge(width = 0.75),
            vjust = -0.4, size = 3, colour = "grey30") +
  scale_fill_manual(values = c("Share of customers" = "#0891B2",
                               "Share of revenue"   = "#F59E0B")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = NULL, y = "Percent", fill = NULL) +
  theme_report() +
  theme(legend.position = "top")

#' Table 15 describes the clusters in the original units. `r top_cl$Cluster` is the highest-spending group. It holds `r round(top_cl$Customer_share, 1)` percent of the customers but `r round(top_cl$Revenue_share, 1)` percent of the revenue, and its typical member last bought `r top_cl$Median_recency` days before the snapshot date, placed `r orders_txt(top_cl$Median_frequency)`, and spent `r money(top_cl$Median_spend)`. At the other end, `r low_cl$Cluster` has `r round(low_cl$Customer_share, 1)` percent of the customers and only `r round(low_cl$Revenue_share, 1)` percent of the revenue, with a typical member who last bought `r low_cl$Median_recency` days ago, placed `r orders_txt(low_cl$Median_frequency)`, and spent `r money(low_cl$Median_spend)`. The largest cluster is `r big_cl$Cluster`, with `r num(big_cl$Customers)` customers. Figure 13 shows the same differences on the standardized scale. A bar above zero means the cluster is above the overall average on that measure, and for recency a high bar means a long time since the last purchase, so a negative recency bar is the good one. Figure 14 sets each cluster's share of customers against its share of revenue, which shows where the business income really comes from.

#'
#' ## Seeing the Clusters

#+ model-pca, fig.cap="Figure 15. The clusters on the first two principal components"
# Principal components squeeze the three measures into two axes for plotting
pca     <- prcomp(rfm_scaled)
pca_var <- 100 * pca$sdev^2 / sum(pca$sdev^2)
pca_df  <- data.frame(PC1 = pca$x[, 1], PC2 = pca$x[, 2], Cluster = rfm_km$Cluster)

ggplot(pca_df, aes(PC1, PC2, colour = Cluster)) +
  geom_point(alpha = 0.45, size = 1) +
  scale_colour_manual(values = cluster_cols) +
  guides(colour = guide_legend(override.aes = list(alpha = 1, size = 3))) +
  labs(x = paste0("First component (", round(pca_var[1]), "% of the variation)"),
       y = paste0("Second component (", round(pca_var[2]), "% of the variation)"),
       colour = NULL) +
  theme_report()

#' Three measures cannot be drawn on a flat page, so Figure 15 uses principal components, which are new axes that keep as much of the variation as possible. The first two axes carry `r round(pca_var[1] + pca_var[2])` percent of the variation, so the picture is a fair summary. `r ifelse(avg_sil[k_values == best_k] < 0.5, paste0("The clusters touch each other along one continuous cloud and do not form separate islands. This fits the moderate average silhouette of ", round(avg_sil[k_values == best_k], 2), " from the setup phase: customer behavior changes gradually, and K-Means cuts the cloud into useful pieces."), paste0("The clusters are visibly apart from each other, which fits the average silhouette of ", round(avg_sil[k_values == best_k], 2), " from the setup phase."))`

#'
#' ## Would Two Groups Be Enough?

#+ model-k2
# The two-group solution from the setup phase, numbered by median spend as well
km2       <- km_list[[which(k_values == 2)]]
two_group <- factor(paste("Group", renumber(km2$cluster)))

two_profile <- rfm %>%
  mutate(Group = two_group) %>%
  group_by(Group) %>%
  summarise(Customers      = n(),
            Median_recency = median(Recency),
            Median_spend   = median(Monetary), .groups = "drop")

split_tab <- table(rfm_km$Cluster, two_group)
split_pct <- 100 * prop.table(split_tab, 1)
split_df  <- data.frame(Cluster   = rownames(split_tab),
                        Customers = as.vector(rowSums(split_tab)),
                        In_g1     = split_pct[, "Group 1"],
                        In_g2     = split_pct[, "Group 2"],
                        row.names = NULL)

kable(split_df, digits = 1, format.args = list(big.mark = ","),
      col.names = c("Cluster", "Customers",
                    "In Group 1 (%)", "In Group 2 (%)"),
      caption = "Table 16. How the clusters fall inside the two-group solution")

n_inside <- sum(pmax(split_df$In_g1, split_df$In_g2) >= 90)

#' In the setup phase the average silhouette was `r round(avg_sil[k_values == 2], 2)` for two groups and `r round(avg_sil[k_values == best_k], 2)` for k = `r best_k`. `r ifelse(avg_sil[k_values == 2] > avg_sil[k_values == best_k], "Two groups score higher, so it is fair to ask whether two groups would be enough.", "Two groups do not score higher, but a simpler split is still worth checking.")` The two-group solution puts `r num(two_profile$Customers[1])` customers in Group 1, whose typical member last bought `r two_profile$Median_recency[1]` days ago and spent `r money(two_profile$Median_spend[1])`, and `r num(two_profile$Customers[2])` customers in Group 2, with `r two_profile$Median_recency[2]` days and `r money(two_profile$Median_spend[2])`. That is mainly a split between active and inactive customers, which is useful but coarse. Table 16 shows where the `r best_k` clusters sit inside this split. `r ifelse(n_inside == best_k, "Every cluster lies almost entirely (90 percent or more) inside one of the two groups, so the clusters divide the two broad groups into smaller groups with different behavior, which gives the business more to act on.", paste0(n_inside, " of the ", best_k, " clusters lie almost entirely (90 percent or more) inside one of the two groups, and the others mix customers from both, so the larger solution brings out differences that the two-group split hides."))` I therefore keep k = `r best_k`.

#'
#' ## The Effect of Extreme Customers

#+ model-outliers
# Refit without the customers more than 3 standard deviations from the mean
out_flag <- rowSums(abs(rfm_scaled) > 3) > 0

set.seed(617)
km_trim  <- kmeans(rfm_scaled[!out_flag, ], centers = best_k,
                   nstart = 50, iter.max = 100)
ari_trim <- adj_rand(final_km$cluster[!out_flag], km_trim$cluster)
ari_trim

#' In the setup phase I kept `r num(n_out)` customers who lie more than three standard deviations from the mean on at least one measure and promised to check their influence. To do this I removed them, ran K-Means again with the same settings, and compared the new groups with the original ones for the remaining customers. The Adjusted Rand Index is `r round(ari_trim, 2)`, which means the extreme customers have `r ifelse(ari_trim >= 0.8, "very little", ifelse(ari_trim >= 0.6, "some", "a large"))` influence on the groups. `r ifelse(ari_trim >= 0.8, "I keep them in the model, because they are real customers and their presence does not change the picture.", ifelse(ari_trim >= 0.6, "The groups shift somewhat without them. I still keep them, because they are real customers, but I will read the clusters with this in mind.", "The groups are sensitive to these customers, so the results should be read with this in mind."))`

#'
#' ## Comparison with Hierarchical Clustering

#+ model-hier
# Ward's method builds the groups from the bottom up, joining the two closest
# groups at each step; here it is cut at the same number of groups
hc         <- hclust(dist(rfm_scaled), method = "ward.D2")
hc_cluster <- renumber(cutree(hc, k = best_k))
km_cluster <- as.integer(rfm_km$Cluster)

# Total variation inside the groups, so the two methods can be compared fairly
wss_of <- function(x, cl) {
  sum(sapply(unique(cl), function(g)
    sum(scale(x[cl == g, , drop = FALSE], scale = FALSE)^2)))
}

sil_of <- function(cl) mean(silhouette(cl[sil_idx], d_sample)[, "sil_width"])

method_tab <- data.frame(
  Method     = c("K-Means", "Hierarchical (Ward)"),
  WSS        = c(wss_of(rfm_scaled, km_cluster), wss_of(rfm_scaled, hc_cluster)),
  Silhouette = c(sil_of(km_cluster), sil_of(hc_cluster)),
  Smallest   = c(min(table(km_cluster)), min(table(hc_cluster))),
  Largest    = c(max(table(km_cluster)), max(table(hc_cluster))))

kable(method_tab, digits = c(0, 0, 3, 0, 0), format.args = list(big.mark = ","),
      col.names = c("Method", "Within-cluster sum of squares",
                    "Average silhouette", "Smallest cluster", "Largest cluster"),
      caption = "Table 17. K-Means and hierarchical clustering compared")

ari_methods <- adj_rand(km_cluster, hc_cluster)

cross <- as.data.frame.matrix(
  table(rfm_km$Cluster, factor(paste("Ward", hc_cluster),
                               levels = paste("Ward", seq_len(best_k)))))

kable(data.frame(Cluster = rownames(cross), cross,
                 row.names = NULL, check.names = FALSE),
      format.args = list(big.mark = ","),
      caption = "Table 18. Customers in each K-Means cluster (rows) and each hierarchical cluster (columns)")

#' To see whether the groups depend on the method, I also clustered the same standardized data with hierarchical clustering, using Ward's method and cutting the tree at k = `r best_k`. Table 17 puts the two solutions side by side. K-Means has the lower within-cluster sum of squares (`r num(round(method_tab$WSS[1]))` against `r num(round(method_tab$WSS[2]))`), which is expected because that is exactly what it tries to minimize. The average silhouette is `r round(method_tab$Silhouette[1], 2)` for K-Means and `r round(method_tab$Silhouette[2], 2)` for the hierarchical method. The Adjusted Rand Index between the two sets of groups is `r round(ari_methods, 2)`, so the two methods `r ifelse(ari_methods >= 0.8, "find almost the same groups", ifelse(ari_methods >= 0.5, "agree on the main structure but draw some borders differently", "find quite different groups"))` (Table 18). `r ifelse(ari_methods >= 0.5, "This gives me more confidence that the groups are a feature of the data and not an accident of one algorithm, and I keep K-Means as the main model because it is simpler to explain and to apply to new customers.", "Because the two methods disagree, the groups should be seen as one reasonable way to cut the data and not as the only one.")`

#'
#' ## Critical Discussion of the Modeling Phase
#'
#' The model gives the business a workable set of customer groups, but it has limits. `r ifelse(avg_sil[k_values == best_k] < 0.5, "The clusters are cuts through a continuous cloud of customers and not separate islands, so a customer near a border could easily belong to the neighboring group, and the moderate silhouette value says the same.", "The clusters are fairly well separated, but a customer near a border could still belong to the neighboring group.")` The groups use only recency, frequency, and spending, so they say nothing about which products customers buy or where they live. The check with and without extreme customers and the comparison with hierarchical clustering both test the result, but they use the same three measures and the same standardization, so they cannot show what would happen with a different choice of measures. K-Means also needs the number of groups in advance, and my choice of k rests on the silhouette and on what a business can act on, which is a judgement and not a proof. Finally, all of this describes one retailer in one period. The next phase asks whether these groups are good and useful, and what the business should do with each of them.

#'
#' # Evaluation Phase
#'
#' A set of clusters can look neat and still be of no use, so in this phase I judge the groups from several sides. I check how well separated they are, whether they beat the simple RFM rules from the setup phase, whether they differ on things the model never saw, and whether they say anything about what customers do next. After that I turn the groups into advice for the business and answer the three research questions.

#'
#' ## Naming the Clusters

#+ eval-names
# Plain names for the four clusters, chosen from the medians in Table 15
# (if k is ever changed from 4, the generic cluster names are kept)
seg_names <- if (best_k == 4) {
  c("Core customers", "Lapsing regulars", "Recent low spenders", "Lost one-timers")
} else {
  cluster_names
}

rfm_km$Segment <- factor(seg_names[as.integer(rfm_km$Cluster)], levels = seg_names)
seg_cols <- setNames(unname(cluster_cols), seg_names)

#' Table 15 gives numbers, but a marketing team needs names it can remember. I named each cluster after its typical recency, frequency, and spending: `r paste(paste0(cluster_names, " is ", seg_names), collapse = "; ")`. The names are my reading of the numbers and are not part of the model. From here on I use them in the tables and charts.

#'
#' ## How Well Separated Are the Clusters?

#+ eval-silhouette
# Silhouette of every sampled customer: close to 1 = well inside its own cluster,
# near 0 = on the border, below 0 = closer to another cluster
sil_km  <- silhouette(km_cluster[sil_idx], d_sample)
sil_df  <- data.frame(Segment = rfm_km$Segment[sil_idx], Width = sil_km[, "sil_width"])
sil_all <- mean(sil_df$Width)

sil_by <- sil_df %>%
  group_by(Segment) %>%
  summarise(Customers = n(),
            Avg       = mean(Width),
            Poor      = 100 * mean(Width < 0), .groups = "drop")

kable(sil_by, digits = c(0, 0, 3, 1), format.args = list(big.mark = ","),
      col.names = c("Cluster", "Customers in the sample",
                    "Average silhouette", "Customers closer to another cluster (%)"),
      caption = "Table 19. Silhouette of each cluster")

poor_all <- 100 * mean(sil_df$Width < 0)

#+ eval-silhouette-chart, fig.cap="Figure 16. Average silhouette of each cluster", fig.height=3.2
ggplot(sil_by, aes(Segment, Avg, fill = Segment)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = sil_all, linetype = "dashed", colour = "grey40") +
  geom_text(aes(label = round(Avg, 2)), vjust = -0.4, size = 3.2, colour = "grey30") +
  scale_fill_manual(values = seg_cols, guide = "none") +
  scale_x_discrete(labels = label_wrap(12)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = "Average silhouette") +
  theme_report()

#' A silhouette value close to 1 means a customer sits well inside its own cluster, a value near 0 means it lies on the border between two clusters, and a negative value means it is closer to another cluster than to its own. Table 19 gives the average for each cluster in the 2,000-customer sample used before, and the dashed line in Figure 16 marks the overall average of `r round(sil_all, 2)`. `r sil_by$Segment[which.max(sil_by$Avg)]` is the best separated cluster (`r round(max(sil_by$Avg), 2)`) and `r sil_by$Segment[which.min(sil_by$Avg)]` the least separated (`r round(min(sil_by$Avg), 2)`). Overall, `r round(poor_all, 1)` percent of the sampled customers are closer to another cluster than to their own. By the common rough guide of Kaufman and Rousseeuw, an average above 0.50 points to a reasonable structure and an average between 0.26 and 0.50 to a weak one, so this result means `r ifelse(sil_all > 0.5, "the clusters are reasonably well separated.", ifelse(sil_all > 0.25, "the clusters are real but weakly separated. They are practical divisions of a continuous range of customers and not natural islands, and they should be used in that way.", "there is no substantial cluster structure, and the groups should be used with great care."))`

#'
#' ## K-Means Against the Simple RFM Rules

#+ eval-rules
# Rule-based groups from the setup phase, put in a fixed order for the table
rule_f       <- factor(rfm_scores$Segment,
                       levels = c("Champions", "Loyal", "Recent",
                                  "Need attention", "At Risk", "Lost"))
rule_cluster <- as.integer(factor(rfm_scores$Segment))
n_rule       <- n_distinct(rfm_scores$Segment)

rule_cross <- as.data.frame.matrix(table(rfm_km$Segment, rule_f))
kable(data.frame(Cluster = rownames(rule_cross), rule_cross,
                 row.names = NULL, check.names = FALSE),
      format.args = list(big.mark = ","),
      caption = "Table 20. Customers in each K-Means cluster (rows) and each simple rule group (columns)")

ari_rules <- adj_rand(km_cluster, rule_cluster)

# The same yardstick for every method: the share of all variation in the
# standardized RFM data that the groups explain
total_ss  <- sum(rfm_scaled^2)
explained <- function(wss) 100 * (1 - wss / total_ss)
km6       <- km_list[[which(k_values == 6)]]

ve_rule <- explained(wss_of(rfm_scaled, rule_cluster))
ve_km   <- explained(wss_of(rfm_scaled, km_cluster))
ve_km6  <- explained(km6$tot.withinss)
sil_rule <- sil_of(rule_cluster)

compare_tab <- data.frame(
  Method     = c("Simple RFM rules", "K-Means (chosen k)", "K-Means (6 groups)"),
  Groups     = c(n_rule, best_k, 6),
  Explained  = c(ve_rule, ve_km, ve_km6),
  Silhouette = c(sil_rule, sil_all, avg_sil[k_values == 6]))

kable(compare_tab, digits = c(0, 0, 1, 3),
      col.names = c("Method", "Number of groups",
                    "Variation explained (%)", "Average silhouette"),
      caption = "Table 21. Simple rules and K-Means compared on the same measures")

#' The rule groups from the setup phase use only the recency and frequency scores and ignore spending, while K-Means uses all three measures. Table 20 shows how the two groupings overlap, and the Adjusted Rand Index between them is `r round(ari_rules, 2)`, so they `r ifelse(ari_rules >= 0.6, "largely agree", "overlap only in part")`. To compare their quality I used the same two yardsticks for every method: the share of all variation in the standardized data that the groups explain, and the average silhouette (Table 21). The rules explain `r round(ve_rule, 1)` percent of the variation with `r n_rule` groups, and K-Means explains `r round(ve_km, 1)` percent with `r best_k`. `r ifelse(ve_km >= ve_rule, paste0("K-Means therefore explains ", ifelse(ve_km - ve_rule < 3, "only slightly more", "more"), " with fewer groups, which makes it the more economical description."), paste0("The rules explain a little more, but they need ", n_rule, " groups against ", best_k, ". With 6 groups K-Means explains ", round(ve_km6, 1), " percent, which is ", ifelse(ve_km6 > ve_rule, "more than the rules.", "still not more than the rules.")))` The average silhouette is `r round(compare_tab$Silhouette[2], 2)` for K-Means and `r round(sil_rule, 2)` for the rules, so `r ifelse(compare_tab$Silhouette[2] > sil_rule, "the K-Means groups are also better separated.", "the rule groups are separated about as well or better.")` The rules still have a real advantage in simplicity, because anyone can apply them in a spreadsheet, so the choice between the two should rest on whether the extra accuracy is worth the extra effort.

#'
#' ## Do the Clusters Differ on Things the Model Did Not Use?

#+ eval-external
# Customer facts that were not used to build the clusters
cust_extra <- retail_final %>%
  group_by(CustomerID) %>%
  summarise(Products         = n_distinct(StockCode),
            Units_per_line   = mean(Quantity),
            Days_since_first = as.numeric(snapshot_date - as.Date(min(InvoiceDate))),
            UK               = first(Country) == "United Kingdom", .groups = "drop")

# Share of a customer's invoices that were cancellations (from the table
# that still has the cancelled invoices in it)
cancel_rate <- r5 %>%
  mutate(CustomerID = as.character(CustomerID)) %>%
  group_by(CustomerID) %>%
  summarise(Cancel_rate = 100 * n_distinct(Invoice[grepl("^C", Invoice)]) /
              n_distinct(Invoice), .groups = "drop")

ext <- rfm_km %>%
  select(CustomerID, Segment) %>%
  left_join(cust_extra, by = "CustomerID") %>%
  left_join(cancel_rate, by = "CustomerID")

ext_table <- ext %>%
  group_by(Segment) %>%
  summarise(Products   = median(Products),
            Units      = median(Units_per_line),
            Days_first = median(Days_since_first),
            Cancel_pct = mean(Cancel_rate),
            UK_pct     = 100 * mean(UK), .groups = "drop")

kable(ext_table, digits = 1, format.args = list(big.mark = ","),
      col.names = c("Cluster", "Median products bought",
                    "Median units per order line",
                    "Median days since first purchase",
                    "Average share of invoices cancelled (%)",
                    "UK customers (%)"),
      caption = "Table 22. Customer facts that were not used to build the clusters")

# Kruskal-Wallis for the numbers, chi-squared for UK or not, each with an effect size
kw_stats <- function(x) {
  t <- kruskal.test(x, ext$Segment)
  c(p = t$p.value, effect = unname(t$statistic) / (length(x) - 1))
}
kw_res  <- sapply(ext[c("Products", "Units_per_line", "Days_since_first", "Cancel_rate")],
                  kw_stats)
uk_test <- suppressWarnings(chisq.test(table(ext$Segment, ext$UK)))

ext_tests <- data.frame(
  Measure = c("Products bought", "Units per order line", "Days since first purchase",
              "Share of invoices cancelled", "Share of UK customers"),
  Test    = c(rep("Kruskal-Wallis", 4), "Chi-squared"),
  P       = c(unname(kw_res["p", ]), uk_test$p.value),
  Effect  = c(unname(kw_res["effect", ]), sqrt(unname(uk_test$statistic) / nrow(ext))))

kable(data.frame(ext_tests[c("Measure", "Test")],
                 P_value = sapply(ext_tests$P, p_label),
                 Effect  = ext_tests$Effect),
      digits = c(0, 0, 0, 2),
      col.names = c("Measure", "Test", "p-value", "Effect size"),
      caption = "Table 23. Do the clusters differ on these measures?")

n_sig_ext <- sum(ext_tests$P < 0.05)
top_ext   <- ext_tests[which.max(ext_tests$Effect), ]

#' The clusters were built from recency, frequency, and spending, so it is no surprise that they differ on those three. A fairer test is to look at facts the model never saw. Table 22 gives the medians for each cluster, and Table 23 tests the differences, with the Kruskal-Wallis test for the numbers and a chi-squared test for the share of UK customers. `r n_sig_ext` of the 5 differences are statistically significant. With `r num(nrow(ext))` customers, however, almost any difference will be significant, so I also report an effect size, where a value near 0 means a negligible difference and larger values mean that the clusters are further apart. The largest effect is for `r tolower(top_ext$Measure)` (`r round(top_ext$Effect, 2)`), but customers who order more often naturally buy more different products and have usually been customers for longer, so the largest effects are partly a by-product of the RFM measures and not independent evidence. The two facts that are least tied to those measures are units per order line (effect size `r round(ext_tests$Effect[2], 2)`) and the share of UK customers (`r round(ext_tests$Effect[5], 2)`). `r ifelse(max(ext_tests$Effect[c(2, 5)]) < 0.1, "Both differ very little between the clusters, so the clusters are driven mainly by buying behavior and say little about other customer features.", "At least one of them differs clearly between the clusters, so the clusters pick up some differences beyond buying behavior.")`

#'
#' ## Do the Clusters Predict Future Behavior?

#+ eval-future
# Hold back the last six months. Build the clusters from the earlier data only,
# then see what the customers of each cluster did in the held-back months.
cutoff <- as.Date(max(retail_final$InvoiceDate)) - 182
past   <- filter(retail_final, as.Date(InvoiceDate) <= cutoff)
future <- filter(retail_final, as.Date(InvoiceDate) >  cutoff)

rfm_past <- past %>%
  group_by(CustomerID) %>%
  summarise(Recency   = as.numeric(cutoff + 1 - as.Date(max(InvoiceDate))),
            Frequency = n_distinct(Invoice),
            Monetary  = sum(Revenue), .groups = "drop")

past_scaled <- as.data.frame(scale(log(rfm_past[rfm_cols])))
set.seed(617)
km_past <- kmeans(past_scaled, centers = best_k, nstart = 50, iter.max = 100)
rfm_past$Cluster <- factor(cluster_names[renumber(km_past$cluster, rfm_past$Monetary)],
                           levels = cluster_names)

future_spend <- future %>%
  group_by(CustomerID) %>%
  summarise(Future_spend = sum(Revenue), .groups = "drop")

rfm_past <- rfm_past %>%
  left_join(future_spend, by = "CustomerID") %>%
  mutate(Bought_again = !is.na(Future_spend),
         Future_spend = ifelse(is.na(Future_spend), 0, Future_spend))

future_by <- rfm_past %>%
  group_by(Cluster) %>%
  summarise(Customers  = n(),
            Again_pct  = 100 * mean(Bought_again),
            Avg_future = mean(Future_spend),
            Total      = sum(Future_spend), .groups = "drop") %>%
  mutate(Share_future = 100 * Total / sum(Total))

future_tab <- bind_rows(
  mutate(select(future_by, -Total), Cluster = as.character(Cluster)),
  data.frame(Cluster = "All customers", Customers = nrow(rfm_past),
             Again_pct = 100 * mean(rfm_past$Bought_again),
             Avg_future = mean(rfm_past$Future_spend), Share_future = 100))

kable(future_tab, digits = c(0, 0, 1, 0, 1), format.args = list(big.mark = ","),
      col.names = c("Cluster (built from the earlier data)", "Customers",
                    "Bought again (%)", "Average spend in the last six months (GBP)",
                    "Share of that spending (%)"),
      caption = "Table 24. What each cluster did in the last six months of the data")

kw_future  <- kruskal.test(rfm_past$Future_spend, rfm_past$Cluster)
chi_future <- suppressWarnings(chisq.test(table(rfm_past$Cluster, rfm_past$Bought_again)))
future_any <- kw_future$p.value < 0.05 | chi_future$p.value < 0.05
hi_again   <- future_by[which.max(future_by$Again_pct), ]
lo_again   <- future_by[which.min(future_by$Again_pct), ]
hi_spend   <- future_by[which.max(future_by$Avg_future), ]

#+ eval-future-chart, fig.cap="Figure 17. Behavior of each cluster in the last six months of the data", fig.height=3.4
fut_long <- data.frame(
  Cluster = factor(rep(future_by$Cluster, times = 2), levels = cluster_names),
  Measure = factor(rep(c("Customers who bought again (%)",
                         "Average spend in the last six months (GBP)"), each = best_k),
                   levels = c("Customers who bought again (%)",
                              "Average spend in the last six months (GBP)")),
  Value   = c(future_by$Again_pct, future_by$Avg_future))

ggplot(fut_long, aes(Cluster, Value, fill = Cluster)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = round(Value)), vjust = -0.4, size = 3, colour = "grey30") +
  facet_wrap(~ Measure, scales = "free_y") +
  scale_fill_manual(values = cluster_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = NULL) +
  theme_report() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_text(face = "bold"))

#' Descriptive groups are only worth having if they say something about what customers will do. To test this I held back the last six months of the data, everything after `r nice_date(cutoff)`. I built the RFM table from the earlier data only, ran K-Means again with the same k, and then looked at what the customers of each cluster did in the held-back months. In this early-data solution the clusters are again numbered by median spend. Of the `r num(nrow(rfm_past))` customers who had bought before the cutoff, `r round(100 * mean(rfm_past$Bought_again), 1)` percent bought again. The share was highest in `r hi_again$Cluster` (`r round(hi_again$Again_pct, 1)` percent) and lowest in `r lo_again$Cluster` (`r round(lo_again$Again_pct, 1)` percent), and the average spend per customer was highest in `r hi_spend$Cluster` (`r money(hi_spend$Avg_future)`) (Table 24 and Figure 17). The difference in future spend between the clusters is `r ifelse(kw_future$p.value < 0.05, "statistically significant", "not statistically significant")` (`r p_label(kw_future$p.value)`), and the difference in the share of customers who bought again is `r ifelse(chi_future$p.value < 0.05, "statistically significant", "not statistically significant")` (`r p_label(chi_future$p.value)`). `r ifelse(kw_future$p.value < 0.05 & chi_future$p.value < 0.05, "So the clusters carry information about future behavior, which is strong evidence that the groups are useful and not just a way of describing the past.", ifelse(kw_future$p.value < 0.05 | chi_future$p.value < 0.05, "So the clusters carry some information about future behavior, but only on one of the two measures, so the evidence is mixed.", "So the clusters do not clearly predict future behavior, and I treat them as a description of the past more than as a forecast."))`

#'
#' ## What the Business Should Do

#+ eval-actions
actions <- c(
  "Protect and reward. Early access to new products, loyalty benefits, and a personal contact for the largest accounts.",
  "Win back. A timely reminder with an offer based on what they used to buy, before they drift away completely.",
  "Grow. Encourage a second and third order soon after the first, for example with bundle offers or free delivery above a minimum basket.",
  "Keep the cost low. An automated, cheap email list and no costly campaigns.")
if (best_k != 4) actions <- rep("See Table 15 for the profile of this cluster.", best_k)

action_tab <- data.frame(
  Group    = seg_names,
  Typical  = paste0("Last bought ", profile$Median_recency, " days ago, ",
                    orders_txt(profile$Median_frequency), ", ",
                    money(profile$Median_spend)),
  Revenue  = round(profile$Revenue_share, 1),
  Action   = actions)

kable(action_tab,
      col.names = c("Group", "Typical customer", "Share of revenue (%)",
                    "Suggested action"),
      caption = "Table 25. Suggested actions for each customer group")

#' Table 25 turns the clusters into actions. The first priority is `r seg_names[1]`, who make up `r round(profile$Customer_share[1], 1)` percent of the customers but bring `r round(profile$Revenue_share[1], 1)` percent of the revenue, so losing even a small share of them would hurt. The second is `r seg_names[2]`, who hold `r round(profile$Revenue_share[2], 1)` percent of the revenue and are the group where a good reminder is most likely to pay off. `r seg_names[3]` are the group with the most room to grow, because they are active but have ordered only a few times so far. `r seg_names[best_k]` are `r round(profile$Customer_share[best_k], 1)` percent of the customers and only `r round(profile$Revenue_share[best_k], 1)` percent of the revenue, so the business should not spend much on them. These suggestions follow from the numbers, but I have not tested them, and a real campaign would need a trial to show which of them works.

#'
#' ## Answers to the Research Questions
#'
#' The first question asked who the most valuable customers are. They are the `r seg_names[1]`: `r round(profile$Customer_share[1], 1)` percent of the customers, who bought recently, buy often, and bring `r round(profile$Revenue_share[1], 1)` percent of the revenue. The second asked how many natural groups exist. The data shows a tendency to cluster (Hopkins statistic of `r round(hopkins, 2)`), but the average silhouette stays moderate at every k, so there is no single sharp answer. I chose k = `r best_k` as the best silhouette within a range that a business can act on, and these groups were stable (mean Adjusted Rand Index of `r round(mean(ari_values), 2)`). `r ifelse(future_any, "They also differed in what customers did in the held-back months.", "They did not clearly differ in what customers did in the held-back months, which weakens the case for them.")` The third asked how the groups differ and what each needs. They differ mainly in how recently, how often, and how much their customers buy (Table 15), and Table 25 gives a suggested action for each.

#'
#' ## Critical Discussion of the Evaluation Phase
#'
#' The evidence for the groups is good but not perfect. The silhouette values say that the clusters are divisions of a continuous range of customers, so every border is a little arbitrary. The comparison with the simple RFM rules shows what K-Means adds and what it does not, and the rules remain easier to explain and to apply. The check on the held-back months is the most informative part, while the facts outside the model are partly linked to the RFM measures themselves and so prove less. Both checks come from one retailer and one period, and the held-back months contain the busy season before Christmas, which may exaggerate the differences. The names and the suggested actions are my interpretation. They are reasonable, but nobody has tested them with real campaigns. Finally, the groups describe customers who can be identified by an ID, about three quarters of all rows, so they say nothing about the anonymous buyers who were left out in the data preparation phase.

#'
#' # Conclusion
#'
#' This report took two years of invoices from an online retailer through all six phases of the project, using R from start to finish. I cleaned about a million invoice lines, including a general rule for removing purchases that were cancelled later, and built a table of `r num(nrow(rfm))` customers measured by recency, frequency, and monetary value. After a log transformation and standardization, K-Means with k = `r best_k` gave groups that were `r ifelse(mean(ari_values) >= 0.8, "very stable", "reasonably stable")` when the data changed a little. `r ifelse(ve_km >= ve_rule, paste0("They explain ", ifelse(ve_km - ve_rule < 3, "slightly more", "more"), " of the variation than the simple RFM rules, with fewer groups, "), paste0("They explain slightly less of the variation than the simple RFM rules, which use more groups, "))` and `r ifelse(future_any, "they differ in what customers did in the six months that were held back.", "they did not clearly differ in what customers did in the six months that were held back.")` The most important finding for the business is how concentrated its income is: `r seg_names[1]` bring `r round(profile$Revenue_share[1], 1)` percent of the revenue. The main limits are the moderate separation between the clusters, the use of only three measures, and the fact that everything rests on one retailer in one period. A natural next step would be to test the suggested actions in a small campaign and to add product and country information to the customer table.