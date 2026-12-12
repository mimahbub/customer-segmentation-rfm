# Customer Segmentation with RFM and K-Means in R

Groups the customers of a UK online retailer by how recently, how often and
how much they buy, then checks whether the groups are stable and useful.
Course project for CS617 Statistical Computing, Monroe University.

## Data

Online Retail II (UCI Machine Learning Repository), December 2009 to
December 2011. The data file is not included here. Download it from the UCI
page and set its path in `data_file` near the top of the script.

After cleaning, 1,067,371 invoice lines became 770,700 lines covering
36,376 invoices and 5,840 customers.

## Method

1. Clean the data: duplicates, cancellations, non-product codes, missing IDs
2. Build recency, frequency and monetary (RFM) measures for each customer
3. Log-transform and scale the measures
4. Choose k with the elbow and silhouette methods (k = 4, silhouette 0.37)
5. Run K-Means and profile the four groups
6. Test stability and future behavior

## Key results

- Core customers: 20.8% of customers, 74.3% of revenue
- Lost one-timers: 33.4% of customers, 3.7% of revenue
- Stability: mean Adjusted Rand Index of 0.98 over 20 random 80% samples
- Using only earlier data, 93.1% of the top group bought again in the last
  six months, against 26.7% of the lowest group (p < 0.001)

## How to run

R packages: readxl, dplyr, ggplot2, scales, cluster.
Open `customer_segmentation_rfm.R` in RStudio and choose
File > Compile Report. This builds a Word report.

## Author

Md Monirul Islam Mahbub, https://mimahbub.com
