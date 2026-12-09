# ==============================================================================
# Project: SEC 10-K Profit & Loss (Income Statement) Analysis
# Methodology: Common-Size & Margin Analysis (Ronald Moy Framework)
# ==============================================================================

# 1. LOAD REQUIRED LIBRARIES ---------------------------------------------------
# If not installed, run: install.packages(c("httr2", "jsonlite", "dplyr", "tidyr", "ggplot2"))
library(httr2)    # Handles HTTP requests to the SEC EDGAR API
library(jsonlite) # Parses JSON financial data returned by the SEC
library(dplyr)    # Data manipulation using the native pipe (|>)
library(tidyr)    # Reshapes long SEC accounting tags into a clean P&L table
library(ggplot2)  # Plots revenue, margins, and common-size trends

# 2. DEFINE GLOBAL VARIABLES ---------------------------------------------------
# SEC requires a descriptive User-Agent (Name + Email) to allow API access
sec_user_agent <- "PersonalResearchPractice lesterpwang@gmail.com"

# Stock ticker symptol to analyze (e.g., "FIG", "AAPL", "MSFT")
target_ticker <- "FIG"

# 3. DEFINE FUNCTIONS ----------------------------------------------------------
#' Look Up a 10-Digit Padded SEC CIK from a Stock Ticker
#'
#' @param ticker Stock ticker symbol (e.g., "AAPL", "MSFT", "GOOGL").
#' @param user_agent Your SEC User-Agent string ("Name Email").
#' @return A 10-character CIK string padded with leading zeros.
get_cik_from_ticker <- function(ticker, user_agent) {
  # Download the SEC's master ticker-to-CIK JSON file
  response <- request("https://sec.gov") |>
    req_headers(`User-Agent` = user_agent) |>
    req_perform()
  
  # Parse the JSON into a list and bind into a clean data frame
  tickers_df <- response |>
    resp_body_string() |>
    fromJSON() |>
    bind_rows()
  
  # Find the row matching the requested ticker (case-insensitive)
  matched_row <- tickers_df |>
    filter(ticker == toupper(!!ticker))
  
  if (nrow(matched_row) == 0) {
    stop(paste("Ticker not found in SEC database:", ticker))
  }
  
  # Pad the integer CIK with leading zeros to make it 10 characters long
  padded_cik <- sprintf("%010d", as.numeric(matched_row$cik_str[1]))
  
  return(padded_cik)
}

#' Fetch Company Facts JSON from the SEC EDGAR API
#'
#' @param cik A 10-character string representing the company's SEC CIK (padded with leading zeros).
#' @param user_agent A string identifying the requester ("Name Email").
#' @return A nested R list containing all reported US-GAAP XBRL facts for the company.
fetch_sec_company_facts <- function(cik, user_agent) {
  # Construct the official SEC Company Facts API endpoint URL
  api_url <- paste0("https://sec.gov", cik, ".json")
  
  # Build and perform the HTTP GET request with the mandatory User-Agent header
  response <- request(api_url) |>
    req_headers(`User-Agent` = user_agent) |>
    req_perform()
  
  # Convert the raw JSON response body into a structured R list
  facts_list <- response |>
    resp_body_string() |>
    fromJSON(flatten = FALSE)
  
  return(facts_list)
}

#' Extract a Specific Annual (10-K) Financial Metric from US-GAAP Facts
#'
#' @param facts_list The nested list returned by fetch_sec_company_facts().
#' @param tag_candidates A character vector of possible XBRL tag names for the line item.
#' @param label_name A clean display name for the line item (e.g., "Revenue").
#' @return A cleaned tibble containing fiscal year (fy) and dollar value (val).
extract_10k_metric <- function(facts_list, tag_candidates, label_name) {
  # Access the US-GAAP taxonomy section of the SEC data
  us_gaap <- facts_list$facts$`us-gaap`
  
  # Find the first tag in tag_candidates that exists in this company's filings
  matched_tag <- tag_candidates[tag_candidates %in% names(us_gaap)][1]
  
  if (is.na(matched_tag)) {
    stop(paste("None of the candidate tags were found for:", label_name))
  }
  
  # Extract the USD unit table for the matched tag
  raw_df <- us_gaap[[matched_tag]]$units$USD
  
  # Filter strictly for annual 10-K filings and full-year periods (~360-370 days)
  clean_df <- raw_df |>
    mutate(
      start_date = as.Date(start),
      end_date   = as.Date(end),
      days_span  = as.numeric(end_date - start_date)
    ) |>
    filter(
      form == "10-K",           # Keep only annual 10-K reports
      days_span >= 350,         # Exclude single-quarter (90-day) entries inside 10-Ks
      days_span <= 375
    ) |>
    # Group by fiscal period end date and keep the most recently filed value (handles restatements)
    group_by(end) |>
    slice_max(order_by = filed, n = 1, with_ties = FALSE) |>
    ungroup() |>
    mutate(
      fiscal_year = format(end_date, "%Y"),
      line_item   = label_name
    ) |>
    select(fiscal_year, line_item, val)
  
  return(clean_df)
}

#' Build a Ronald Moy-Style Profit & Loss and Common-Size Table
#'
#' @param facts_list The nested list returned by fetch_sec_company_facts().
#' @param years_back Integer specifying how many recent fiscal years to display.
#' @return A wide data frame with dollar amounts (in millions) and % of Revenue.
build_pnl_statement <- function(facts_list, years_back = 5) {
  # Companies vary slightly in which XBRL tag they use; list common tags in priority order
  revenue_tags <- c(
    "RevenueFromContractWithCustomerExcludingAssessedTax",
    "Revenues",
    "SalesRevenueNet"
  )
  cogs_tags <- c(
    "CostOfGoodsAndServicesSold",
    "CostOfRevenue",
    "CostOfGoodsSold"
  )
  opinc_tags <- c("OperatingIncomeLoss")
  netinc_tags <- c("NetIncomeLoss")
  
  # Extract each core line item using our helper function
  df_rev   <- extract_10k_metric(facts_list, revenue_tags, "Revenue")
  df_cogs  <- extract_10k_metric(facts_list, cogs_tags, "COGS")
  df_opinc <- extract_10k_metric(facts_list, opinc_tags, "Operating_Income")
  df_net   <- extract_10k_metric(facts_list, netinc_tags, "Net_Income")
  
  # Combine line items and pivot into a standard Income Statement layout
  pnl_table <- bind_rows(df_rev, df_cogs, df_opinc, df_net) |>
    pivot_wider(names_from = line_item, values_from = val) |>
    drop_na() |>
    arrange(fiscal_year) |>
    tail(years_back) |>
    mutate(
      # Convert raw dollars into Millions ($M) for readability
      Revenue_M          = round(Revenue / 1e6, 1),
      COGS_M             = round(COGS / 1e6, 1),
      Gross_Profit_M     = round((Revenue - COGS) / 1e6, 1),
      Operating_Income_M = round(Operating_Income / 1e6, 1),
      Net_Income_M       = round(Net_Income / 1e6, 1),
      
      # Ronald Moy Common-Size Ratios (Every item divided by Total Revenue)
      COGS_Pct           = round((COGS / Revenue) * 100, 2),
      Gross_Margin_Pct   = round(((Revenue - COGS) / Revenue) * 100, 2),
      Operating_Margin_Pct = round((Operating_Income / Revenue) * 100, 2),
      Net_Margin_Pct     = round((Net_Income / Revenue) * 100, 2),
      
      # Year-over-Year (YoY) Revenue Growth Rate
      YoY_Rev_Growth_Pct = round(((Revenue / lag(Revenue)) - 1) * 100, 2)
    )
  
  return(pnl_table)
}

# 4. EXECUTE WORKFLOW & VISUALIZE ----------------------------------------------

# Step A: Download raw SEC data for the target company
company_data 
select(fiscal_year, Revenue_M, COGS_M, Gross_Profit_M, Operating_Income_M, Net_Income_M) |>
  print()

cat("\n=== Common-Size Income Statement (% of Revenue):", company_name, "===\n")
pnl_summary |>
  select(fiscal_year, COGS_Pct, Gross_Margin_Pct, Operating_Margin_Pct, Net_Margin_Pct, YoY_Rev_Growth_Pct) |>
  print()

# Step C: Plot Common-Size Profitability Margins over time
margin_plot_data <- pnl_summary |>
  select(fiscal_year, Gross_Margin_Pct, Operating_Margin_Pct, Net_Margin_Pct) |>
  pivot_longer(
    cols = -fiscal_year,
    names_to = "Margin_Type",
    values_to = "Percentage"
  )

ggplot(margin_plot_data, aes(x = fiscal_year, y = Percentage, color = Margin_Type, group = Margin_Type)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  labs(
    title = paste(company_name, "- Common-Size Profitability Margins (10-K)"),
    subtitle = "Line items standardized as a percentage of Total Revenue",
    x = "Fiscal Year",
    y = "Percentage of Revenue (%)",
    color = "Metric"
  ) +
  theme_minimal()
