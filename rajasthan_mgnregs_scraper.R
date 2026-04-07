################################################################################
# Project      : Urban MGNREGS Demand Data – Rajasthan
# Author       : Shravan MK
# Affiliation  : Centre for Sustainable Employment (CSE), Azim Premji University
# Date         : 2024
# Description  : This script uses RSelenium to scrape family demand summary
#                data from the Rajasthan IRGY Urban portal for selected
#                divisions and districts. It navigates paginated tables,
#                extracts all rows, and compiles the results into a list.
# Source URL   : https://irgyurban.rajasthan.gov.in/Reports/FamilyDemand/
#                FamilyDemandSummaryCitizen
# Output       : table_data — a list of data frames, one per district/ULB
################################################################################


#########################################################################
# BROAD COMMENTS:
#
# A web scraper doesn't signal much bcz
# 1. With LLMs it is much easy to write it and with `vibe-coding` it does not hold any edge anymore
# 2. Web Scraping: it relates to data gathering. Without which there can not be an empirical research
#   but sadly, it does not/can not signal core research abilities--"reasoning" and/or data management which has a higer signal/use
# 3. Alternatively, web scraping in cojugation with a pipeline though becomes useful. Rather than an elaborate
#    web scraping code which anyways becomes a data science project in itself, it is useful to start  with 
#   web scraping and/or data and then to eventually move to a dataset (via a pipeline). This pipeline though 
#   demonstrates some research abilities/reasoning.
############################################################################

# ------------------------------------------------------------------------------
# SECTION 1: LOAD LIBRARIES
# ------------------------------------------------------------------------------

library(dplyr)
library(stringr)
library(purrr)
library(rvest)
library(RSelenium)
library(tidyr)
library(netstat)   # for free_port()
library(httr)


# ------------------------------------------------------------------------------
# SECTION 2: SET WORKING DIRECTORY
# ------------------------------------------------------------------------------

setwd("C:/Users/hp/cse Dropbox/Shravan  MK/webscrappedfile")
@a: use relative positions


# ------------------------------------------------------------------------------
# SECTION 3: INITIALISE SELENIUM DRIVER
# Find a free port and launch Firefox via RSelenium
# ------------------------------------------------------------------------------

free_port()   # identify an available port

rD <- RSelenium::rsDriver(
  remoteServerAddr = "localhost",
  port             = 14416L,   # replace with output of free_port() if needed
  browser          = "firefox",
  chromever        = NULL
)

# Assign the client object for browser interaction
remDr <- rD[["client"]]


# ------------------------------------------------------------------------------
# SECTION 4: NAVIGATE TO TARGET URL
# ------------------------------------------------------------------------------

remDr$navigate("https://irgyurban.rajasthan.gov.in/Reports/FamilyDemand/FamilyDemandSummaryCitizen")
Sys.sleep(10)           # wait for page to fully load
remDr$maxWindowSize()   # maximise window to ensure all elements are visible
remDr$screenshot(display = TRUE)  # verify page loaded correctly in RStudio viewer


# ------------------------------------------------------------------------------
# SECTION 5: EXTRACT DIVISION DROPDOWN OPTIONS
# ------------------------------------------------------------------------------

source_html    <- remDr$getPageSource()[[1]]
division_nodes <- read_html(source_html) |>
  html_nodes(css = "#DistrictId") |>
  html_nodes("option") |>
  html_text()

print(division_nodes)


# ------------------------------------------------------------------------------
# SECTION 6: DEFINE TARGET DIVISIONS AND DISTRICTS
# Divisions selected: Ajmer (2), Bikaner (4), Jaipur (5), Udaipur (8)
# Option numbers correspond to dropdown child positions
# ------------------------------------------------------------------------------

div_num  <- c(2, 4, 5, 8)   # all selected divisions
div_num2 <- c(4, 5, 8)      # subset for iteration

# District option positions within each division dropdown
dis_num2 <- c(2, 4)   # Ajmer division
dis_num4 <- c(2)      # Bikaner division
dis_num5 <- c(3)      # Jaipur division
dis_num8 <- c(5)      # Udaipur division

# Map district selections to division indices (NULL = division not targeted)
collapsed_list <- list(
  NULL,       # Division 1 — not selected
  dis_num2,   # Division 2 — Ajmer
  NULL,       # Division 3 — not selected
  dis_num4,   # Division 4 — Bikaner
  dis_num5,   # Division 5 — Jaipur
  NULL,       # Division 6 — not selected
  NULL,       # Division 7 — not selected
  dis_num8    # Division 8 — Udaipur
)


# ------------------------------------------------------------------------------
# SECTION 7: DEFINE TARGET ULBs (URBAN LOCAL BODIES)
# Option numbers correspond to ULB dropdown child positions per district
# ------------------------------------------------------------------------------

ulb_num1 <- c(4)       # Ajmer division   — Nagaur / Degana
ulb_num2 <- c(4, 6)    # Ajmer division   — Tonk / Niwai
ulb_num3 <- c(8, 9)    # Bikaner division — Ganganagar / Sadasulshara
ulb_num4 <- c(6)       # Jaipur division  — Jaipur
ulb_num5 <- c(3, 4)    # Udaipur division — Chittorgarh / Begun

@a: its fragile. Sure number of districts etc aint gonna change tomorrow but its better to
be explicit about what numbers 4,6 etc are. We do it setting up an object/table rather than comments.

## example code:



collapsed_ulb <- list(
  ulb_num1,
  ulb_num2,
  ulb_num3,
  ulb_num4,
  ulb_num5
)


# ------------------------------------------------------------------------------
# SECTION 8: HELPER FUNCTIONS
# ------------------------------------------------------------------------------

#' Scrape the HTML table from the current page
#'
#' @return A data frame containing the first table found on the page
scrape_table <- function() {
  remDr$getPageSource()[[1]] |>
    read_html() |>
    html_table() |>
    purrr::pluck(1)
}

#' Compute total number of pages given total rows and page size
#'
#' @param x Numeric. Total rows divided by page size (e.g. total_rows / 100)
#' @return Integer. Ceiling of x (rounds up to next full page)
compute_pages <- function(x) {
  if (is.integer(x)) x else ceiling(x)
}


# ------------------------------------------------------------------------------
# SECTION 9: MAIN SCRAPING LOOP
# Selects division, sets date range, iterates through paginated table,
# and appends all rows to table_data
# ------------------------------------------------------------------------------

table_data <- list()
m          <- 1   # index for storing results

# Select division (currently set to Ajmer — option 4 in dropdown)
remDr$findElement(
  using = "css selector",
  value = "#DivisionId > option:nth-child(4)"
)$clickElement()

Sys.sleep(3)

# -- Date Range ----------------------------------------------------------------
start_date         <- "01/03/2022"
end_date           <- "01/03/2023"

start_date_element <- remDr$findElement(using = "css selector", value = "#From")
start_date_element$clearElement()
start_date_element$sendKeysToElement(list(start_date))

end_date_element   <- remDr$findElement(using = "css selector", value = "#To")
end_date_element$clearElement()
end_date_element$sendKeysToElement(list(end_date))

# -- Submit Search -------------------------------------------------------------
remDr$findElement(using = "css selector", value = "#search_filter")$clickElement()
Sys.sleep(4)

# -- Set Page Size to 100 Rows -------------------------------------------------
remDr$findElement(
  using = "css selector",
  value = "#selectpagesize > option:nth-child(4)"
)$clickElement()
Sys.sleep(4)

# -- Get Total Row Count -------------------------------------------------------
pages_text <- read_html(remDr$getPageSource()[[1]]) |>
  html_node("#fixTable1_info") |>
  html_text()

total_rows <- str_extract(pages_text, "\\d+ rows") |>
  str_remove(" rows") |>
  as.numeric()

cat("Total rows found:", total_rows, "\n")

# -- Compute Total Pages -------------------------------------------------------
total_pages <- compute_pages(total_rows / 100)
cat("Total pages to scrape:", total_pages, "\n")

# -- Paginated Scraping Loop ---------------------------------------------------
table_k         <- data.frame()
prev_page_number <- 0
last_page        <- FALSE

while (!last_page) {

  # Get current page number from active pagination element
  current_page_element <- remDr$findElement(
    using = "css selector",
    value = "#ul_page > li.active > a"
  )
  current_page_number <- as.integer(current_page_element$getElementText()[[1]])

  # Check if this is the last page
  last_page <- (current_page_number == total_pages)

  # Scrape only if page has advanced (avoids duplicate rows)
  if (current_page_number > prev_page_number) {
    new_table <- scrape_table()
    table_k   <- rbind(table_k, new_table)
    cat("Scraped page", current_page_number, "— total rows collected:", nrow(table_k), "\n")
    prev_page_number <- current_page_number
  }

  # Navigate to next page (unless already on last page)
  if (!last_page) {
    remDr$findElement(
      using = "css selector",
      value = "#ul_page > li:nth-child(8) > a:nth-child(1)"
    )$clickElement()
    Sys.sleep(3)
  }
}

# Store results
table_data[[m]] <- table_k
m               <- m + 1

cat("Scraping complete. Total records collected:", nrow(table_k), "\n")


################################################################################
# END OF SCRIPT
################################################################################
