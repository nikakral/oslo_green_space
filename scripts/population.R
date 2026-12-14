library(httr)
library(jsonlite)
library(tidyverse)

# API endpoint
url <- "https://statistikkbanken.oslo.kommune.no/statbank/api/v1/no/db1/Befolkning/Folkemengde/OK-BEF002.px"

# Query from Oslo statistikkbanken
query <- list(
  query = list(
    list(
      code = "bosted",
      selection = list(
        filter = "agg:delbydeler.agg",
        values = list("102","103","104","105","106","108","109","110","111",
                      "201","202","203","204","205","206","208","209",
                      "301","302","303","304","305",
                      "401","402","403","404","405",
                      "501","502","503","504","505","506","507","508",
                      "601","602","603","604","605",
                      "701","702","703","704","705","706","707",
                      "801","802","803","804","805","806","807","808",
                      "901","902","904","905","906",
                      "1001","1002","1003","1004","1005",
                      "1101","1102","1103","1104","1105","1106",
                      "1201","1202","1203","1204","1205","1206","1207",
                      "1301","1302","1303","1304","1305","1306",
                      "1401","1402","1403","1404","1405","1406",
                      "1501","1502","1503","1504","1505","1506",
                      "1601","1701","9999")
      )
    )
  ),
  response = list(format = "json-stat2")
)

# Send request
cat("Fetching population data...\n")
response <- POST(url,
                 body = toJSON(query, auto_unbox = TRUE),
                 content_type_json())

cat("Status code:", status_code(response), "\n")

# Parse response
data_raw <- fromJSON(content(response, "text", encoding = "UTF-8"))

# Check dimension names
cat("\nAll dimensions:\n")
print(names(data_raw$dimension))

# Extract labels
year_labels <- unlist(data_raw$dimension$`år`$category$label)
district_labels <- unlist(data_raw$dimension$bosted$category$label)

cat("Years available:", paste(year_labels, collapse = ", "), "\n")
cat("Number of years:", length(year_labels), "\n")
cat("Number of districts:", length(district_labels), "\n")

# Build data frame
df <- expand.grid(
  year = year_labels,
  district_code = names(district_labels),
  stringsAsFactors = FALSE
) %>%
  mutate(
    district_name = district_labels[district_code],
    year = as.integer(year),
    population = data_raw$value
  ) %>%
  select(district_code, district_name, year, population) %>%
  arrange(district_code, year)

cat("\nPreview of data:\n")
print(head(df, 15))

cat("\nSummary statistics:\n")
print(summary(df$population))

cat("\nMissing values:", sum(is.na(df$population)), "\n")

# Validate against known value from browser
ammerud_2000 <- df %>%
  dplyr::filter(district_code == "1001", year == 2000) %>%
  pull(population)
cat("Validation - Ammerud 2000 population (should be 6464):", ammerud_2000, "\n")
if (ammerud_2000 != 6464) warning("Validation failed - check data ordering!")

# Save to CSV
write_csv(df, "data/processed/population.csv")
cat("\nSaved to data/processed/population.csv\n")