# AI Assistance Declaration: I used Claude (Anthropic, Claude Sonnet 5.5) for suggesting
# data cleaning steps and drafting dplyr code, and for explaining it line by line.
# Prompts used: listed in the appendix (Appendix_AI_Prompts.md) and in the comments below.
# I verified outputs using RStudio (R 4.6.2) runs, before and after summaries, and an
# independent base R cross check of the row counts. All final calculations are done by
# myself. I am responsible for the accuracy and originality of this work.
# ---------------------------------------------------------------------------
# Course : BDA400 Data Science Tools and Techniques
# Student: Tushar Midha
# File   : TusharMidha_BDA400_Assignment4.R (clean_sales_data)
# Input  : sales_data_dirty.csv  (OrderID, Product, Quantity, Price, Customer)
# Output : sales_data_clean.csv
#
# NOTE ON COLUMNS: the assignment text mentions CustomerID, region and revenue, but the
# supplied file has Product, Quantity, Price and Customer. The same ideas are applied:
#   missing IDs / categories -> missing Product and Quantity
#   inconsistent region names -> inconsistent Customer and Product text formatting
#   revenue outliers          -> Quantity and Price outliers
#
# AI PROMPTS USED (full responses are in the appendix)
#   Seed       : "I have a sales dataset in R with missing values, inconsistent text
#                 labels, and outliers. What are common data cleaning steps I should
#                 perform using dplyr?"
#   Refinement : "Here is a sample of my data (first 10 rows). Suggest R code using dplyr
#                 to fix these issues."
#   Validation : "Please explain what each line of your suggested R code does, and how I
#                 can confirm it worked correctly."
#   Debugging  : "Does this cleaning pipeline follow tidyverse best practices? Suggest
#                 improvements."
# ---------------------------------------------------------------------------

library(dplyr)

# ======================= STEP 1: EXPLORE THE DIRTY DATA =====================
# na.strings turns empty cells into NA so missing text is detected as missing
raw <- read.csv("sales_data_dirty.csv", stringsAsFactors = FALSE,
                na.strings = c("", "NA"))

cat("\n--- BEFORE: structure ---\n")
glimpse(raw)
cat("\n--- BEFORE: summary ---\n")
print(summary(raw))
cat("\n--- BEFORE: issue counts ---\n")
cat("Rows                       :", nrow(raw), "\n")
cat("Missing values per column  :\n"); print(colSums(is.na(raw)))
cat("Exact duplicate rows       :", sum(duplicated(raw)), "\n")
cat("Duplicate OrderIDs         :", sum(duplicated(raw$OrderID)), "\n")
cat("Quantity <= 0              :", sum(raw$Quantity <= 0, na.rm = TRUE), "\n")
cat("Quantity >= 1000           :", sum(raw$Quantity >= 1000, na.rm = TRUE), "\n")
cat("Price > 200                :", sum(raw$Price > 200), "\n")
cat("Product labels             :\n"); print(table(raw$Product, useNA = "ifany"))
cat("Customer labels            :\n"); print(table(raw$Customer))

# Data quality issues found (documented in the issues document):
#   1. Missing Product (49) and missing Quantity (95).
#   2. 9 exact duplicate rows (the last rows of the file repeat earlier orders).
#   3. Invalid or extreme Quantity: negatives, zeros and 1000.
#   4. Price capped at a suspicious 300 (next highest value is below 200).
#   5. Customer names all lowercase (inconsistent with proper name formatting).

# ======================= STEP 2: CLEAN WITH dplyr ===========================
# Thresholds are named so the rules are easy to see and change.
max_quantity <- 500   # 1000 is a data entry error; 100 is a plausible bulk order
max_price    <- 200   # 300 looks like a placeholder; genuine prices stay below 200

clean <- raw %>%
  distinct() %>%                                     # drop exact duplicate rows
  mutate(
    Product  = coalesce(trimws(Product), "Unknown"), # fill missing Product with "Unknown"
    Customer = tools::toTitleCase(tolower(trimws(Customer)))  # standard name casing
  ) %>%
  filter(
    !is.na(Quantity),            # revenue cannot be computed without Quantity
    Quantity > 0,                # remove zero and negative quantities
    Quantity <= max_quantity,    # remove extreme quantities
    Price <= max_price           # remove placeholder prices
  ) %>%
  mutate(Revenue = round(Quantity * Price, 2))       # new column for reporting

# ======================= STEP 3: VERIFY =====================================
cat("\n--- AFTER: structure ---\n")
glimpse(clean)
cat("\n--- AFTER: summary ---\n")
print(summary(clean))
cat("\n--- AFTER: checks ---\n")
cat("Rows before / after        :", nrow(raw), "/", nrow(clean), "\n")
cat("Missing values per column  :\n"); print(colSums(is.na(clean)))
cat("Exact duplicate rows       :", sum(duplicated(clean)), "\n")
cat("Duplicate OrderIDs         :", sum(duplicated(clean$OrderID)), "\n")
cat("Quantity range             :", range(clean$Quantity), "\n")
cat("Price range                :", range(clean$Price), "\n")
cat("Product labels             :\n"); print(table(clean$Product))
cat("Customer labels            :\n"); print(table(clean$Customer))

# Independent cross check in base R (different code path, same rules)
base_check <- unique(raw)
base_check <- base_check[!is.na(base_check$Quantity) & base_check$Quantity > 0 &
                         base_check$Quantity <= max_quantity &
                         base_check$Price <= max_price, ]
cat("Base R cross check rows    :", nrow(base_check), "\n")

# Automatic sanity checks: the script stops if any of these fail
stopifnot(
  nrow(base_check) == nrow(clean),
  sum(is.na(clean$Quantity)) == 0,
  sum(is.na(clean$Product)) == 0,
  all(clean$Quantity > 0 & clean$Quantity <= max_quantity),
  all(clean$Price <= max_price),
  !anyDuplicated(clean$OrderID)
)
cat("All sanity checks passed\n")

write.csv(clean, "sales_data_clean.csv", row.names = FALSE)
