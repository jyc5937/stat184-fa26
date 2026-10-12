library(tidyverse)
reports_raw <- tibble(
  form = c("A", "A", "A", "B", "B", "B"),
  line = c(1, 2, 3, 1, 2, 3),
  customer_id = c("C1", NA, "C2", "C3", NA, "C4"),
  round = c(1, 3, 1, 1, 2, 1),
  primary_amount = c(10, -999, 20, NA, 0, 30),
  backup_amount = c(NA, 15, 25, NA, 99, NA)
)
customers <- tibble(
  customer_id = c("C1", "C2", "C3", "C5"),
  region = c("North", "South", NA, "West")
)


reports_labeled <- reports_raw %>%
  arrange(form, line) %>%
  group_by(form) %>%
  fill(customer_id, .direction = "down") %>%
  ungroup()

reports_clean <- reports_labeled %>%
  mutate(
    primary_clean = na_if(primary_amount, -999),
    amount        = coalesce(primary_clean, backup_amount)
  )

reports_clean %>%
  select(form, line, customer_id, round, primary_amount, backup_amount, amount)
reports_clean

#Why a recorded primary value (including zero) is kept: 
#coalesce() only moves to the backup when the primary is NA. 
#Zero is a real recorded measurement, not a missing value, and 
#the backup is only a substitute for when the primary is missing. 
#Sale B2 shows this: its primary is 0 and its backup is 99, so amount is 0. 
#Using 99 would overwrite a real measurement. The same applies to A3, where 20 is kept over 25. 
#Only A2 (primary -999 turned into NA) uses its backup, 15. 
#B1 has no primary and no backup, so it stays NA.


reports_base <- reports_clean %>%
  select(customer_id, round, amount) %>%
  mutate(recorded_row = TRUE)

reports_complete <- reports_base %>%
  complete(
    customer_id,
    round = 1:3,
    fill = list(recorded_row = FALSE)
  ) %>%
  arrange(customer_id, round)

reports_complete

# Counts before and after
tibble(
  stage = c("before", "after"),
  original_rows = c(sum(reports_base$recorded_row),
                    sum(reports_complete$recorded_row)),
  added_rows    = c(0, sum(!reports_complete$recorded_row)),
  missing_amounts = c(sum(is.na(reports_base$amount)),
                      sum(is.na(reports_complete$amount)))
)
#Explicit: C3, round 1 is present as a row.
#Implicit: C1, round 2 has no row at all. 

# Duplicate and missing IDs in customers
customers %>% count(customer_id) %>% filter(n > 1)

sum(is.na(customers$customer_id))
anyDuplicated(customers$customer_id)

# Duplicate customer-round combinations in reports_clean
reports_clean %>% count(customer_id, round) %>% filter(n > 1)

sum(is.na(reports_clean$customer_id))

#> sum(is.na(customers$customer_id))
#[1] 0
#> anyDuplicated(customers$customer_id)
#[1] 0
#> # Duplicate customer-round combinations in reports_clean
#  > reports_clean %>% count(customer_id, round) %>% filter(n > 1)
## A tibble: 0 × 3
## ℹ 3 variables: customer_id <chr>, round <dbl>, n <int>
#> sum(is.na(reports_clean$customer_id))
#[1] 0

customers_marked <- customers %>%
  mutate(customer_found = TRUE)

reports_joined <- reports_clean %>%
  left_join(
    customers_marked,
    by = join_by(customer_id),
    relationship = "many-to-one",
    na_matches = "never"
  ) %>%
  mutate(customer_found = replace_na(customer_found, FALSE))

reports_joined %>%
  select(customer_id, round, amount, region, customer_found)


# Only in reports_clean
reports_clean %>%
  anti_join(customers, by = join_by(customer_id), na_matches = "never") %>%
  distinct(customer_id)

# Only in customers
customers %>%
  anti_join(reports_clean, by = join_by(customer_id), na_matches = "never") %>%
  distinct(customer_id)


#C3 has customer_found = TRUE. C3 exists in customers, and its region is simply unknown there (an explicit missing value).
#C4 has customer_found = FALSE. C4 has no record in customers at all, so the missing region comes from a failed match. This is a data-integrity problem to investigate.


# guessed on data in customers_bad because it's not in the hw2 pdf 
customers_bad <- tibble(
  customer_id = c("C1", "C2", "C2", "C3", "C5"),
  region      = c("North", "South", "East", NA, "West")
)

reports_duplicated <- reports_clean %>%
  left_join(
    customers_bad,
    by = join_by(customer_id),
    relationship = "many-to-many",
    na_matches = "never"
  )

tibble(
  stage = c("before", "after"),
  rows = c(nrow(reports_clean), nrow(reports_duplicated)),
  total_amount = c(sum(reports_clean$amount, na.rm = TRUE),
                   sum(reports_duplicated$amount, na.rm = TRUE))
)

reports_duplicated %>% count(customer_id, round) %>% filter(n > 1)
#customer_id round     n
#<chr>       <dbl> <int>
#  1 C2              1     2
# customer 2 in round 1 is repeated, the total amount increases by 20 and the row count increases by 1


#relationships = many-to-one would raise an error

reports_wide <- reports_complete %>%
  select(customer_id, round, amount) %>%
  pivot_wider(
    names_from = round,
    values_from = amount,
    names_prefix = "round_"
  )

reports_wide

#Dropping NAs removes every missing cell, and it can’t tell the kinds apart. 
#It deletes the 6 absent rounds added by complete() and also C3 round 1, 
#which was a genuine recorded row with an unknown amount. 
#The result has 5 rows, not the original 6, and no longer shows that C3’s round 1 report existed









