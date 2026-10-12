library(tidyverse)
sales_raw <- tibble(
  sale_id = 1:8,
  customer_id = c("C1", "C2", "C1", "C3", "C2", "C4", "C5", "C2"),
  item_raw = c(" Pen", "PEN ", "Notebook", " pen ",
               "FOLDER", "Folder ", " ERASER ", "pen"),
  amount_raw = c("$10.00", "$20.00", NA, "$15.00",
                 "$30.00", "$25.00", NA, "$20.00"),
  discount_raw = c("0%", "10%", "5%", "0%", "20%", "10%", "0%", "0%"),
  code_raw = c("ST-101", "ON-102", "ST-103", "ON-104",
               "bad", "ST-106", "ON-107X", "on-108"),
  tags = c("gift;urgent", "online", "gift", "member",
           "online;member", "gift", "member", "gift;member")
)


sales_clean <- sales_raw %>%
  mutate(
    # Trim ends, collapse internal whitespace, lowercase
    item_clean = item_raw %>%
      str_squish() %>%
      str_to_lower(),
    
    # parse_number() drops "$" and "%"; NA stays NA
    amount        = parse_number(amount_raw),
    discount_rate = parse_number(discount_raw) / 100,
    
    net_amount = amount * (1 - discount_rate),
    
    size = case_when(
      is.na(net_amount) ~ "unrecorded",
      net_amount >= 20  ~ "large",
      TRUE              ~ "small"
    )
  )

sales_clean %>%
  select(sale_id, item_clean, amount, discount_rate, net_amount, size)
# A tibble: 8 × 6
#sale_id item_clean amount discount_rate net_amount size      
#<int> <chr>       <dbl>         <dbl>      <dbl> <chr>     
#  1       1 pen            10          0          10   small     
#2       2 pen            20          0.1        18   small     
#3       3 notebook       NA          0.05       NA   unrecorded
#4       4 pen            15          0          15   small     
#5       5 folder         30          0.2        24   large     
#6       6 folder         25          0.1        22.5 large     
#7       7 eraser         NA          0          NA   unrecorded
#8       8 pen            20          0          20   large     

sales_codes <- sales_clean %>%
  mutate(
    code_clean = code_raw %>% str_trim() %>% str_to_upper(),
    valid_code = str_detect(code_clean, "^(ST|ON)-\\d{3}$")
  )

invalid_codes <- sales_codes %>%
  filter(!valid_code) %>%
  select(sale_id, code_raw, code_clean)

invalid_codes


valid_code_parts <- sales_codes %>%
  filter(valid_code) %>%
  separate_wider_delim(
    code_clean,
    delim = "-",
    names = c("channel", "number"),
    cols_remove = FALSE
  )

valid_code_parts %>%
  select(sale_id, code_clean, channel, number)


sale_tags <- sales_clean %>%
  select(sale_id, tags) %>%
  separate_longer_delim(tags, delim = ";")

sale_tags
#separate_longer_delim returns a new row for each time it splits at the delimiter
#separate_wider_delim returns a string vector of the same size

customer_summary <- sales_clean %>%
  summarise(
    sales_n     = n(),
    known_n     = sum(!is.na(net_amount)),
    large_n     = sum(net_amount >= 20, na.rm = TRUE),
    large_share = if_else(known_n > 0, large_n / known_n, NA_real_),
    .by = customer_id
  ) %>%
  arrange(customer_id)

customer_summary

# C1’s large_share: The numerator is large_n = 0, because C1’s only known net amount 
# (sale 1, net 10) is below 20. The denominator is known_n = 1, not sales_n = 2, 
# because sale 3 has a missing amount and is excluded. So large_share = 0/1 = 0.

sales_factors <- sales_clean %>%
  mutate(
    item_factor = fct_infreq(factor(item_clean)),
    item_group  = fct_lump_n(factor(item_clean), n = 2, other_level = "Other")
  )

levels(sales_factors$item_factor)
levels(sales_factors$item_group)

fct_count(sales_factors$item_factor)
fct_count(sales_factors$item_group)

#Difference: Changing level order (fct_infreq()) 
#only rearranges the same categories, so no categories are lost and the counts per item 
#are unchanged. This affects how tables, plots, and models display the categories. 
#Combining categories (fct_lump_n()) changes the categories themselves by merging eraser 
#nd notebook into “Other”, so there are fewer levels and their counts are added together 
#(1 + 1 = 2).
















