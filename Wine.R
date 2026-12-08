
library(readxl); library(dplyr); library(lubridate); library(janitor); library(stringr)

path <- "~/Desktop/Wine Project/Master_Wine_Data.xlsx"   # your workbook
rd <- function(sheet, skip = 0) read_excel(path, sheet = sheet, skip = skip) |> clean_names() #"read this sheet and clean up its column names"

# --- helpers: make money and dates reliable ---
to_num <- function(x) {
  if (is.numeric(x)) return(x)
  neg <- grepl("^\\s*\\(.*\\)\\s*$", x)          # "($351.00)" = negative
  v <- parse_number(as.character(x))
  ifelse(neg, -abs(v), v)
}

to_date <- function(x) {
  if (inherits(x, c("POSIXct", "Date"))) return(as_date(x))
  as_date(parse_date_time(x, orders = c("mdy IMp", "mdy HM", "mdy")))
}

# --- WineDirect sheets (Item Sales Old + Item Sales) ---
wd_std <- function(df, src) df |> transmute(
  source       = src,
  order_number = as.character(order_number),
  date         = to_date(completed_date),
  customer_id  = as.numeric(customer_number),
  sku          = as.character(product_sku),
  product      = product_name,
  qty          = to_num(quantity_sold),
  revenue      = to_num(ext_item_price),
  discount     = to_num(item_discount),
  channel      = order_type,
  department   = department,
  club_at_sale = contact_status
)
#makes all columns the same from the item sales data set and the OP data set
# --- OrderPort sheet ---
op <- rd("OP") |> transmute(
  source       = "OP",
  order_number = as.character(order_number),
  date         = to_date(sale_date),
  customer_id  = as.numeric(customer_no),
  sku          = as.character(part_no),
  product      = product_title,
  qty          = to_num(qty),
  revenue      = to_num(net_revenue),
  discount     = NA_real_,
  channel      = order_source,
  department   = NA_character_,
  club_at_sale = wine_club_name
)

# --- 1. Line-item sales with your date cutoffs ---
sales <- bind_rows( #stacks three sheets on top of each other with each one being filtered to non overlapping dates
  wd_std(rd("Item sales old"), "WD_old") |> filter(date <= ymd("2022-07-31")),
  wd_std(rd("Item sales"),     "WD")     |> filter(date >= ymd("2022-08-01"), date <= ymd("2025-10-09")),
  op                                     |> filter(date >= ymd("2025-10-09"))
) |> mutate(order_key = paste(source, order_number, sep = "-")) #order key is primary key (unique) across systems

# ============ 2. CATEGORIZE ITEMS
sales <- sales |> mutate(
  p = coalesce(product, ""),
  s = coalesce(sku, ""),
  item_type = case_when(
    p == "" & s == "" ~ "Blank",
    
    str_detect(p, regex("tasting|guest|return member|new member \\$|waived|industry|ppf member", ignore_case = TRUE)) |
      str_detect(s, "^(NG|RG|RM|RI|NI)\\d+$")                                                  ~ "Tasting",
    
    str_detect(p, regex("bottle fee|processing fee|tip|reroute", ignore_case = TRUE)) |
      s %in% c("0003", "0004")                                                                 ~ "Fee",
    
    str_detect(p, regex("ticket|dinner|event|pairing|party|blade|bloc|meal|private t&t|day,|sept\\.", ignore_case = TRUE)) |
      str_detect(s, "^06\\d\\d$") | str_detect(s, "^(AZ|OH|CHI)")                              ~ "Event",
    
    str_detect(p, regex("cottage", ignore_case = TRUE))                                        ~ "Lodging",
    
    str_detect(p, regex("membership|waitlist|migrate", ignore_case = TRUE)) |
      str_detect(s, regex("Membership|^NM$|^WLM|^BLM|^Mig|CXLD|WAITLIST", ignore_case = TRUE)) ~ "Membership",
    
    str_detect(p, regex("cool ?pack|ship ?box|wooden box|insert|shipping", ignore_case = TRUE)) ~ "Shipping/Packaging",
    
    str_detect(p, regex("free|brochure|gift|card", ignore_case = TRUE))                        ~ "Promo",
    
    str_detect(p, "(^|\\D)(19|20)\\d{2}(\\D|$)")                                               ~ "Wine", 
    # a year anywhere in the name
    str_detect(s, "^[A-Z]+\\d{2,6}(M|3L)?$")                                                   ~ "Wine",  
    # codes like SAG22
    TRUE                                                                                       ~ "Other"
  )) |> select(-p, -s)
#assigned each SKU a category based on the patterns

#collapse to one row per order in orders df
# ============ 3. ORDERS: ONE ROW PER ORDER ============
orders <- sales |> group_by(order_key) |> summarise(
  source       = first(source),
  date         = min(date),
  customer_id  = first(customer_id),
  channel      = first(channel),
  revenue      = sum(revenue, na.rm = TRUE),
  wine_revenue = sum(revenue[item_type == "Wine"], na.rm = TRUE),
  bottles      = sum(qty[item_type == "Wine"], na.rm = TRUE),
  had_tasting  = any(item_type == "Tasting"),
  had_event    = any(item_type == "Event"),
  .groups = "drop")

# --- sanity checks ---
sales |> count(source) #row per system
sales |> summarise(across(c(date, revenue, customer_id), ~ sum(is.na(.)))) #missing values
sales |> count(item_type, sort = TRUE)#how many lines fall in each category
sales |> filter(item_type == "Other") |> count(sku, product, sort = TRUE) |> print(n = 50) #what ended up in "other"
sales |> filter(sku %in% c("0003", "0004")) |> count(sku, product) 
orders |> mutate(month = floor_date(date, "month")) |>
  group_by(month) |> summarise(revenue = sum(revenue), wine = sum(wine_revenue)) |> print(n = Inf)   # look for gaps / spikes

#revenue by month

saveRDS(sales,  "sales_clean.rds")
saveRDS(orders, "orders_clean.rds")
# next time: sales <- readRDS("sales_clean.rds")



