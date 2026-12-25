# ==============================================================================
#  E-COMMERCE SALES DATA ANALYSIS USING R
#  Interactive Executive & Predictive Dashboard | R Shiny + bslib + plotly + DT
#
#  Covers: Beauty (Male & Female), Fashion (Men & Women), Electronics,
#          Food & Beverages, Daily Grocery, and Home & Kitchen
#  Theme:  Option 7 — Luxury Black & Gold (Light & Dark Mode)
#
#  Authors: Manshi Sharma (BTEL25O1067) & Disha Gautam (BTEL25O1044)
#  Institution: Madhav Institute of Technology & Science, Gwalior (M.P.)
#
#  Run:  open this file in RStudio and click "Run App"
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(ggplot2)
  library(plotly)
  library(DT)
  library(scales)
})

# ==============================================================================
# 0. CONFIGURATION
# ==============================================================================
DATA_CANDIDATES    <- c("data/ecommerce_sales_dataset.csv", "ecommerce_sales_dataset.csv")
DEFAULT_CURRENCY   <- "₹"
CURRENCY_CHOICES   <- c(
  "Rs.  Indian Rupee (INR)"  = "Rs.",
  "$  US Dollar (USD)"     = "$",
  "€  Euro (EUR)"          = "€",
  "£  British Pound (GBP)" = "£",
  "¥  Japanese Yen (JPY)"  = "¥"
)
CURRENCY_RATES     <- c("Rs" = 1.0, "$" = 0.012, "€" = 0.011, "£" = 0.0095, "¥" = 1.80)

VIP_PERCENTILE     <- 0.90
EXCLUDE_BY_DEFAULT <- "Cancelled"

# Colour palette: Luxury Black & Gold (Executive / VIP theme)
COL <- list(
  navy    = "#111111",   # primary dark base (navbar start)
  navy2   = "#1C1C1C",   # secondary dark base (navbar end)
  slate   = "#57534E",   # warm charcoal text
  muted   = "#A8A29E",   # muted warm grey
  grid    = "#E7E5E4",   # subtle warm gridline
  blue    = "#D4AF37",   # primary Metallic Gold (charts/accents)
  sky     = "#F3E5AB",   # soft champagne gold highlight
  emerald = "#10B981",   # kept green for positive MoM growth clarity
  mint    = "#A7F3D0",   # soft mint gradient start for units bar chart
  amber   = "#C5A850",   # antique gold accent (forecast line / VIP)
  red     = "#EF4444",   # kept red for negative MoM growth clarity
  violet  = "#854D0E"    # deep bronze
)

SEG_LEVELS <- c("VIP / High Spender", "Repeat Buyer", "One-Time Buyer")
SEG_COLORS <- c(
  "VIP / High Spender" = "#D4AF37",  # Metallic Gold
  "Repeat Buyer"       = "#1C1C1C",  # Charcoal Black
  "One-Time Buyer"     = "#A8A29E"   # Warm Stone Grey
)

# ==============================================================================
# 1. BUILT-IN DAILY-LIFE DATASET & AUTOMATED CLEANING PIPELINE
# ==============================================================================

build_default_daily_life_data <- function() {
  set.seed(2026)
  catalog <- tibble::tribble(
    ~Product_Category,          ~Product_Name,                                  ~Price,
    # Beauty & Personal Care (Female Brands)
    "Beauty (Female)",          "Lakme 9to5 Primer Matte Lipstick",              550,
    "Beauty (Female)",          "Maybelline Fit Me Matte Foundation",            620,
    "Beauty (Female)",          "L'Oreal Paris Revitalift Hyaluronic Serum",     999,
    "Beauty (Female)",          "Mamaearth Ubtan Face Wash",                     259,
    "Beauty (Female)",          "Plum Green Tea Renewed Clarity Night Gel",      575,
    "Beauty (Female)",          "Nykaa Matte to Last Liquid Lipstick",           599,
    # Beauty & Grooming (Male Brands)
    "Beauty & Grooming (Male)", "Beardo Godfather Beard Oil",                    350,
    "Beauty & Grooming (Male)", "Ustraa De-Tan Face Scrub for Men",              399,
    "Beauty & Grooming (Male)", "Nivea Men Dark Spot Reduction Cream",           299,
    "Beauty & Grooming (Male)", "Gillette Mach3 Manual Shaving Razor Kit",       450,
    "Beauty & Grooming (Male)", "Park Avenue Damage Free Beer Shampoo",          240,
    "Beauty & Grooming (Male)", "Philips BT3231/15 Smart Beard Trimmer",        1695,
    # Fashion & Clothing (Men's Brands)
    "Fashion (Men)",            "Allen Solly Men's Slim Fit Formal Shirt",      1799,
    "Fashion (Men)",            "Peter England Men's Formal Trousers",          1599,
    "Fashion (Men)",            "Levi's 511 Men's Slim Fit Jeans",              2899,
    "Fashion (Men)",            "Nike Revolution 7 Men's Running Shoes",        3695,
    "Fashion (Men)",            "Puma Men's Classic Cotton Polo T-Shirt",       1299,
    "Fashion (Men)",            "Raymond Men's Tailored Casual Blazer",         4999,
    # Fashion & Clothing (Women's Brands)
    "Fashion (Women)",          "Biba Women's Printed Anarkali Kurta Set",      2499,
    "Fashion (Women)",          "W for Woman Straight Viscose Kurta",           1399,
    "Fashion (Women)",          "Zara Women's High-Waist Straight Jeans",       2990,
    "Fashion (Women)",          "Fabindia Handloom Cotton Silk Saree",          3490,
    "Fashion (Women)",          "Bata Women's Comfort Block Heels",             1199,
    "Fashion (Women)",          "H&M Women's Oversized Cotton Hoodie",          1899,
    # Electronics & Gadgets
    "Electronics",              "Apple iPhone 15 (128 GB)",                    69900,
    "Electronics",              "Samsung Galaxy S24 5G",                       64999,
    "Electronics",              "Sony WH-1000XM5 Wireless Headphones",          26990,
    "Electronics",              "boAt Airdopes 141 ANC Earbuds",                1399,
    "Electronics",              "Dell Inspiron 15 Core i5 Laptop",             54990,
    "Electronics",              "Mi 43-inch 4K Ultra HD Smart TV",             24999,
    "Electronics",              "Noise ColorFit Pro 5 Smart Watch",             3499,
    "Electronics",              "JBL Flip 6 Portable Bluetooth Speaker",        9999,
    # Food & Beverages
    "Food & Beverages",         "Maggi 2-Minute Masala Noodles (12-Pack)",       168,
    "Food & Beverages",         "Britannia Good Day Cashew Cookies (600g)",      120,
    "Food & Beverages",         "Nescafe Classic Instant Coffee Jar (200g)",     540,
    "Food & Beverages",         "Kellogg's Corn Flakes Original (875g)",         345,
    "Food & Beverages",         "Cadbury Dairy Milk Silk Chocolate Pack",        320,
    "Food & Beverages",         "Haldiram's Aloo Bhujia Namkeen (1 kg)",         245,
    "Food & Beverages",         "Tropicana 100% Orange Juice (1 L Pack of 2)",   230,
    "Food & Beverages",         "Tata Tea Gold Assam Tea Leaves (1 kg)",          560,
    # Daily Grocery & Household
    "Daily Grocery",            "Aashirvaad Shudh Chakki Atta (10 kg)",          465,
    "Daily Grocery",            "India Gate Classic Basmati Rice (5 kg)",        899,
    "Daily Grocery",            "Fortune Sunlite Refined Sunflower Oil (5 L)",   675,
    "Daily Grocery",            "Amul Pure Cow Ghee Tin (1 L)",                  635,
    "Daily Grocery",            "Surf Excel Matic Top Load Liquid (2 L)",        430,
    "Daily Grocery",            "Vim Dishwash Gel Lemon Refill Pouch (2 L)",     340,
    "Daily Grocery",            "Tata Iodized Crystal Salt (1 kg)",               28,
    "Daily Grocery",            "Colgate MaxFresh Peppermint Toothpaste (300g)",  195,
    # Home, Kitchen & Lifestyle
    "Home & Kitchen",           "Prestige Svachh Hard Anodised Pressure Cooker", 2150,
    "Home & Kitchen",           "Philips HL7756/00 750W Mixer Grinder",         3499,
    "Home & Kitchen",           "Milton Thermosteel Flask Bottle (1000 ml)",    1049,
    "Home & Kitchen",           "Bajaj Majesty MX 3 1250W Steam Iron",          1199,
    "Home & Kitchen",           "Amazon Brand Solimo Cotton Double Bedsheet",    899,
    "Home & Kitchen",           "Boldfit Anti-Skid EVA Yoga Mat (6mm)",          599
  )
  
  n_rows <- 3000
  items <- catalog[sample(seq_len(nrow(catalog)), size = n_rows, replace = TRUE), ]
  qty <- ifelse(
    items$Product_Category %in% c("Daily Grocery", "Food & Beverages"),
    sample(1:5, n_rows, replace = TRUE, prob = c(0.35, 0.30, 0.20, 0.10, 0.05)),
    sample(1:3, n_rows, replace = TRUE, prob = c(0.70, 0.22, 0.08))
  )
  discounts <- sample(c(0, 0.05, 0.10, 0.15, 0.20), n_rows, replace = TRUE,
                      prob = c(0.35, 0.25, 0.20, 0.12, 0.08))
  dates <- sample(seq(as.Date("2026-01-01"), as.Date("2026-12-31"), by = "day"),
                  size = n_rows, replace = TRUE)
  customers <- sprintf("CUST-%04d", sample(1:650, n_rows, replace = TRUE))
  statuses  <- sample(c("Delivered", "Shipped", "Processing", "Cancelled"),
                      size = n_rows, replace = TRUE, prob = c(0.78, 0.10, 0.06, 0.06))
  
  df <- tibble::tibble(
    Order_ID         = sprintf("ORD-%05d", seq_len(n_rows)),
    Product_Name     = items$Product_Name,
    Product_Category = items$Product_Category,
    Quantity         = qty,
    Price            = items$Price,
    Discount         = discounts,
    Order_Date       = format(dates, "%Y-%m-%d"),
    Customer_ID      = customers,
    Order_Status     = statuses,
    Revenue          = round(qty * items$Price * (1 - discounts), 2)
  )
  if (!dir.exists("data")) dir.create("data", showWarnings = FALSE)
  try(write.csv(df, "data/ecommerce_sales_dataset.csv", row.names = FALSE), silent = TRUE)
  df
}

load_raw_data <- function(custom_path = NULL) {
  if (!is.null(custom_path) && file.exists(custom_path)) {
    return(read.csv(custom_path, stringsAsFactors = FALSE, check.names = FALSE,
                    na.strings = c("", "NA", "N/A", "null"), fileEncoding = "UTF-8-BOM"))
  }
  path <- DATA_CANDIDATES[file.exists(DATA_CANDIDATES)][1]
  if (!is.na(path) && file.exists(path)) {
    return(read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                    na.strings = c("", "NA", "N/A", "null"), fileEncoding = "UTF-8-BOM"))
  }
  build_default_daily_life_data()
}

clean_sales <- function(raw) {
  df <- as_tibble(raw)
  names(df) <- trimws(names(df))
  n_raw <- nrow(df)
  
  if ("Category"   %in% names(df) && !"Product_Category" %in% names(df)) df <- rename(df, Product_Category = Category)
  if ("Unit_Price" %in% names(df) && !"Price"            %in% names(df)) df <- rename(df, Price = Unit_Price)
  
  required <- c("Order_ID", "Product_Name", "Product_Category", "Quantity",
                "Price", "Order_Date", "Customer_ID")
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0) {
    stop("Dataset is missing required column(s): ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  
  if (!"Discount"     %in% names(df)) df$Discount     <- 0
  if (!"Order_Status" %in% names(df)) df$Order_Status <- "Delivered"
  if (!"Revenue"      %in% names(df)) df$Revenue      <- NA_real_
  
  df <- df %>%
    mutate(
      Order_Date       = as.Date(suppressWarnings(
        parse_date_time(as.character(Order_Date),
                        orders = c("Ymd", "dmY", "Ymd HMS", "dmY HMS"),
                        quiet = TRUE))),
      Quantity         = suppressWarnings(as.numeric(Quantity)),
      Price            = suppressWarnings(as.numeric(Price)),
      Discount         = suppressWarnings(as.numeric(Discount)),
      Revenue_Reported = suppressWarnings(as.numeric(Revenue)),
      Discount         = case_when(is.na(Discount) ~ 0,
                                   Discount > 1   ~ Discount / 100,
                                   TRUE           ~ Discount),
      across(c(Order_ID, Product_Name, Product_Category, Customer_ID, Order_Status), trimws)
    )
  
  core <- c("Order_ID", "Product_Name", "Product_Category", "Quantity",
            "Price", "Order_Date", "Customer_ID")
  n0 <- nrow(df)
  df <- df %>% filter(if_all(all_of(core), ~ !is.na(.x)))
  n_na <- n0 - nrow(df)
  
  n0 <- nrow(df)
  df <- df %>% distinct(Order_ID, .keep_all = TRUE)
  n_dup <- n0 - nrow(df)
  
  n0 <- nrow(df)
  df <- df %>% filter(Quantity > 0, Price >= 0)
  n_invalid <- n0 - nrow(df)
  
  df <- df %>%
    mutate(Revenue = round(Quantity * Price * (1 - Discount), 2))
  n_fixed <- sum(!is.na(df$Revenue_Reported) &
                   abs(df$Revenue_Reported - df$Revenue) > 0.015)
  
  df <- df %>%
    mutate(Order_Month = floor_date(Order_Date, "month"),
           Order_Year  = year(Order_Date)) %>%
    arrange(Order_Date, Order_ID)
  
  log <- tibble::tibble(
    Check = c("Rows in raw file",
              "Removed: missing / unparseable values in core columns",
              "Removed: duplicate Order_ID",
              "Removed: invalid Quantity or Price (<= 0)",
              "Revenue values corrected (stored value off by > 1 cent)",
              "Rows in cleaned dataset"),
    Rows  = c(n_raw, n_na, n_dup, n_invalid, n_fixed, nrow(df))
  )
  list(data = df, log = log)
}

DEFAULT_CLEANED <- clean_sales(load_raw_data())
if (nrow(DEFAULT_CLEANED$data) == 0) {
  stop("No valid rows left after cleaning - please check the CSV.", call. = FALSE)
}

make_cat_colors <- function(cats) {
  base_cols <- c(
    "#D4AF37",  # Metallic Gold
    "#1C1C1C",  # Rich Black
    "#C5A850",  # Antique Gold
    "#78350F",  # Deep Bronze
    "#EAB308",  # Bright Gold
    "#57534E",  # Warm Charcoal
    "#A16207",  # Dark Ochre
    "#A8A29E"   # Muted Stone
  )
  if (length(cats) <= length(base_cols)) {
    setNames(base_cols[seq_along(cats)], cats)
  } else {
    setNames(colorRampPalette(base_cols)(length(cats)), cats)
  }
}

# ==============================================================================
# 2. ANALYTICAL & FORECASTING HELPER FUNCTIONS
# ==============================================================================

customer_summary <- function(df) {
  cust <- df %>%
    group_by(Customer_ID) %>%
    summarise(Orders      = n_distinct(Order_ID),
              Units       = sum(Quantity),
              Total_Spend = sum(Revenue),
              Last_Order  = max(Order_Date),
              .groups = "drop")
  vip_cut <- quantile(cust$Total_Spend, VIP_PERCENTILE, na.rm = TRUE, names = FALSE)
  cust %>%
    mutate(Segment = case_when(Total_Spend >= vip_cut ~ "VIP / High Spender",
                               Orders >= 2            ~ "Repeat Buyer",
                               TRUE                   ~ "One-Time Buyer"),
           Segment = factor(Segment, levels = SEG_LEVELS))
}

monthly_summary <- function(df) {
  df %>%
    group_by(Order_Month) %>%
    summarise(Revenue = sum(Revenue), Orders = n_distinct(Order_ID),
              Units = sum(Quantity), .groups = "drop") %>%
    complete(Order_Month = seq(min(Order_Month), max(Order_Month), by = "month"),
             fill = list(Revenue = 0, Orders = 0, Units = 0)) %>%
    arrange(Order_Month) %>%
    mutate(MoM = if_else(lag(Revenue) > 0, (Revenue / lag(Revenue) - 1) * 100, NA_real_),
           MA3 = if (n() >= 3) as.numeric(stats::filter(Revenue, rep(1 / 3, 3), sides = 1)) else NA_real_)
}

forecast_revenue <- function(m_df, horizon = 3) {
  if (nrow(m_df) < 3) return(NULL)
  m_df <- m_df %>% mutate(t = row_number())
  fit  <- lm(Revenue ~ t, data = m_df)
  last_month <- max(m_df$Order_Month)
  future_t   <- (nrow(m_df) + 1):(nrow(m_df) + horizon)
  preds      <- pmax(0, predict(fit, newdata = data.frame(t = future_t)))
  tibble::tibble(
    Order_Month = seq(last_month %m+% months(1), by = "month", length.out = horizon),
    Forecast    = round(preds, 2)
  )
}

product_summary <- function(df) {
  df %>%
    group_by(Product_Name) %>%
    summarise(Product_Category = first(Product_Category),
              Revenue = sum(Revenue), Units = sum(Quantity),
              Orders = n_distinct(Order_ID), .groups = "drop")
}

category_summary <- function(df) {
  df %>%
    group_by(Product_Category) %>%
    summarise(Revenue = sum(Revenue), Orders = n_distinct(Order_ID),
              Units = sum(Quantity), .groups = "drop") %>%
    mutate(Share = Revenue / sum(Revenue), AOV = Revenue / Orders) %>%
    arrange(desc(Revenue))
}

compute_kpis <- function(df) {
  if (nrow(df) == 0) {
    return(list(revenue = 0, orders = 0, units = 0, aov = NA_real_, customers = 0,
                repeat_rate = NA_real_, top_category = "—", top_share = NA_real_))
  }
  cust <- customer_summary(df)
  cats <- category_summary(df)
  orders <- n_distinct(df$Order_ID)
  list(revenue      = sum(df$Revenue),
       orders       = orders,
       units        = sum(df$Quantity),
       aov          = sum(df$Revenue) / orders,
       customers    = nrow(cust),
       repeat_rate  = mean(cust$Orders >= 2) * 100,
       top_category = cats$Product_Category[1],
       top_share    = cats$Share[1] * 100)
}

# ==============================================================================
# 3. FORMATTING HELPERS & GGPLOT THEME (with real exchange rate conversion)
# ==============================================================================
get_rate <- function(cur) {
  r <- CURRENCY_RATES[cur]
  if (is.na(r)) 1.0 else unname(r)
}

fmt_money <- function(x, cur = DEFAULT_CURRENCY) {
  rate <- get_rate(cur)
  vapply(x * rate, function(v) {
    if (is.na(v)) return("—")
    if (abs(v) >= 1e9) paste0(cur, formatC(v / 1e9, format = "f", digits = 2), "B")
    else if (abs(v) >= 1e6) paste0(cur, formatC(v / 1e6, format = "f", digits = 2), "M")
    else if (abs(v) >= 1e4) paste0(cur, formatC(v / 1e3, format = "f", digits = 1), "K")
    else paste0(cur, formatC(v, format = "f", digits = 2, big.mark = ","))
  }, character(1))
}

make_axis_fmt <- function(cur) {
  rate <- get_rate(cur)
  function(x) {
    vapply(x * rate, function(v) {
      if (is.na(v)) return("")
      if (abs(v) >= 1e6) paste0(cur, round(v / 1e6, 1), "M")
      else if (abs(v) >= 1e3) paste0(cur, round(v / 1e3, 1), "K")
      else paste0(cur, round(v))
    }, character(1))
  }
}

fmt_full  <- function(x, cur = DEFAULT_CURRENCY) paste0(cur, comma(round(x * get_rate(cur))))
fmt_int   <- function(x) ifelse(is.na(x), "—", comma(round(x)))
fmt_pct   <- function(x) ifelse(is.na(x), "—", paste0(formatC(x, format = "f", digits = 1), "%"))

theme_dash <- function(dark = FALSE, base = 12) {
  txt_col  <- if (dark) "#CBD5E1" else COL$slate
  grid_col <- if (dark) "#2A2A2A" else COL$grid
  theme_minimal(base_size = base) +
    theme(text = element_text(colour = txt_col),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = grid_col, linewidth = 0.4),
          axis.text = element_text(colour = txt_col),
          legend.position = "none",
          plot.margin = margin(6, 10, 6, 6))
}

style_plotly <- function(p, dark = FALSE) {
  txt_col <- if (dark) "#CBD5E1" else COL$slate
  p %>%
    layout(font = list(family = "Inter, system-ui, -apple-system, Segoe UI, sans-serif",
                       color = txt_col),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           hoverlabel = list(font = list(size = 13))) %>%
    config(displaylogo = FALSE, displayModeBar = FALSE)
}
gg_to_plotly <- function(p, dark = FALSE) {
  suppressWarnings(ggplotly(p, tooltip = "text")) %>% style_plotly(dark = dark)
}
quiet <- function(x) suppressWarnings(x)
need_data <- function(df, msg = "No orders match the current filters. Widen the date range or press 'Reset all filters'.") {
  validate(need(nrow(df) > 0, msg))
}

# ==============================================================================
# 4. THEME + CSS  (Option 7: Luxury Black & Gold)
# ==============================================================================
app_theme <- bs_theme(
  version   = 5,
  bg        = "#FAF9F6",   # soft ivory background in Light Mode
  fg        = "#111111",
  primary   = "#D4AF37",   # gold primary buttons & active states
  secondary = "#57534E",
  success   = "#10B981",
  base_font = font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"),
  "border-radius" = "0.75rem"
)

APP_CSS <- sprintf("
  body { background: #FAF9F6; transition: background-color 0.25s ease, color 0.25s ease; }

  /* ---- Navbar ---- */
  .navbar { background: linear-gradient(100deg, %s 0%%, %s 100%%) !important;
            border-bottom: 2px solid #D4AF37;
            box-shadow: 0 2px 14px rgba(0,0,0,.35); }
  .navbar .navbar-brand, .navbar .navbar-brand * { color: #F3E5AB !important; font-weight: 700; letter-spacing: .3px; }
  .navbar .nav-link { color: rgba(255,255,255,.78) !important; font-weight: 500; }
  .navbar .nav-link:hover { color: #F3E5AB !important; }
  .navbar .nav-link.active { color: #D4AF37 !important; border-bottom: 2px solid #D4AF37; }
  .navbar .navbar-toggler { border-color: rgba(212,175,55,.5); }
  .navbar bslib-input-dark-mode { color: #F3E5AB !important; --bs-body-color: #F3E5AB; }

  /* ---- Sidebar & Cards ---- */
  .bslib-sidebar-layout > .sidebar { background: #FFFFFF; border-right: 1px solid #E7E5E4; }
  .sidebar-title { color: #111111; font-weight: 700; }
  .card { border: 1px solid #E7E5E4; border-radius: 14px;
          box-shadow: 0 2px 8px rgba(17,17,17,.05), 0 10px 26px rgba(17,17,17,.04); }
  .card-header { background: transparent; color: #111111; font-weight: 600;
                 border-bottom: 1px solid #F0EEEA; padding-top: .8rem; }
  .card-header small { color: %s; font-weight: 400; margin-left: .4rem; }

  /* ---- Executive Insight Banner ---- */
  .exec-banner {
    background: linear-gradient(90deg, rgba(212,175,55,0.14) 0%%, rgba(17,17,17,0.05) 100%%);
    border-left: 4px solid #D4AF37;
    border-radius: 12px;
    padding: 12px 16px;
    margin-bottom: 14px;
    font-size: 0.92rem;
  }

  /* ---- Footer ---- */
  .app-footer {
    margin-top: 24px; padding: 14px 18px; border-top: 1px solid #E7E5E4;
    font-size: 0.84rem; color: #57534E; display: flex; justify-content: space-between;
    flex-wrap: wrap; gap: 8px;
  }

  /* ---- Dark Mode Overrides ---- */
  [data-bs-theme='dark'] body { background: #0E0E0E !important; color: #F5F5F4 !important; }
  [data-bs-theme='dark'] .bslib-sidebar-layout > .sidebar {
    background: #141414 !important; border-right: 1px solid #2A2A2A !important; color: #F5F5F4 !important;
  }
  [data-bs-theme='dark'] .sidebar-title { color: #F3E5AB !important; }
  [data-bs-theme='dark'] .card {
    background: #161616 !important; border: 1px solid rgba(212,175,55,0.28) !important;
    box-shadow: 0 8px 24px rgba(0,0,0,.50) !important; color: #F5F5F4 !important;
  }
  [data-bs-theme='dark'] .card-header {
    color: #F3E5AB !important; border-bottom: 1px solid #262626 !important;
  }
  [data-bs-theme='dark'] .exec-banner {
    background: linear-gradient(90deg, rgba(212,175,55,0.20) 0%%, rgba(28,28,28,0.85) 100%%) !important;
    color: #F3E5AB !important; border-left-color: #D4AF37 !important;
  }
  [data-bs-theme='dark'] .app-footer { border-top-color: #2A2A2A; color: #A8A29E; }
  [data-bs-theme='dark'] .form-control, [data-bs-theme='dark'] .selectize-input,
  [data-bs-theme='dark'] .form-select {
    background-color: #1F1F1F !important; color: #F5F5F4 !important; border-color: #3A3A3A !important;
  }
  [data-bs-theme='dark'] .selectize-dropdown {
    background-color: #1F1F1F !important; color: #F5F5F4 !important; border-color: #3A3A3A !important;
  }
  [data-bs-theme='dark'] table.dataTable, [data-bs-theme='dark'] table.dataTable td,
  [data-bs-theme='dark'] table.dataTable th {
    color: #F5F5F4 !important; border-color: #2A2A2A !important;
  }
  [data-bs-theme='dark'] .guide-step {
    background: #1C1C1C !important; border-left: 4px solid #D4AF37 !important;
  }

  /* ---- KPI Value Boxes (Black & Gold Gradients) ---- */
  .bslib-value-box { border: 1px solid rgba(212,175,55,0.45); border-radius: 16px; color: #fff !important;
                     box-shadow: 0 8px 22px rgba(0,0,0,.22); }
  .bslib-value-box.vb-blue    { background: linear-gradient(135deg, #1C1C1C 0%%, #111111 65%%, #3B2F0B 100%%) !important; }
  .bslib-value-box.vb-navy    { background: linear-gradient(135deg, #111111 0%%, #262626 100%%) !important; }
  .bslib-value-box.vb-emerald { background: linear-gradient(135deg, #C5A850 0%%, #8F7122 100%%) !important; color: #111111 !important; }
  .bslib-value-box.vb-slate   { background: linear-gradient(135deg, #2C2A27 0%%, #171614 100%%) !important; }
  .bslib-value-box.vb-mini    { box-shadow: 0 4px 14px rgba(0,0,0,.16); }
  .bslib-value-box.vb-emerald .value-box-showcase,
  .bslib-value-box.vb-emerald .value-box-showcase * { color: #111111 !important; -webkit-text-fill-color: #111111 !important; }
  .bslib-value-box .value-box-title { opacity: .88; font-weight: 600; text-transform: uppercase;
                                      font-size: .72rem; letter-spacing: .8px; }
  .bslib-value-box .value-box-value { font-weight: 800; }
  .bslib-value-box .value-box-showcase, .bslib-value-box .value-box-showcase * { color: #F3E5AB !important; }
  .bslib-value-box .value-box-showcase i, .bslib-value-box .value-box-showcase .fa {
    font-size: 2.1rem; background: none !important; -webkit-text-fill-color: #F3E5AB !important; }
  .bslib-value-box.vb-emerald .value-box-showcase i { -webkit-text-fill-color: #111111 !important; }
  .bslib-value-box small, .vb-sub { opacity: .88; font-size: .8rem; display: block; }

  /* ---- Buttons & Guide ---- */
  .btn-primary { background-color: #D4AF37; border-color: #C5A850; color: #111111; font-weight: 700; }
  .btn-primary:hover { background-color: #C5A850; border-color: #A16207; color: #111111; }
  .btn-outline-primary { border-color: #D4AF37; color: #8F7122; font-weight: 600; }
  .btn-outline-primary:hover { background-color: #D4AF37; border-color: #D4AF37; color: #111111; }
  table.dataTable thead th { color: #111111; }
  .shiny-output-error-validation { color: %s; font-weight: 500; padding: 1.2rem; text-align: center; }
  .method h6 { color: #8F7122; font-weight: 700; margin-top: 1rem; }
  .method li { margin-bottom: .25rem; }
  .guide-step { background: #FAF9F6; border-left: 4px solid #D4AF37; padding: 14px 18px;
                border-radius: 10px; margin-bottom: 12px; }
  .guide-badge { display: inline-block; background: #111111; color: #F3E5AB; font-weight: 700;
                 font-size: 0.78rem; padding: 2px 10px; border-radius: 999px; margin-bottom: 6px;
                 border: 1px solid #D4AF37; }
", COL$navy, COL$navy2, COL$muted, COL$slate)

# ==============================================================================
# 5. USER INTERFACE
# ==============================================================================
kpi_box <- function(title, output_id, sub_id, icon_name, cls, mini = FALSE) {
  value_box(
    title    = title,
    value    = textOutput(output_id, inline = TRUE),
    showcase = icon(icon_name),
    class    = paste(cls, if (mini) "vb-mini"),
    if (!is.null(sub_id)) span(class = "vb-sub", textOutput(sub_id, inline = TRUE))
  )
}

INIT_DATA   <- DEFAULT_CLEANED$data
INIT_MIN    <- min(INIT_DATA$Order_Date)
INIT_MAX    <- max(INIT_DATA$Order_Date)
INIT_CATS   <- sort(unique(INIT_DATA$Product_Category))
INIT_PRODS  <- sort(unique(INIT_DATA$Product_Name))
INIT_STATUS <- sort(unique(INIT_DATA$Order_Status))
INIT_DEF_ST <- setdiff(INIT_STATUS, EXCLUDE_BY_DEFAULT)
if (length(INIT_DEF_ST) == 0) INIT_DEF_ST <- INIT_STATUS
INIT_N_PROD <- n_distinct(INIT_DATA$Product_Name)

ui <- page_navbar(
  title        = tagList(icon("chart-line"), "E-Commerce Sales Analytics"),
  window_title = "E-Commerce Sales Analysis",
  id           = "main_nav",
  theme        = app_theme,
  fillable     = FALSE,
  header       = tags$style(HTML(APP_CSS)),
  
  sidebar = sidebar(
    title = "Controls & Filters", width = 320,
    selectInput("currency", "Display currency (auto-converts)",
                choices = CURRENCY_CHOICES, selected = DEFAULT_CURRENCY),
    fileInput("upload_csv", "Upload custom CSV (optional)",
              accept = c(".csv", "text/csv"), placeholder = "Daily-life Multi-Brand CSV"),
    uiOutput("dataset_badge"),
    hr(),
    dateRangeInput("date_range", "Date range",
                   start = INIT_MIN, end = INIT_MAX, min = INIT_MIN, max = INIT_MAX,
                   format = "yyyy-mm-dd", separator = " to "),
    selectizeInput("categories", "Product category",
                   choices = INIT_CATS, selected = INIT_CATS, multiple = TRUE,
                   options = list(plugins = list("remove_button"), placeholder = "Select categories")),
    selectizeInput("products", "Search & select products (by category)",
                   choices = INIT_PRODS, selected = NULL, multiple = TRUE,
                   options = list(
                     plugins     = list("remove_button"),
                     placeholder = "All products in selected category (type brand/item...)"
                   )),
    checkboxGroupInput("statuses", "Order status", choices = INIT_STATUS, selected = INIT_DEF_ST),
    sliderInput("top_n", "Top N products", min = 1, max = max(3, min(20, INIT_N_PROD)),
                value = min(10, INIT_N_PROD), step = 1, ticks = FALSE),
    radioButtons("rank_by", "Rank products by",
                 choices = c("Revenue" = "Revenue", "Units sold" = "Units"), inline = TRUE),
    actionButton("reset", "Reset all filters", icon = icon("rotate-left"), class = "btn-outline-primary w-100"),
    hr(),
    uiOutput("filter_summary")
  ),
  
  nav_panel(
    title = tagList(icon("gauge-high"), "Overview"),
    uiOutput("exec_insight_banner"),
    layout_columns(
      col_widths = c(3, 3, 3, 3), fill = FALSE,
      kpi_box("Total Revenue",        "kpi_revenue",  "kpi_revenue_sub", "indian-rupee-sign", "vb-blue"),
      kpi_box("Total Orders",         "kpi_orders",   "kpi_orders_sub",  "cart-shopping",     "vb-navy"),
      kpi_box("Average Order Value",  "kpi_aov",      "kpi_aov_sub",     "receipt",           "vb-emerald"),
      kpi_box("Top Category",         "kpi_topcat",   "kpi_topcat_sub",  "trophy",            "vb-slate")
    ),
    layout_columns(
      col_widths = c(4, 4, 4), fill = FALSE, class = "mt-1",
      kpi_box("Units Sold",           "kpi_units",     NULL, "boxes-stacked", "vb-navy",    mini = TRUE),
      kpi_box("Unique Customers",     "kpi_customers", NULL, "users",         "vb-blue",    mini = TRUE),
      kpi_box("Repeat Purchase Rate", "kpi_repeat",    NULL, "repeat",        "vb-emerald", mini = TRUE)
    ),
    layout_columns(
      col_widths = c(8, 4), class = "mt-2",
      card(full_screen = TRUE, height = 430,
           card_header("Monthly revenue trend & 3-month forecast",
                       tags$small("green dashed = 3-mo moving avg | gold dotted = linear forecast")),
           plotlyOutput("plot_trend", height = "100%")),
      card(full_screen = TRUE, height = 430,
           card_header("Category revenue share"),
           plotlyOutput("plot_donut", height = "100%"))
    ),
    layout_columns(
      col_widths = c(6, 6), class = "mt-2",
      card(full_screen = TRUE, height = 460,
           card_header(textOutput("title_top_products", inline = TRUE)),
           plotlyOutput("plot_top_products", height = "100%")),
      card(full_screen = TRUE, height = 460,
           card_header("Customer purchasing behaviour", tags$small("order frequency vs total spend")),
           plotlyOutput("plot_customers", height = "100%"))
    )
  ),
  
  nav_panel(
    title = tagList(icon("magnifying-glass-chart"), "Deep Dive"),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, height = 460,
           card_header(textOutput("title_rank_rev", inline = TRUE)),
           plotlyOutput("plot_rank_rev", height = "100%")),
      card(full_screen = TRUE, height = 460,
           card_header(textOutput("title_rank_units", inline = TRUE)),
           plotlyOutput("plot_rank_units", height = "100%"))
    ),
    layout_columns(
      col_widths = c(7, 5), class = "mt-2",
      card(full_screen = TRUE, height = 380,
           card_header("Month-over-Month revenue growth", tags$small("green = growth, red = decline")),
           plotlyOutput("plot_mom", height = "100%")),
      card(full_screen = TRUE, height = 380,
           card_header("Order volume by category"),
           plotlyOutput("plot_cat_orders", height = "100%"))
    ),
    layout_columns(
      col_widths = c(6, 6), class = "mt-2",
      card(card_header("Category performance"), DTOutput("tbl_categories", fill = FALSE)),
      card(card_header("Customer segments"), DTOutput("tbl_segments", fill = FALSE))
    )
  ),
  
  nav_panel(
    title = tagList(icon("table"), "Data Explorer"),
    card(
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Cleaned & filtered dataset"),
        downloadButton("download_csv", "Download Filtered Report (.csv)", class = "btn-primary btn-sm")
      ),
      DTOutput("tbl_data", fill = FALSE)
    ),
    card(class = "mt-2", card_header("Data-quality report (automated cleaning pipeline)"),
         tableOutput("tbl_dq"))
  ),
  
  nav_panel(
    title = tagList(icon("book-open"), "User Guide"),
    card(
      class = "method",
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Welcome! Beginner's Guide to Using E-Commerce Sales Analytics"),
        actionButton("open_know_more", "Quick Summary Popup", icon = icon("circle-question"), class = "btn-primary btn-sm")
      ),
      tags$p("This dashboard analyzes everyday consumer brands across Male & Female Beauty, Men's & Women's Fashion, Electronics, Food & Beverages, Daily Grocery, and Home & Kitchen:"),
      
      div(class = "guide-step",
          span(class = "guide-badge", "STEP 1 — CURRENCY, THEME & CSV UPLOAD"),
          tags$h6("Customize Currency, Light/Dark Mode, or Upload Your Own CSV"),
          tags$p("Use the Display Currency menu in the sidebar to switch between INR (₹), USD ($), EUR (€), GBP (£), or JPY (¥)—all monetary figures convert automatically. Toggle Light/Dark Mode using the Sun/Moon icon in the top-right bar, or upload any custom CSV file.")
      ),
      
      div(class = "guide-step",
          span(class = "guide-badge", "STEP 2 — FILTER BY CATEGORY & SEARCH BRANDS / PRODUCTS"),
          tags$h6("Slice Sales by Category & Search Specific Daily-Life Products"),
          tags$p("Select categories such as Beauty (Female), Beauty & Grooming (Male), Fashion (Men), Fashion (Women), Electronics, Food & Beverages, Daily Grocery, or Home & Kitchen. The 'Search & select products' box automatically updates to show matching brands (e.g., Lakme, Beardo, Allen Solly, Biba, Apple, Maggi, Aashirvaad). Click 'Reset all filters' anytime to restore everything.")
      ),
      
      div(class = "guide-step",
          span(class = "guide-badge", "STEP 3 — READ EXECUTIVE INSIGHTS & FORECASTS (OVERVIEW TAB)"),
          tags$h6("Instant Business Takeaways & 3-Month Projection"),
          tags$p("The automated Executive Summary banner highlights your leading category and peak sales month. The Monthly Revenue Trend chart plots actual revenue alongside a 3-month moving average and a 3-month linear regression forecast.")
      ),
      
      div(class = "guide-step",
          span(class = "guide-badge", "STEP 4 — COMPARE RANKINGS & SEGMENTS (DEEP DIVE TAB)"),
          tags$h6("Revenue vs. Units Sold & Customer Loyalty"),
          tags$p("Switch to Deep Dive to compare top products by revenue versus unit volume, inspect Month-over-Month growth bars, and review VIP, Repeat, and One-Time Buyer breakdown tables.")
      ),
      
      div(class = "guide-step",
          span(class = "guide-badge", "STEP 5 — SEARCH & EXPORT DATA (DATA EXPLORER TAB)"),
          tags$h6("Audit Raw Records & Download Reports"),
          tags$p("Search individual Order IDs, review the automated Data-Quality log, and click 'Download Filtered Report (.csv)' to export your filtered data.")
      )
    )
  ),
  
  nav_panel(
    title = tagList(icon("circle-info"), "Methodology"),
    card(
      class = "method",
      card_header("Analytical & Statistical Methodology"),
      tags$h6("1. Multi-Domain Consumer Catalog & Cleaning Pipeline"),
      tags$ul(
        tags$li("Covers 8 everyday retail categories: Beauty (Female), Beauty & Grooming (Male), Fashion (Men), Fashion (Women), Electronics, Food & Beverages, Daily Grocery, and Home & Kitchen."),
        tags$li("Order_Date is parsed with lubridate; missing values, duplicate Order_IDs, and invalid quantities are removed automatically."),
        tags$li("Net revenue is verified as Quantity × Price × (1 − Discount).")
      ),
      tags$h6("2. Cascading Category & Product Search Filtering"),
      tags$ul(
        tags$li("Selecting or removing Product Categories dynamically updates the searchable Product selector to show only matching items."),
        tags$li("Leaving the Product search box empty displays all items within the active categories; selecting specific products narrows all KPIs and charts to those items.")
      ),
      tags$h6("3. Currency Conversion & Predictive Forecasting"),
      tags$ul(
        tags$li("Base INR (₹) values convert dynamically using built-in exchange multipliers (₹, $, €, £, ¥)."),
        tags$li("The 3-month revenue forecast fits an Ordinary Least Squares linear model (lm(Revenue ~ Month_Index)) over the selected chronological window.")
      )
    )
  ),
  
  footer = div(
    class = "app-footer",
    span(icon("graduation-cap"), " SIP Project: E-Commerce Sales Data Analysis Using R  |  ",
         tags$b("Manshi Sharma (BTEL25O1067)"), " & ", tags$b("Disha Gautam (BTEL25O1044)")),
    span("Madhav Institute of Technology & Science, Gwalior (M.P.)")
  ),
  
  nav_spacer(),
  nav_item(
    actionLink("know_more_nav", label = tagList(icon("circle-question"), "Know More"),
               class = "nav-link", style = "cursor: pointer;")
  ),
  nav_item(
    input_dark_mode(id = "dark_mode", mode = "light")
  )
)

# ==============================================================================
# 6. SERVER
# ==============================================================================
server <- function(input, output, session) {
  
  active_dataset <- reactiveVal(list(
    data   = DEFAULT_CLEANED$data,
    log    = DEFAULT_CLEANED$log,
    source = "Daily-Life Multi-Brand Dataset (3,000 Orders)"
  ))
  
  observeEvent(input$upload_csv, {
    req(input$upload_csv)
    tryCatch({
      raw_up   <- load_raw_data(input$upload_csv$datapath)
      clean_up <- clean_sales(raw_up)
      if (nrow(clean_up$data) == 0) stop("Uploaded CSV has 0 valid rows after cleaning.")
      active_dataset(list(
        data   = clean_up$data,
        log    = clean_up$log,
        source = input$upload_csv$name
      ))
      d <- clean_up$data
      cats   <- sort(unique(d$Product_Category))
      prods  <- sort(unique(d$Product_Name))
      sts    <- sort(unique(d$Order_Status))
      def_st <- setdiff(sts, EXCLUDE_BY_DEFAULT)
      if (length(def_st) == 0) def_st <- sts
      updateDateRangeInput(session, "date_range", start = min(d$Order_Date), end = max(d$Order_Date),
                           min = min(d$Order_Date), max = max(d$Order_Date))
      updateSelectizeInput(session, "categories", choices = cats, selected = cats)
      updateSelectizeInput(session, "products", choices = prods, selected = character(0))
      updateCheckboxGroupInput(session, "statuses", choices = sts, selected = def_st)
      updateSliderInput(session, "top_n", max = max(3, min(20, n_distinct(d$Product_Name))),
                        value = min(10, n_distinct(d$Product_Name)))
      showNotification(paste("Loaded:", input$upload_csv$name), type = "message")
    }, error = function(e) {
      showNotification(paste("Upload error:", e$message), type = "error", duration = 8)
    })
  })
  
  observeEvent(input$categories, {
    d <- active_dataset()$data
    if (length(input$categories) == 0) {
      updateSelectizeInput(session, "products", choices = character(0), selected = character(0))
    } else {
      avail_prods <- d %>%
        filter(Product_Category %in% input$categories) %>%
        pull(Product_Name) %>%
        unique() %>%
        sort()
      kept_selected <- intersect(input$products, avail_prods)
      updateSelectizeInput(session, "products", choices = avail_prods, selected = kept_selected)
    }
  }, ignoreNULL = FALSE)
  
  output$dataset_badge <- renderUI({
    src <- active_dataset()$source
    tags$small(class = "text-muted d-block mt-1", icon("database"), " Active: ", tags$b(src))
  })
  
  cur <- reactive({
    if (is.null(input$currency) || !nzchar(input$currency)) DEFAULT_CURRENCY else input$currency
  })
  
  is_dark <- reactive({
    identical(input$dark_mode, "dark")
  })
  
  show_know_more_modal <- function() {
    showModal(modalDialog(
      title = tagList(icon("circle-info"), " About E-Commerce Sales Analytics"),
      size = "l",
      easyClose = TRUE,
      footer = tagList(
        actionButton("go_user_guide", "Open Full User Guide Tab", icon = icon("book-open"), class = "btn-outline-primary"),
        modalButton("Got it")
      ),
      tags$p(tags$b("Project Overview:"),
             " An interactive R Shiny analytics and forecasting dashboard covering everyday consumer categories: Beauty (Male & Female), Fashion (Men & Women), Electronics, Food & Beverages, Daily Grocery, and Home & Kitchen."),
      tags$ul(
        tags$li(tags$b("Category-Synced Product Search:"), " Choose any category and search specific brands/items dynamically in the sidebar."),
        tags$li(tags$b("Multi-Currency Conversion:"), " Starts in Indian Rupees (₹) and converts all metrics live to $, €, £, or ¥."),
        tags$li(tags$b("Live CSV Upload:"), " Upload any matching e-commerce CSV file in the sidebar to analyze new datasets instantly."),
        tags$li(tags$b("3-Month Predictive Forecast:"), " Estimates upcoming monthly revenue using linear regression on the Overview trend chart."),
        tags$li(tags$b("Light & Dark Mode:"), " Toggle themes anytime from the top-right Sun/Moon switch.")
      ),
      tags$hr(),
      tags$p(class = "small mb-0",
             tags$b("Developed By: "), "Manshi Sharma (BTEL25O1067) & Disha Gautam (BTEL25O1044) — ",
             "Madhav Institute of Technology & Science, Gwalior (M.P.)")
    ))
  }
  
  observeEvent(input$know_more_nav,  { show_know_more_modal() })
  observeEvent(input$open_know_more, { show_know_more_modal() })
  observeEvent(input$go_user_guide,  {
    removeModal()
    nav_select("main_nav", selected = "User Guide")
  })
  
  filtered <- reactive({
    req(input$date_range)
    df <- active_dataset()$data %>%
      filter(Order_Date >= input$date_range[1],
             Order_Date <= input$date_range[2],
             Product_Category %in% input$categories,
             Order_Status %in% input$statuses)
    if (!is.null(input$products) && length(input$products) > 0) {
      df <- df %>% filter(Product_Name %in% input$products)
    }
    df
  })
  
  kpis      <- reactive(compute_kpis(filtered()))
  monthly   <- reactive(monthly_summary(filtered()))
  products  <- reactive(product_summary(filtered()))
  cats      <- reactive(category_summary(filtered()))
  customers <- reactive(customer_summary(filtered()))
  
  observeEvent(input$reset, {
    d <- active_dataset()$data
    cats_all  <- sort(unique(d$Product_Category))
    prods_all <- sort(unique(d$Product_Name))
    sts_all   <- sort(unique(d$Order_Status))
    def_st    <- setdiff(sts_all, EXCLUDE_BY_DEFAULT)
    if (length(def_st) == 0) def_st <- sts_all
    
    updateSelectInput(session, "currency", selected = DEFAULT_CURRENCY)
    updateDateRangeInput(session, "date_range", start = min(d$Order_Date), end = max(d$Order_Date))
    updateSelectizeInput(session, "categories", choices = cats_all, selected = cats_all)
    updateSelectizeInput(session, "products", choices = prods_all, selected = character(0))
    updateCheckboxGroupInput(session, "statuses", selected = def_st)
    updateSliderInput(session, "top_n", value = min(10, n_distinct(d$Product_Name)))
    updateRadioButtons(session, "rank_by", selected = "Revenue")
  })
  
  output$filter_summary <- renderUI({
    k <- kpis()
    prod_note <- if (!is.null(input$products) && length(input$products) > 0) {
      paste0(" across ", length(input$products), " selected product(s)")
    } else ""
    tags$small(class = "text-muted",
               icon("filter"), " Showing ", tags$b(fmt_int(k$orders)), " orders from ",
               tags$b(fmt_int(k$customers)), " customers", prod_note, " (", tags$b(cur()), ")")
  })
  
  output$exec_insight_banner <- renderUI({
    df <- filtered()
    if (nrow(df) == 0) return(NULL)
    k <- kpis()
    m <- monthly()
    peak_row <- m %>% arrange(desc(Revenue)) %>% slice(1)
    peak_txt <- if (nrow(peak_row) > 0) {
      paste0(format(peak_row$Order_Month[1], "%B %Y"), " (", fmt_money(peak_row$Revenue[1], cur()), ")")
    } else "N/A"
    div(
      class = "exec-banner",
      icon("lightbulb", class = "me-1", style = "color: #D4AF37;"),
      tags$b("Automated Executive Summary: "),
      "Across ", tags$b(fmt_int(k$orders)), " valid orders, ",
      tags$b(k$top_category), " leads all categories with ",
      tags$b(fmt_pct(k$top_share)), " of total revenue (", fmt_money(k$revenue, cur()), "). ",
      "Peak monthly revenue occurred in ", tags$b(peak_txt),
      ", with a ", tags$b(fmt_pct(k$repeat_rate)), " repeat customer rate."
    )
  })
  
  output$kpi_revenue     <- renderText(fmt_money(kpis()$revenue, cur()))
  output$kpi_revenue_sub <- renderText("net of discounts")
  output$kpi_orders      <- renderText(fmt_int(kpis()$orders))
  output$kpi_orders_sub  <- renderText(paste(fmt_int(kpis()$units), "units sold"))
  output$kpi_aov         <- renderText(fmt_money(kpis()$aov, cur()))
  output$kpi_aov_sub     <- renderText("revenue per order")
  output$kpi_topcat      <- renderText(kpis()$top_category)
  output$kpi_topcat_sub  <- renderText(if (is.na(kpis()$top_share)) "" else paste0(fmt_pct(kpis()$top_share), " of revenue"))
  output$kpi_units       <- renderText(fmt_int(kpis()$units))
  output$kpi_customers   <- renderText(fmt_int(kpis()$customers))
  output$kpi_repeat      <- renderText(fmt_pct(kpis()$repeat_rate))
  
  output$plot_trend <- renderPlotly({
    need_data(filtered())
    c_sym <- cur()
    dk <- is_dark()
    m <- monthly() %>%
      mutate(tip = paste0("<b>", format(Order_Month, "%B %Y"), "</b>",
                          "<br>Revenue: ", fmt_full(Revenue, c_sym),
                          "<br>Orders: ", comma(Orders),
                          "<br>MoM growth: ", ifelse(is.na(MoM), "n/a", sprintf("%+.1f%%", MoM))))
    fc <- forecast_revenue(m, horizon = 3)
    
    p <- quiet(ggplot(m, aes(Order_Month, Revenue)) +
                 geom_area(fill = COL$blue, alpha = 0.16) +
                 geom_line(colour = COL$blue, linewidth = 1) +
                 geom_line(aes(y = MA3), colour = COL$emerald, linewidth = 0.9, linetype = "dashed", na.rm = TRUE) +
                 geom_point(aes(text = tip), colour = COL$blue, fill = if (dk) "#0E0E0E" else "white",
                            shape = 21, size = 2.8, stroke = 1.2))
    
    if (!is.null(fc)) {
      bridge <- bind_rows(
        tibble::tibble(Order_Month = tail(m$Order_Month, 1), Forecast = tail(m$Revenue, 1)),
        fc
      )
      fc <- fc %>% mutate(fc_tip = paste0("<b>", format(Order_Month, "%B %Y"), " (Forecast)</b>",
                                          "<br>Projected Revenue: ", fmt_full(Forecast, c_sym)))
      p <- p +
        geom_line(data = bridge, aes(Order_Month, Forecast),
                  colour = COL$amber, linewidth = 1, linetype = "dotted") +
        geom_point(data = fc, aes(Order_Month, Forecast, text = fc_tip),
                   colour = COL$amber, fill = COL$amber, shape = 18, size = 3.4)
    }
    
    p <- p +
      scale_x_date(date_labels = "%b %y", expand = expansion(mult = 0.03)) +
      scale_y_continuous(labels = make_axis_fmt(c_sym), expand = expansion(mult = c(0, 0.08))) +
      labs(x = NULL, y = NULL) + theme_dash(dark = dk)
    gg_to_plotly(p, dark = dk)
  })
  
  top_products_plot <- function(metric) {
    need_data(filtered())
    c_sym <- cur()
    dk <- is_dark()
    top <- products() %>%
      arrange(desc(.data[[metric]])) %>%
      slice_head(n = input$top_n) %>%
      mutate(Value = .data[[metric]],
             tip = paste0("<b>", Product_Name, "</b><br>", Product_Category,
                          "<br>Revenue: ", fmt_full(Revenue, c_sym),
                          "<br>Units sold: ", comma(Units),
                          "<br>Orders: ", comma(Orders)),
             Product_Name = reorder(Product_Name, Value))
    grad <- if (metric == "Revenue") c(COL$sky, "#8F7122") else c(COL$mint, "#047857")
    p <- quiet(ggplot(top, aes(Product_Name, Value, fill = Value, text = tip)) +
                 geom_col(width = 0.72) +
                 coord_flip() +
                 scale_fill_gradient(low = grad[1], high = grad[2]) +
                 scale_y_continuous(labels = if (metric == "Revenue") make_axis_fmt(c_sym) else comma,
                                    expand = expansion(mult = c(0, 0.06))) +
                 labs(x = NULL, y = NULL) + theme_dash(dark = dk) +
                 theme(panel.grid.major.y = element_blank()))
    gg_to_plotly(p, dark = dk)
  }
  metric_label <- function(m) if (m == "Revenue") "revenue" else "units sold"
  output$title_top_products <- renderText(paste0("Top ", input$top_n, " best-selling products by ", metric_label(input$rank_by)))
  output$title_rank_rev     <- renderText(paste0("Top ", input$top_n, " products by total revenue"))
  output$title_rank_units   <- renderText(paste0("Top ", input$top_n, " products by quantity sold"))
  output$plot_top_products  <- renderPlotly(top_products_plot(input$rank_by))
  output$plot_rank_rev      <- renderPlotly(top_products_plot("Revenue"))
  output$plot_rank_units    <- renderPlotly(top_products_plot("Units"))
  
  output$plot_donut <- renderPlotly({
    need_data(filtered())
    c_sym <- cur()
    rate  <- get_rate(c_sym)
    dk    <- is_dark()
    cs    <- cats() %>% mutate(Conv_Rev = Revenue * rate)
    cat_cols <- make_cat_colors(sort(unique(active_dataset()$data$Product_Category)))
    
    plot_ly(cs, labels = ~Product_Category, values = ~Conv_Rev, type = "pie",
            hole = 0.62, sort = FALSE, direction = "clockwise",
            marker = list(colors = unname(cat_cols[cs$Product_Category]),
                          line = list(color = if (dk) "#161616" else "#FFFFFF", width = 2)),
            textinfo = "percent", textposition = "inside", insidetextorientation = "horizontal",
            customdata = ~Orders,
            hovertemplate = paste0("<b>%{label}</b><br>Revenue: ", c_sym,
                                   "%{value:,.0f}<br>Share: %{percent}",
                                   "<br>Orders: %{customdata:,}<extra></extra>")) %>%
      layout(showlegend = TRUE,
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.05),
             margin = list(t = 10, b = 40, l = 10, r = 10),
             annotations = list(list(text = paste0("<b>", fmt_money(sum(cs$Revenue), c_sym), "</b><br>total revenue"),
                                     x = 0.5, y = 0.5, showarrow = FALSE,
                                     font = list(size = 15, color = if (dk) "#F3E5AB" else COL$navy)))) %>%
      style_plotly(dark = dk)
  })
  
  output$plot_customers <- renderPlotly({
    need_data(filtered())
    c_sym <- cur()
    dk <- is_dark()
    cu <- customers() %>%
      mutate(tip = paste0("<b>", Customer_ID, "</b><br>", Segment,
                          "<br>Orders: ", Orders, "<br>Total spend: ", fmt_full(Total_Spend, c_sym),
                          "<br>Units: ", comma(Units)))
    p <- quiet(ggplot(cu, aes(Orders, Total_Spend, colour = Segment, text = tip)) +
                 geom_point(position = position_jitter(width = 0.18, height = 0, seed = 42),
                            size = 2, alpha = 0.65) +
                 scale_colour_manual(values = SEG_COLORS, name = NULL) +
                 scale_x_continuous(breaks = seq_len(max(cu$Orders))) +
                 scale_y_continuous(labels = make_axis_fmt(c_sym), expand = expansion(mult = c(0.02, 0.06))) +
                 labs(x = "Number of orders per customer", y = paste0("Total spend (", c_sym, ")")) + theme_dash(dark = dk))
    gg_to_plotly(p, dark = dk) %>%
      layout(showlegend = TRUE,
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.22, title = list(text = "")))
  })
  
  output$plot_mom <- renderPlotly({
    need_data(filtered())
    c_sym <- cur()
    dk <- is_dark()
    m <- monthly() %>% filter(!is.na(MoM))
    validate(need(nrow(m) > 0, "Month-over-month growth needs at least two months of data."))
    m <- m %>% mutate(tip = paste0("<b>", format(Order_Month, "%B %Y"), "</b><br>MoM growth: ",
                                   sprintf("%+.1f%%", MoM), "<br>Revenue: ", fmt_full(Revenue, c_sym)))
    p <- quiet(ggplot(m, aes(Order_Month, MoM, fill = MoM >= 0, text = tip)) +
                 geom_col(width = 22) +
                 geom_hline(yintercept = 0, colour = COL$muted, linewidth = 0.4) +
                 scale_fill_manual(values = c(`TRUE` = COL$emerald, `FALSE` = COL$red)) +
                 scale_x_date(date_labels = "%b %y") +
                 scale_y_continuous(labels = function(x) paste0(x, "%")) +
                 labs(x = NULL, y = NULL) + theme_dash(dark = dk))
    gg_to_plotly(p, dark = dk)
  })
  
  output$plot_cat_orders <- renderPlotly({
    need_data(filtered())
    c_sym <- cur()
    dk <- is_dark()
    cat_cols <- make_cat_colors(sort(unique(active_dataset()$data$Product_Category)))
    cs <- cats() %>%
      mutate(tip = paste0("<b>", Product_Category, "</b><br>Orders: ", comma(Orders),
                          "<br>Units: ", comma(Units), "<br>AOV: ", fmt_full(AOV, c_sym)),
             Product_Category = reorder(Product_Category, Orders))
    p <- quiet(ggplot(cs, aes(Product_Category, Orders, fill = Product_Category, text = tip)) +
                 geom_col(width = 0.7) + coord_flip() +
                 scale_fill_manual(values = cat_cols) +
                 scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.06))) +
                 labs(x = NULL, y = NULL) + theme_dash(dark = dk) + theme(panel.grid.major.y = element_blank()))
    gg_to_plotly(p, dark = dk)
  })
  
  dt_opts <- list(dom = "t", paging = FALSE, ordering = TRUE, autoWidth = FALSE)
  
  output$tbl_categories <- renderDT({
    need_data(filtered())
    rate <- get_rate(cur())
    cats() %>%
      transmute(Category = Product_Category,
                Revenue = Revenue * rate,
                `Share` = Share,
                Orders, Units,
                AOV = AOV * rate) %>%
      datatable(rownames = FALSE, options = dt_opts, class = "compact hover", fillContainer = FALSE) %>%
      formatCurrency(c("Revenue", "AOV"), currency = cur(), digits = 0) %>%
      formatPercentage("Share", 1) %>%
      formatRound(c("Orders", "Units"), 0)
  })
  
  output$tbl_segments <- renderDT({
    need_data(filtered())
    rate <- get_rate(cur())
    customers() %>%
      group_by(Segment, .drop = FALSE) %>%
      summarise(Customers = n(), Orders = sum(Orders), Revenue = sum(Total_Spend) * rate,
                `Avg spend` = ifelse(n() > 0, mean(Total_Spend) * rate, 0), .groups = "drop") %>%
      mutate(Share = Revenue / sum(Revenue)) %>%
      datatable(rownames = FALSE, options = dt_opts, class = "compact hover", fillContainer = FALSE) %>%
      formatCurrency(c("Revenue", "Avg spend"), currency = cur(), digits = 0) %>%
      formatPercentage("Share", 1) %>%
      formatRound(c("Customers", "Orders"), 0)
  })
  
  explorer_data <- reactive({
    rate <- get_rate(cur())
    front <- c("Order_ID", "Order_Date", "Customer_ID", "Product_Category",
               "Product_Name", "Quantity", "Price", "Discount", "Revenue", "Order_Status")
    filtered() %>%
      mutate(Price = round(Price * rate, 2), Revenue = round(Revenue * rate, 2)) %>%
      select(any_of(front), everything(), -any_of(c("Order_Month", "Order_Year", "Revenue_Reported")))
  })
  
  output$tbl_data <- renderDT({
    need_data(filtered())
    d <- explorer_data()
    datatable(d, rownames = FALSE, filter = "top", class = "compact stripe hover", fillContainer = FALSE,
              options = list(pageLength = 10, lengthMenu = c(10, 25, 50, 100), scrollX = TRUE)) %>%
      formatCurrency(intersect(c("Price", "Revenue"), names(d)), currency = cur(), digits = 2)
  })
  
  output$download_csv <- downloadHandler(
    filename = function() paste0("filtered_sales_report_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content  = function(file) write.csv(explorer_data(), file, row.names = FALSE)
  )
  
  output$tbl_dq <- renderTable(active_dataset()$log, striped = TRUE, hover = TRUE, width = "100%",
                               format.args = list(big.mark = ","))
}

shinyApp(ui, server)
