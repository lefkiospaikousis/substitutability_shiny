
## Column specifications #####

# Sotos added this call (02/07/2020). If fixed the problem. Not sure why
# The app loads the tidyverse before readng any files
# library(readr)
# I think using source(..., local = TRUE) in the app.R, is the correct approach
# SubRatio #
# All characters.
library(readr)
col_specs_subRatio <- 
  readr::cols(
    Category       = col_character(),
    Target         = col_character(),
    TargetProdName = col_character(),
    Cross          = col_character(),
    CrossProdName  = col_character(),
    SubRatio       = col_double(),
    Categ_col      = col_character()
  )


# Product facts #
# storecode, productid, category and categ_col must be `character'`

col_specs_facts <- 
  readr::cols(
    storecode       = col_character(),
    cat_baskets     = col_double(),
    Productid       = col_character(),
    Centimeters     = col_double(),
    RFM_555         = col_double(),
    Facings         = col_double(),
    total_sales     = col_double(),
    total_quantity  = col_double(),
    customers       = col_double(),
    total_baskets   = col_double(),
    days_index      = col_double(),
    weeks_sold      = col_double(),
    days_sold       = col_double(),
    
    first_date      = col_date(format = ""), # %d/%m/%Y
    last_date       = col_date(format = ""), #%d/%m/%Y
#    first_date      = col_character(), #col_date(format = ""), # %d/%m/%Y
 #   last_date       = col_character(), #col_date(format = ""), #%d/%m/%Y
    Wt1             = col_double(),
    promo_sales     = col_double(),
    price_wtd       = col_double(),
    price_seg       = col_factor(levels = as.character(c(1:5))),
    pct_days        = col_double(),
    price_uom       = col_double(),
    pct_promo_sales = col_double(),
    penetration     = col_double(),
    cat_share       = col_double(),
    cat_rank        = col_double(),
    ProductName     = col_character(),
    brand           = col_character(),
    dist_stores     = col_double(),
    store_numDist   = col_double(),
    cat_sales       = col_double(),
    store_wtdDist   = col_double(),
    imp_sales       = col_double(),
    imp_baskets     = col_double(),
    imp_customers   = col_double(),
    pct_imp_sales   = col_double(),
    Store_col       = col_character(),
    Category        = col_character(),
    Categ_col       = col_character()
  )


# Segments #

col_specs_segments <- 
  readr::cols(
    Productid           = col_character(),
    Height              = col_double(),
    Width               = col_double(),
    Depth               = col_double(),
    #Facings             = col_double(),
    Bronze_Family       = col_double(),
    Diamond_Family      = col_double(),
    Other_Family        = col_double(),
    Platinum_Family     = col_double(),
    Bronze_Promo        = col_double(),
    Diamond_Promo       = col_double(),
    Gold_Promo          = col_double(),
    Other_Promo         = col_double(),
    Platinum_Promo      = col_double(),
    Silver_Promo        = col_double(),
    Bronze_PL           = col_double(),
    Diamond_PL          = col_double(),
    Gold_PL             = col_double(),
    Other_PL            = col_double(),
    Platinum_PL         = col_double(),
    Silver_PL           = col_double(),
    Bronze_Healthy      = col_double(),
    Diamond_Healthy     = col_double(),
    Gold_Healthy        = col_double(),
    Other_Healthy       = col_double(),
    Platinum_Healthy    = col_double(),
    Silver_Healthy      = col_double(),
    Bronze_ReadyToEat   = col_double(),
    Diamond_ReadyToEat  = col_double(),
    Gold_ReadyToEat     = col_double(),
    Other_ReadyToEat    = col_double(),
    Platinum_ReadyToEat = col_double(),
    Bronze_Fresh        = col_double(),
    Diamond_Fresh       = col_double(),
    Gold_Fresh          = col_double(),
    Other_Fresh         = col_double(),
    Platinum_Fresh      = col_double(),
    Silver_Fresh        = col_double(),
    PriceSensitive      = col_double(),
    MiddleCostProducts  = col_double(),
    HighCostProducts    = col_double(),
    Other_Price_Segment = col_double(),
    Bronze              = col_double(),
    Silver              = col_double(),
    Gold                = col_double(),
    Platinum            = col_double(),
    Diamond             = col_double(),
    Other_Segment       = col_double(),
    #RFM_555             = col_double(),
    Other_RFM           = col_double(),
    Sales               = col_double(),
    Categ_col           = col_character(),
    Category            = col_character()
  )

col_specs_categ_dim <- 
  readr::cols(
    Category = col_character(),
    Categ_Name = col_character(),
    Categ_col = col_character()
  )

col_specs_store_dim <- 
  readr::cols(
    storecode = col_character(),
    StoreName = col_character(),
    Store_col = col_character()
  )

col_specs_prods_inChain <- 
  readr::cols(
    Level = col_double(),
    Level_Code = col_character(),
    Barcode = col_character(),
    Group = col_character()
  )

col_specs_planoMap <- 
  readr::cols(
    Level = col_double(),
    Level_Code = col_character(), # Category
    PLN.name = col_character(),
    Pln_size = col_double(),
    Suggested_pln = col_character(),
    Suggested_pln_size = col_double()
  )

col_specs_planograms <- 
  readr::cols(
    Level = col_double(),
    Level_Code = col_character(), # Category
    Level_Name = col_character(),
    Suggested_pln = col_character(),
    size = col_double(),
    Barcode = col_character(), # Productid
    ProductName = col_character()
  )


col_specs_monthly_ratios <- 
  readr::cols(
    Barcode = col_character(),
    ratio = col_double(),
    Group = col_character(),
    Level = col_double(),
    Level_Code = col_character()
  )

col_specs_status_9 <- 
  readr::cols(
    Level_Code = col_character(),
    Level_Name = col_character(),
    Barcode = col_character(),
    ProductName = col_character(),
    Level = col_double(),
    STATUS = col_character(),
    RFM_POSITION = col_double()
  )

col_specs_distinct_stores <- 
  readr::cols(
    Barcode = col_character(),
    suggested_distinct_stores_primary = col_double(),
    distinct_stores_primary = col_double(),
    Category = col_character()
  )