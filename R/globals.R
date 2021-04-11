#' This script  contains global values and definitions to be used inside the app
#' 
#' 



# Variable groups ---------------------------------------------------------

vars_percent <- c("store_share", "store_share_new", "chain_share", "pct_within",
                  "RFM_555", "RFM_555_chain", "penetration","pct_promo_sales"
)

vars_round_0 <- c("dist_stores",
                  "qty_loss_adj", "qty_gain_adj",
                  "quantity_adj","quantity"
                  )
  
#   c("sales_loss", "sales_gain", 
#                   "exp_demand", "exp_demand_adj"
# )
                  
#                   "store_quantity", "chain_quantity", "quantity_new"
#                   , "quantity_new_adj", "store_quantity_adj"
# )

vars_round_2 <- c("Wt1","price_wtd" ,"price_uom", "ratio")

vars_round_3 <- c("Qty_mnth_StrCent")

vars_curr_rnd3 <- c("Sales_mnth_StrCent") # Currency and round to 3

vars_currency <- c("sales", "sales_adjusted", "chain_sales", "chain_sales_adj",
                   "sales_loss_adj", "sales_gain_adj", 
                   "exp_demand", "exp_demand_adj",
                   "store_sales", "store_sales_adj"
                   ) # Currency

# These columns are updated on users' click
# the price_wtd needs to be here. If not the code breaks. can't undersstand why
# price_wtd to subset in the updting the DT
# TODO FIND out why!!
vars_update <- c("sales_loss_adj", "sales_gain_adj", "Action", 
                 "exp_demand",  
                 "store_share_new", "pct_within", "price_wtd"
                 ,"sales"
                 , "sales_adjusted", "exp_demand_adj",
                 "qty_loss_adj", "qty_gain_adj",
                 # removed temporarily
                 "quantity_adj","quantity"
                 # it is updated but will not show - see adjusted_quantities
                 #, "store_share_new_adj" 
)


# These columns stay on the table despite the user's selection
vars_stay <- c("Productid", "Action", "sales")
#"Category", 


# Definitions -------------------------------------------------------------

# Valuebox colours
col_box_before <- "aqua"
col_box_after  <- "orange"


# Refactoring the ValueBoxes ----
VBs_names_bfr  <- c("sales", "qty", "products")#, "prodStores")
VBs_names_aftr <- c("sales_adj", "qty_adj", "products")#, "prodStores")

before_VBs <- paste0(VBs_names_bfr, "_beforeVB")
after_VBs  <- paste0(VBs_names_aftr, "_afterVB")

width_VB  <- round(12/length(before_VBs))

VBs_before <- 
  
  tagList(
    
    purrr::map(before_VBs, ~ shinydashboard::valueBoxOutput(., width = width_VB))
  )

VBs_after <- 
  
  tagList(
    
    purrr::map(after_VBs, ~ shinydashboard::valueBoxOutput(., width = width_VB))
  )

# Timeout -----------------------------------------------------------------


timeoutSeconds <- 6000

inactivity <- sprintf("function idleTimer() {
var t = setTimeout(logout, %s);
window.onmousemove = resetTimer; // catches mouse movements
window.onmousedown = resetTimer; // catches mouse movements
window.onclick = resetTimer;     // catches mouse clicks
window.onscroll = resetTimer;    // catches scrolling
window.onkeypress = resetTimer;  //catches keyboard actions

function logout() {
Shiny.setInputValue('timeOut', '%ss')
}

function resetTimer() {
clearTimeout(t);
t = setTimeout(logout, %s);  // time is in milliseconds (1000 is 1 second)
}
}
idleTimer();", timeoutSeconds*1000, timeoutSeconds, timeoutSeconds*1000)