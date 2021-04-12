#' Calculation of the adjusted quantities
#' 
#' This function calculates the adjusted quantities after the select/deselect
#' of the user on the `analysis_table`
get_adjusted_quantities <- function(
  chain_products, assortment, subRatio, chain_facts
)
  {
  
  
  temp <-   
    subRatio %>%
    complete(Target = chain_products, 
             Cross  = chain_products, 
             fill = list(SubRatio =0)
    ) %>% 
    
    ## add the new <- Action and sales (if was in assortment)
    # for Target
    left_join(
      select(assortment,
             Productid,
             target_status       = assort_status,
             # target_quantity     = quantity,
             # target_quantity_adj = quantity_adj,
             target_sales        = sales,
             target_sales_adj     = sales_adj,
             is_target_new       = new_product,
             exp_demand,
             exp_demand_adj
      )
      , by = c("Target" = "Productid")
    ) %>%
    # for cross
    left_join(
      select(assortment,
             Productid,
             cross_status       = assort_status,
             # cross_quantity     = quantity,
             # cross_quantity_adj = quantity_adj
             cross_sales        = sales,
             cross_sales_adj    = sales_adj,
      )
      , by = c("Cross" = "Productid")
    ) %>%
    mutate(
      cross_gain = if_else(target_status == "Out", target_sales * SubRatio, 0),
      cross_gain_adj = if_else(target_status == "Out", target_sales_adj * SubRatio, 0),
      # cross products loses only if the target is NEW and enterss (In) the assortment
      cross_loss = if_else(
        is_target_new & target_status == "In",exp_demand * SubRatio, 0),
      cross_loss_adj = if_else(
        is_target_new & target_status == "In",exp_demand_adj * SubRatio, 0)
    )
  
  # allocation of sales within
  pct_within <- 
    temp %>% 
    group_by(Target) %>% 
    summarise(pct_within = sum(SubRatio[cross_status == "In"]))
  
  adjusted <- 
    temp %>% 
    # AGGREGATE NOW
    group_by(Cross) %>%
    summarise(
      # qty_loss = sum(cross_loss),
      # qty_loss_adj  = sum(cross_loss_adj),
      # qty_gain = sum(cross_gain),
      # qty_gain_adj = sum(cross_gain_adj),
      
      sales_loss = sum(cross_loss),
      sales_loss_adj  = sum(cross_loss_adj),
      sales_gain = sum(cross_gain),
      sales_gain_adj = sum(cross_gain_adj)
      
    ) %>%
    left_join(
      select(assortment,
             Cross  = Productid,
             Action = assort_status,
             exp_demand,
             exp_demand_adj
      )
      , by = "Cross"
    ) %>%
    # bring the alloction within
    left_join(
      pct_within
      , by = c("Cross" = "Target")
    ) %>% 
    # mutate(
    #   quantity_new = if_else(Action == "In",
    #                          exp_demand - qty_loss + qty_gain, 0),
    #   quantity_new_adj = if_else(Action == "In",
    #                              exp_demand_adj - qty_loss_adj + qty_gain_adj, 0),
    # ) %>% 
    mutate(
      sales_new = if_else(Action == "In",
                          exp_demand - sales_loss + sales_gain, 0),
      sales_new_adj = if_else(Action == "In",
                              exp_demand_adj - sales_loss_adj + sales_gain_adj, 0),
    ) %>% 
    # mutate(
    #   quantity_new = sales_new / price_wtd,
    #   quantity_new_adj = sales_new_adj / price_wtd
    # ) %>% 
    left_join(
      select(chain_facts,
             Productid,
             price_wtd
      ),
      by = c("Cross" = "Productid")
    ) %>%
    # # bring the ratio to calculate the sales_adjusted
    # left_join(
    #   select(monthly_ratios_filtered(), Productid, ratio)
    #   , by = c("Cross" = "Productid")
    # ) %>% 
    mutate(
      qty_loss_adj = sales_loss_adj/ price_wtd,
      qty_gain_adj = sales_gain_adj/ price_wtd,
      # store_share_new = quantity_new / sum(quantity_new),
      # store_share_new_adj = quantity_new_adj / sum(quantity_new_adj)
      # ,sales = quantity_new * price_wtd
      # , sales_adjusted = quantity_new_adj * price_wtd
      store_share_new = sales_new / sum(sales_new),
      store_share_new_adj = sales_new_adj / sum(sales_new_adj)
      , sales = sales_new
      , sales_adjusted = sales_new_adj
      , quantity = sales_new / price_wtd
      , quantity_adj = sales_new_adj / price_wtd
    ) %>% 
    # remove what you don;t need
    select(-sales_gain, -sales_loss, -store_share_new_adj) %>% 
    #select(-store_share_new_adj) %>% 
    {.}
  
  adjusted
}