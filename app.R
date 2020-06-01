#
# Explore the substirutuon probabilities

# Libraries ---------------------------------------------------------------

library(shiny)
library(readxl)
library(DT)
library(shinydashboard)
#library(scales)
library(tidyverse)


# Read files --------------------------------------------------------------

subRatio       <- read_csv("SubRatio.csv")
product_facts  <- read_csv("product_facts_by_STORE_PRODUCT_BER.csv")
segments       <- read_csv("beer_facts_segments.csv")
store_clusters <- read_csv("store_cluster.csv")

# not used yet
source("column_names.R")

subRatio <- 
subRatio %>% 
  mutate_at(vars(Target, Cross), as.character)

product_facts <- 
product_facts %>% 
  mutate(Productid = as.character(Productid),
         price_seg = factor(price_seg)
         )

segments <- 
segments %>% 
  mutate(Productid = as.character(Productid),
         price_seg = factor(price_seg)
         )


# product_facts <-
#   product_facts %>%
#   mutate(Productid = str_remove(Productid, "BER"))
#   #mutate(Productid = as.numeric(Productid))


product_sub_table <-
  subRatio %>%
  group_by(Target) %>%
  # create the ranking
  mutate(rank = rank(-SubRatio)) %>%
  top_n(2, wt = SubRatio) %>%
  mutate(rank = if_else(rank == 1, "Primary_Sub", "Secondary_Sub")) %>%
  select(-SubRatio) %>%
  spread(rank, Cross)


chain_ranks <-
  segments %>%
  select(Productid, cat_rank)

n_products <- nrow(segments)

full_products <- distinct(product_facts, Productid)

chain_products <- unique(product_facts$Productid)

# These columns are updated on users' click
# the price_wtd needs to be here. If not the code breaks. cn;t find 
# price_wtd to subset in the updting the DT
# TODO FIND out why!!
vars_update <- c("qty_loss", "qty_gain", "status", 
                 "exp_demand", "quantity_new", 
                 "store_share_new", "pct_within", "price_wtd"
                 ,"sales"
)


# Functions ---------------------------------------------------------------

euro <- scales::dollar_format(
  prefix = "\u20ac", # the euro symbol
  suffix = "",
  big.mark = ",",
  decimal.mark = "."
)



# Definitions -------------------------------------------------------------

# Valuebox colours
col_box_before <- "aqua"
col_box_after  <- "orange"



# UI ----------------------------------------------------------------------

header <- dashboardHeader(title = "RZ Sub", titleWidth = 200)

sidebar <- dashboardSidebar(
  
  width = 200,
  sidebarMenu(
    
    selectInput("store_id", label = "Select a store",
                choices = unique(product_facts$storecode)
    ),
    menuItem("In & Out", tabName = "inout", icon = icon("exchange")),
    menuItem("Sub Ratios", tabName = "subratios", icon = icon("percent")),
    menuItem("Analytics", tabName = "analytics", icon = icon("chart-line"))
    

  )
  
)

body <- dashboardBody(
  
  tabItems(
    
    tabItem("inout"
            
            ,fluidRow(
              column(5
                     , valueBoxOutput("sales_beforeVB")
                     , valueBoxOutput("qty_beforeVB")
                     , valueBoxOutput("products_beforeVB")
                     )
              
            ),
            
            fluidRow(
              column(5
                     , valueBoxOutput("sales_afterVB")
                     , valueBoxOutput("qty_afterVB")
                     , valueBoxOutput("products_afterVB")
                     )
            )
            #, textOutput("n_assortment")
            #, textOutput("final_quantity")
            #, textOutput("sales_before")
            #, textOutput("sales_after")
            , h4("Totals")
            , tableOutput("table_totals")
            #, actionButton("go", "Update estimates", icon = icon("table"), class = "btn-warning")
            , p(" ")
            , downloadButton("excel", "Excel")
            , downloadButton("excel2", "Excel")
            , h4("Table of quantitites")
            # , verbatimTextOutput("products_in")
            #, uiOutput("vars_show")
            , div(style = 'overflow-x: scroll', dataTableOutput("analysis_table"))
           # , DT::dataTableOutput("analysis_table")
            #, DT::DTOutput("assortment")
            #DT::dataTableOutput("segments")
            #, DT::DTOutput("adjusted_quantities")
            
            ),
    tabItem("subratios"
            , DTOutput("subratios")
            
            ),
    tabItem("analytics"
            
            ,box(title = "Assortment by Price Segment",
                 tableOutput("price_seg")
                 , width = 5
            )
            
    )
  )
  
  
)

ui <- dashboardPage(header, sidebar, body, title = "RZ SUB")

# Server ------------------------------------------------------------------

server <- function(input, output) {
  
  sales_before        <- reactive({
    # 
    # store_product_facts() %>% 
    #   filter(storecode == input$store_id) %>% 
    #   summarise(
    #     sales = sum(total_sales)
    #   ) %>% pull(sales)
    
    analysis_table() %>% 
      summarise(
        sales = sum(sales, na.rm = TRUE)
      ) %>% pull(sales)
    
    
  })
  sales_after         <- reactive({
    
    input$store_id
    adjusted_quantities() %>% 
      summarise(
        sales = sum(sales)
      ) %>% pull(sales)
  })
  
  qty_before          <- reactive({
     sum(store_product_facts()$total_quantity)
  })
  qty_after           <- reactive({
    sum(adjusted_quantities()$quantity_new) %>% round()
  })
  
  out_of_assortment   <- reactive({
    
    req(store_product_facts())
    
    anti_join(
      full_products, store_product_facts()
      , by = "Productid"
    ) %>%
      pull(Productid)
    
  })
  
  store_ranks         <- reactive({
    product_facts %>%
      filter(storecode == input$store_id) %>%
      select(Productid, cat_rank)
  })
  
  store_product_facts <- reactive({
    product_facts %>%
      filter(storecode == input$store_id)
  })
  
  store_assortment    <- reactive(store_product_facts()$Productid)
  
  initial_row_index   <- reactive({
    
    # invalidate when store changes
    input$store_id
    
    
    req(store_assortment())
    full_products %>%
      rowid_to_column("id") %>%
      filter(Productid %in% store_assortment()) %>% pull(id)
  })
  
  chain_info          <- reactive({
    
    product_facts %>%
      group_by(Productid) %>%
      summarise(chain_quantity = sum(total_quantity))
  })
  
  selected_rows       <- reactive({
    
    req(analysis_table())
    
    input$analysis_table_rows_selected
    
  })
  
  assortment          <- reactive({
    
    req(analysis_table())
    
    # add a dependency to the store_id
    # esential to intialise the table
    # otherwise chaos
    input$store_id
    
    analysis_table() %>%
      rowid_to_column() %>%
      transmute(
        Productid,
        assort_status = if_else(rowid %in% selected_rows(), "In", "Out"),
        quantity      = store_quantity,
        new_product   = if_else(Productid %in% out_of_assortment(), TRUE, FALSE),
        exp_demand
      )
    
  })
  
  analysis_table      <- reactive({
    
    #n_store_products <- nrow(store_product_facts())
    
    # initial pct_within
    pct_within        <- 
      subRatio %>% 
      mutate(cross_status = if_else(Cross %in% store_assortment(), "In", "Out")) %>% 
      group_by(Target) %>% 
      summarise(pct_within = sum(SubRatio))
    
    
    initial_table     <- 
      full_products %>%
      left_join(
        select(store_product_facts(),
               Productid,
               price_seg,
              # price_wtd,
               price_uom,
               penetration,
               first_date,
               last_date,
               pct_promo_sales,
               store_quantity = total_quantity
        )
        , by = "Productid"
      ) %>%
      # from the Segments
      left_join(
        select(segments,
               Productid,
               price_wtd,
               ProductName,
               Wt1,
               Facings,
               RFM_555
        )
        , by = "Productid"
      ) %>% 
      # Primary and Secondary Products
      left_join(
        product_sub_table
        , by = c("Productid" = "Target")
      ) %>% 
      replace_na(
        list(
          store_quantity = 0)
      ) %>%
      left_join(
        chain_info()
        , by = "Productid"
      ) %>%
      # bring the intial `pct_within`. This will be updated
      left_join(
        pct_within
        , by = c("Productid" = "Target")
      ) %>% 
      mutate(
        # initialise status- this will be updated
        status = if_else(Productid %in% store_assortment(), "In", "Out")
      ) %>%
      mutate(
        # info for the user
        status_crnt = if_else(Productid %in% store_assortment(), "Yes", "No")
      ) %>%
      mutate(
        store_share = store_quantity / sum(store_quantity, na.rm = TRUE),
        chain_share = chain_quantity / sum(chain_quantity)
      ) %>%
      mutate(exp_demand = if_else(status_crnt == "No",
                                  sum(store_quantity) / (1 - sum(chain_share[status_crnt == "No"]))*chain_share,
                                  store_quantity
      )) %>%
      # add the columns that will be updted
      mutate(
        qty_loss = 0,
        qty_gain = 0,
        quantity_new = store_quantity,
        store_share_new = store_share,
        sales = quantity_new * price_wtd
        
      )
    
    initial_table
    #
    #     store_product_facts() %>%
    #       select(
    #         Productid, ProductName
    #         #, cat_rank # this is the in-store cat rank. We need the chain rank?
    #         , total_sales, total_quantity,
    #         Wt1, brand
    #       ) %>%
    #       # bring the primary_sec
    #       left_join(
    #         product_sub_table, by = c("Productid" = "Target")
    #       ) %>%
    #       left_join(
    #         rename(chain_ranks, SKU_chain_rank = cat_rank), by =  "Productid"
    #       ) %>%
    #       left_join(
    #         rename(chain_ranks, Rank1 = cat_rank), by = c("Primary_Sub" = "Productid")
    #       ) %>%
    #       left_join(
    #         rename(chain_ranks, Rank2 = cat_rank), by = c("Secondary_Sub" = "Productid")
    #       )%>%
    #       # add the rows to be updted later
    #
    #       mutate(
    #         extra_sales = 0,
    #         status = "In",
    #         adj_sales = total_sales,
    #         pct_change = 0
    #       )
    
  })
  
  price_seg           <- reactive({
    
    # assortment() %>% 
    #   left_join(
    #     select(segments, Productid, price_seg)
    #     , by = "Productid"
    #   ) %>% 
    #   #filter(assort_status == "In") %>% 
    #   count(assort_status, price_seg) %>% 
    #   na.omit() %>% 
    #   mutate(pct = n/sum(n)) %>% 
    #   select(-n) %>% 
    #   spread(assort_status, pct)
    
    assortment() %>% 
      left_join(
        select(segments, Productid, price_seg)
        , by = "Productid"
      ) %>% 
    janitor::tabyl(price_seg, assort_status) %>% 
      janitor::adorn_totals("col") %>% 
      janitor::adorn_percentages() %>% 
      janitor::adorn_pct_formatting() %>% 
      janitor::adorn_ns() 
  })
  
  # Get the order of columns
  column_order        <- reactive({
    
    req(analysis_table())
    
    #print(names(analysis_table()))
    names(analysis_table())
    
    
  })
  
  adjusted_quantities <- reactive({
    
    input$store_id
    
    temp              <-   
      subRatio %>%
      # mutate(
      #   Target = factor(Target, levels = chain_products),
      #   Cross  = factor(Cross, levels = chain_products)
      # ) %>% 
      complete(Target = chain_products, 
               Cross  = chain_products, 
               fill = list(SubRatio =0)
      ) %>% 
      
      ## add the new assortment status and sales (if was in assortment)
      # for Target
      left_join(
        select(assortment(),
               Productid,
               target_status   = assort_status,
               target_quantity = quantity,
               is_target_new   = new_product,
               exp_demand
        )
        , by = c("Target" = "Productid")
      ) %>%
      # for cross
      left_join(
        select(assortment(),
               Productid,
               cross_status   = assort_status,
               cross_quantity = quantity
        )
        , by = c("Cross" = "Productid")
      ) %>%
      mutate(
        cross_gain = if_else(
          target_status == "Out",
          target_quantity * SubRatio,
          0
        ),
        # cross products lose only if the target is NEW and ENTER (In) the assortment
        cross_loss = if_else(
          is_target_new & target_status == "In",
          exp_demand * SubRatio,
          0
        )
      )
    
    # allocation of sales within
    pct_within        <- 
      temp %>% 
      group_by(Target) %>% 
      summarise(pct_within = sum(SubRatio[cross_status == "In"]))
    
    adjusted          <- 
      temp %>% 
      # AGGREGATE NOW
      group_by(Cross) %>%
      summarise(
        qty_loss = sum(cross_loss),
        qty_gain = sum(cross_gain)
      ) %>%
      left_join(
        select(assortment(),
               Cross  = Productid,
               status = assort_status,
               exp_demand
        )
        , by = "Cross"
      ) %>%
      # bring the alloction within
      left_join(
        pct_within
        , by = c("Cross" = "Target")
      ) %>% 
      mutate(
        quantity_new = if_else(
          status == "In",
          exp_demand - qty_loss + qty_gain,
          0
        )
      ) %>%
      # Bring the price
      # left_join(
      #   select(store_product_facts(),
      #          Productid,
      #          price_wtd
      #          )
      #   ,  by = c("Cross" = "Productid")
      # ) %>% 
      left_join(
        select(segments,
               Productid,
               price_wtd
        ),
        by = c("Cross" = "Productid")
      ) %>%
      mutate(
        store_share_new = quantity_new / sum(quantity_new)
        ,sales = quantity_new * price_wtd
      )
    #print(names(adjusted))
    adjusted
    
  })
  
  table_totals        <- reactive({
    
    adjusted_quantities() %>% 
      summarise_at(vars(exp_demand, qty_loss, qty_gain, quantity_new, sales),sum)
    
  })
  
  # Outputs -----------------------------------------------------------------
  
  
  output$products_in         <- renderPrint(selected_rows())
  
  output$final_quantity      <- renderText({
    
    req(adjusted_quantities())
    
    q = 
      adjusted_quantities()%>%
      summarise(quantity_new = sum(quantity_new)) %>% 
      pull(quantity_new)
    
    paste0("Estimated pieces sold: ", round(q,1))
    
  })
  
  output$adjusted_quantities <- renderDT(adjusted_quantities())
  
  output$assortment          <- renderDT(assortment())
  
  output$analysis_table      <- renderDT({
    
    analysis_table() %>% 
      DT::datatable(
        caption = "The analysis table"
        , style = "bootstrap"
        #, colnames = column_names
        # extensions = "Buttons"
        ,options = list(
          # dom = "Bfrtip",
          # pageLength= 300,
          # buttons = c("excel")
          # columnDefs = list(list(
          #   targets = 2,
          #   render = JS(
          #     "function(data, type, row, meta) {",
          #     "return type === 'display' && data.length > 10 ?",
          #     "'<span title=\"' + data + '\">' + data.substr(0, 10) + '...</span>' : data;",
          #     "}")
          #   )
          # )
          
        )
        , filter = "top"
        #, selection =  list(selected = seq_len(nrow(store_product_facts())))
        , selection = list(selected = initial_row_index())
        
      ) %>%
      formatPercentage(
        columns = c("store_share", "store_share_new", "chain_share", "pct_within",
                    "RFM_555", "penetration","pct_promo_sales")
        , digits = 2
      ) %>%
      formatRound(
        c("qty_loss", "qty_gain", "quantity_new", "exp_demand", "Wt1"
          , "price_wtd" ,"price_uom"
        )
        , digits = 2
      ) %>% 
      formatCurrency(
        c("sales")
        , currency = "\u20ac"
      )
    
  })
  
  output$n_assortment        <- renderText({
    
    paste0("Store currently carries ", length(store_assortment()), " products out of ", n_products)
    
  })
  
  output$segments            <- renderDT({segments})
  
  output$subratios           <- renderDT({
    
    subRatio %>% 
      mutate_at(vars(Target, Cross), ~ as.character(.)) %>% 
      datatable( filter = "top")
    
  })
  
  output$table_totals        <- renderTable(table_totals())
  
  output$price_seg           <- renderTable(price_seg())
  
  output$vars_show           <- renderUI({
    
    list(
      h3("Select columns to show in table"),
      
      shinyWidgets::pickerInput(
        "pickvars_show",
        "Available columns",
        choices = names(analysis_table()),
        selected = names(analysis_table()),
        multiple = TRUE,
        options = list(`actions-box` = TRUE,
                       `live-Search`  = TRUE,
                       liveSearchStyle = "contains"
        )
      )
    )
  })
  
  analysis_table_proxy       <- DT::dataTableProxy("analysis_table")
  
  observeEvent(selected_rows(),{
    
    
    newDt <-
      analysis_table() %>%
      # drop old columns
      select(-all_of(vars_update)) %>%
      left_join(
        adjusted_quantities()
        ,by = c("Productid" = "Cross")
      ) %>%
      # re arrnge to match the intial table
      select(all_of(column_order()))
    
    replaceData(analysis_table_proxy, newDt
                , clearSelection = "none"
                , resetPaging = FALSE
    )
  }
  , label = "obs_analysisTable")
  
  
  
  # Dash BoxValues ----------------------------------------------------------
  
  output$sales_before        <- renderText({
    
    amount <- sales_before()
    
    paste0("Current salesvalue: ", euro(amount))
    
  })
  
  output$sales_after         <- renderText({
    
    amount <- sales_after()
    
    paste0("After salesvalue: ", euro(amount))
    
  })
  
  output$sales_beforeVB <- renderValueBox({
    
    valueBox(
      euro(sales_before())
      , subtitle = "Sales before"
      , icon = icon("money-bill")
      #, width = 5
      , color = col_box_before
    )
  })
  
  output$sales_afterVB <- renderValueBox({
    
    valueBox(
      euro(sales_after())
      , subtitle = "Sales after"
      , icon = icon("money-bill")
      #, width = 5
      , color = col_box_after
    )
  })
  
  
  output$qty_beforeVB <- renderValueBox({
    
    valueBox(
      qty_before()
      , subtitle = "Quantity before"
      , icon = icon("diamond")
      #, width = 5
      , color = col_box_before
    )
  })
  
  output$qty_afterVB <- renderValueBox({
    
    valueBox(
      qty_after()
      , subtitle = "Quantity after"
      , icon = icon("diamond")
      #, width = 5
      , color = col_box_after
    )
  })
  
  output$products_beforeVB <- renderValueBox({
    
    valueBox(
      length(store_assortment())
      , subtitle = "# Products before"
      , icon = icon("tally")
      #, width = 5
      , color = col_box_before
    )
  })
  output$products_afterVB <- renderValueBox({
    
    n_products <- assortment() %>% filter(assort_status == "In") %>% nrow()
    
    valueBox(
      n_products
      , subtitle = "# Products after"
      , icon = icon("tally")
      #, width = 5
      , color = col_box_after
    )
  })
  
  output$excel <- downloadHandler(
    filename = function(){
      paste("data-", Sys.Date(), ".csv", sep="")
    },
    content = function(file){
      write_excel_csv(analysis_table(), file)
    }
  )
  
  output$excel2 <- downloadHandler(
    filename = function(){
      paste("data-", Sys.Date(), ".csv", sep="")
    },
    content = function(file){
      write_excel_csv(adjusted_quantities(), file)
    }
  )
  
  
  
}
# Run the application
shinyApp(ui = ui, server = server)
