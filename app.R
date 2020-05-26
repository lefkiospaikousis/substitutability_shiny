#
# Explore the substirutuon probabilities


# Libraries ---------------------------------------------------------------


library(shiny)
library(readxl)
library(DT)
library(shinydashboard)
library(tidyverse)


# Read files --------------------------------------------------------------

subRatio <- read_csv("SubRatio.csv")
product_facts <- read_csv("product_facts_by_STORE_PRODUCT_BER.csv")

source("column_names.R")

product_facts <-
  product_facts %>%
  mutate(Productid = str_remove(Productid, "BER")) %>%
  mutate(Productid = as.numeric(Productid))

segments <- vroom::vroom("beers_facts_segments.txt")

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

new_vars <- c("qty_loss", "qty_gain", "status", "exp_demand", "quantity_new", "store_share_new")


# UI ----------------------------------------------------------------------


ui <- navbarPage("RZ Sub",

  #titlePanel("RZ Sub"),
  
  tabPanel("analysis",
           selectInput("store_id", label = "select store",
                       choices = unique(product_facts$storecode)
           )
           
           , textOutput("n_assortment")
           
           #, textOutput("final_quantity")
           , h4("Totals")
           , tableOutput("table_totals")
           #, actionButton("go", "Update estimates", icon = icon("table"), class = "btn-warning")
           , p(" ")
           , h4("Table of quantitites")
           # , verbatimTextOutput("products_in")
           , DT::dataTableOutput("analysis_table")
           #, DT::DTOutput("assortment")
           #DT::dataTableOutput("segments")
           #, DT::DTOutput("adjusted_quantities")
           
           
           ),
  
  tabPanel("subratios",
           
           DTOutput("subratios")
           
           )
)
  
  # mainPanel(
  # 
  #   selectInput("store_id", label = "select store",
  #               choices = unique(product_facts$storecode)
  #   )
  # 
  #   , textOutput("n_assortment")
  # 
  #   , textOutput("final_quantity")
  #   , actionButton("go", "Update estimates", icon = icon("table"), class = "btn-warning")
  #   , p(" ")
  #   , h4("Table of quantitites")
  #   # , verbatimTextOutput("products_in")
  #   , DT::dataTableOutput("analysis_table")
  #   #, DT::DTOutput("assortment")
  #   #DT::dataTableOutput("segments")
  #   #, DT::DTOutput("adjusted_quantities")
  # 
  # )


# Server ------------------------------------------------------------------

server <- function(input, output) {


  out_of_assortment <-reactive({

    req(store_product_facts())

    anti_join(
      full_products, store_product_facts()
    ) %>%
      pull(Productid)

  })

  store_ranks <-reactive({
    product_facts %>%
      filter(storecode == input$store_id) %>%
      select(Productid, cat_rank)
  })

  store_product_facts <-reactive({
    product_facts %>%
      filter(storecode == input$store_id)
  })

  store_assortment <- reactive(store_product_facts()$Productid)

  initial_row_index <- reactive({

    # invalidate when store changes
    input$store_id


    req(store_assortment())
    full_products %>%
      rowid_to_column("id") %>%
      filter(Productid %in% store_assortment()) %>% pull(id)
  })

  chain_info <- reactive({

    product_facts %>%
      group_by(Productid) %>%
      summarise(chain_quantity = sum(total_quantity))
  })


  selected_rows <- reactive({

    req(analysis_table())

    input$analysis_table_rows_selected

  })

  assortment <- reactive({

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

  analysis_table <- reactive({

    #n_store_products <- nrow(store_product_facts())

    full_products %>%
      left_join(
        select(store_product_facts(),
               Productid,
               ProductName,
               store_quantity = total_quantity
        )
        , by = "Productid"
      ) %>%
      replace_na(
        list(
          store_quantity = 0)
      ) %>%
      left_join(
        chain_info()
        , by = "Productid"
      ) %>%
      mutate(
        # initialise status- this will be updated
        status = if_else(Productid %in% store_assortment(), "In", "Out")
      ) %>%
      mutate(
        # info for the user
        current_assortment = if_else(Productid %in% store_assortment(), TRUE, FALSE)
      ) %>%
      mutate(
        store_share = store_quantity / sum(store_quantity, na.rm = TRUE),
        chain_share = chain_quantity / sum(chain_quantity)
      ) %>%
      # mutate(exp_demand = if_else(store_quantity == 0,
      #                             sum(store_quantity) / (1 - sum(chain_share[store_quantity==0]))*chain_share,
      #                             store_quantity
      # )) %>%
      mutate(exp_demand = if_else(!current_assortment,
                                  sum(store_quantity) / (1 - sum(chain_share[current_assortment == FALSE]))*chain_share,
                                  store_quantity
      )) %>%
      # add the columns that will be updted
      mutate(
        qty_loss = 0,
        qty_gain = 0,
        quantity_new = store_quantity,
        store_share_new = store_share

      )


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


  # Get the order of columns

  column_order <- reactive({

    req(analysis_table())
    names(analysis_table())

    })


  adjusted_quantities <- reactive({

    input$store_id

    subRatio %>%
      # mutate(
      #   Target = factor(Target, levels = chain_products),
      #   Cross  = factor(Cross, levels = chain_products)
      # ) %>% 
      complete(Target = chain_products, 
               Cross  = chain_products, 
               fill = list(SubRatio =0)
               ) %>% 

      # add the new assortment status and sales (if was in assortment)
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
      ) %>%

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
      ) %>%
      mutate(
        quantity_new = if_else(
          status == "In",
          exp_demand - qty_loss + qty_gain,
          0
        )
      ) %>%
      mutate(
        store_share_new = quantity_new / sum(quantity_new)
      )

  })

  table_totals <- reactive({
    
    adjusted_quantities() %>% 
      summarise_at(vars(exp_demand, qty_loss, qty_gain, quantity_new),sum)
    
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
        #filter = "top"
        #, selection =  list(selected = seq_len(nrow(store_product_facts())))
        , selection = list(selected = initial_row_index())

      ) %>%
      formatPercentage(
        columns = c("store_share", "store_share_new", "chain_share")
        , digits = 2
      ) %>%
      formatRound(
        c("qty_loss", "qty_gain", "quantity_new", "exp_demand")
        , digits = 2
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

  analysis_table_proxy <- DT::dataTableProxy("analysis_table")

  # observeEvent(input$go,{
  # 
  # 
  #   newDt <-
  #     analysis_table() %>%
  #     # drop old columns
  #     select(-all_of(new_vars)) %>%
  #     left_join(
  #       adjusted_quantities()
  #       ,by = c("Productid" = "Cross")
  #     ) %>%
  #     # re arrnge to match the intial table
  #     select(all_of(column_order()))
  # 
  #   replaceData(analysis_table_proxy, newDt
  #               , clearSelection = "none"
  #               , resetPaging = FALSE
  #   )
  # }, label = "obs_analysisTable")
  # 
  
  
  observeEvent(selected_rows(),{
    
    
    newDt <-
      analysis_table() %>%
      # drop old columns
      select(-all_of(new_vars)) %>%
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
  }, label = "obs_analysisTable")
  
  
  }



# Run the application
shinyApp(ui = ui, server = server)
