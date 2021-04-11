
# Experiment Listing nd Delisting products
# Using substitution probabilities

# Libraries ---------------------------------------------------------------

library(shiny)
library(DT)
library(shinydashboard)
library(shinyWidgets)
library(shinyjs)
# library(scales) # causes problems in the IKI server. I call scales::fun()
library(tidyverse)


options(dplyr.summarise.inform = FALSE,
        shiny.reactlog=TRUE
)

# NOTE:! In shiny 1.5.0 all code in ~R folder is automatically sourced
# Don;t know what is happening in IKI server though..
# TODO Check iki server shiny version

# Read files --------------------------------------------------------------

#store_clusters <- read_csv("Data/store_cluster.csv")

categs_dim <- read_csv("Data/categs_dim.csv", col_types = col_specs_categ_dim)

stores_dim <- read_csv("Data/stores_dim.csv", col_types = col_specs_store_dim)

subRatio_temp      <- readr::read_csv("Data/SubRatio.csv", col_types = col_specs_subRatio)
product_facts_temp <- readr::read_csv("Data/product_facts.csv", col_types = col_specs_facts)
segments_temp      <- readr::read_csv("Data/segments.csv", col_types = col_specs_segments) 

#optimum_assortment <- readr::read_csv("Data/new_assortment.csv")
# now its in the plano_mapping file

products_in_chain <- 
  readr::read_csv("Data/products_in_chain.csv", col_types = col_specs_prods_inChain) %>% 
  rename(Productid = Barcode, Category = Level_Code)

plano_mapping <- 
  read_csv("Data/mapping_old_and_new_pln.csv", col_types = col_specs_planoMap) %>% 
  rename(Category = Level_Code)

fix_planograms <- read_csv("Data/fix_planograms.csv", col_types = col_specs_planograms)

fix_planograms <- 
  fix_planograms %>% 
  rename(
    Category = Level_Code,
    Productid = Barcode
  )

monthly_ratios <- 
  read_csv("Data/monthly_ratios.csv",col_types = col_specs_monthly_ratios) %>% 
  rename(Productid = Barcode, Category = Level_Code) %>% 
  mutate(Group = recode(Group, "CHAIN" =  "Iki"))

status_9_check <- 
  read_csv("Data/status_9_check.csv", col_types = col_specs_status_9) %>% 
  rename(Productid = Barcode, 
         Category = Level_Code,
         Status = STATUS
  ) 

distinct_stores <-  read_csv("Data/distinct_stores.csv", col_types = col_specs_distinct_stores)

distinct_stores <- 
  distinct_stores %>% 
  rename(
    Productid = Barcode,
    dist_stores_sgstd = suggested_distinct_stores_primary,
    dist_stores = distinct_stores_primary
  )
# fix the damn dates
# product_facts_temp <- 
# product_facts_temp %>% 
#   mutate(
#     first_date = readr::parse_date(first_date, format = "%d/%m/%Y"),
#     last_date = readr::parse_date(last_date ,  format = "%d/%m/%Y")
#   )

# Data dictionary
dictionary <- openxlsx::read.xlsx("Data/data_dictionary.xlsx") %>% as_tibble()

#  vector of names in the form: NewVar (Full name) = OldVar (varible)
dict_col_names <- 
  dictionary %>% 
  select(col_name, col_id) %>% 
  deframe()

# the column order
col_order <- get_the_col_order(names_in_order, dict_col_names)

dict_description <- 
  dictionary %>% 
  select(full_description, col_id) %>% 
  deframe()

# Valid categories ---------------------------------------------------------

a = unique(subRatio_temp$Category)
b = unique(product_facts_temp$Category)
c = unique(segments_temp$Category)
d = unique(plano_mapping$Category)
e = unique(categs_dim$Category)

categories <- 
  purrr::reduce(
    list(a,b,c,d, e), intersect
  )

# filter the data to the valid categories in case there is a mismatch
# between the files 
subRatio_temp      <- filter(subRatio_temp, Category %in% categories,!is.na(SubRatio))
product_facts_temp <- filter(product_facts_temp, Category %in% categories)
segments_temp      <- filter(segments_temp, Category %in% categories)
cat_level          <- segments_temp %>% distinct(Category, Categ_col)
store_levels       <- distinct(product_facts_temp, Category, Categ_col, Store_col)

chain_facts_temp <- 
  left_join(
    filter(product_facts_temp, Store_col == "Chain")
    , segments_temp
    , by = c("Productid", "Category", "Categ_col"),
    # common names need to be identified.
    # don't like that there are common names
    # Segemnts should be all about segments. In product factss we also have the chain level facts.
    suffix = c("_plano", "_chain")
  ) 

min_salesDate <- min(product_facts_temp$first_date, na.rm = TRUE)
max_salesDate <- max(product_facts_temp$last_date, na.rm = TRUE)

# Named vector of categories
categories_named <- 
  left_join(
    cat_level,
    select(categs_dim, Category, Categ_Name)
    , by = "Category"
  ) %>% 
  mutate(Categ_Name = paste0(Category, "-", Categ_Name)) %>% 
  select(Categ_Name, Category) %>% 
  deframe()


# UI ----------------------------------------------------------------------

header <- dashboardHeader(title = "RZ Sub", titleWidth = 200)

sidebar <- dashboardSidebar(
  
  width = 200,
  sidebarMenu(id =  "sideMenu",
              
              shinyWidgets::pickerInput("cat_level", label = "Category hierarchy",
                                        choices  = c("ALL", unique(cat_level$Categ_col)),
                                        #selected = c(unique(cat_level$Categ_col)),
                                        selected = "ALL",
                                        #multiple = TRUE
              )
              
              , shinyWidgets::pickerInput("category", label = "Category",
                                          #choices = unique(cat_level$Category)
                                          choices = NULL, # categories_named,
                                          options = list(`actions-box` = TRUE,
                                                         `live-Search`  = TRUE,
                                                         liveSearchStyle = "contains"
                                          )
              )
              
              , selectInput("store_level", label  = "Group Level",
                            choices = NULL #unique(store_levels$Store_col),
              )
              
              , shinyWidgets::pickerInput("store_id",
                                          label = "Select a group (PLN)",
                                          choices =  NULL,
                                          options = list(`actions-box` = TRUE,
                                                         `live-Search`  = TRUE,
                                                         liveSearchStyle = "contains"
                                          )
              )
              
              , menuItem("In & Out", tabName = "inout", icon = icon("exchange"))
              , menuItem("Sub Ratios", tabName = "subratios", icon = icon("percent"))
              , menuItem("Analytics", tabName = "analytics", icon = icon("chart-line"))
              , menuItem("Planograms", tabName = "planograms", icon = icon("grip-lines"))
              , menuItem("Data Dictionary", tabName = "dictionary", icon = icon("book"))
              , br()
              #h3("Select columns"),
              ,hr(style ="colour:white" )
              , conditionalPanel(
                condition = "input.sideMenu == 'inout'"
                ,shinyWidgets::pickerInput(
                  "vars_show",
                  label = NULL,
                  choices = dict_col_names,#setdiff(names(analysis_table()),  vars_stay),
                  selected = dict_col_names,  #[dict_col_names!="Category"],#setdiff(names(analysis_table()),  vars_stay),
                  multiple = TRUE,
                  options = list(`actions-box` = TRUE,
                                 `live-Search`  = TRUE,
                                 `selected-text-format`= "count",
                                 `count-selected-text` = "{0} columns selected",
                                 liveSearchStyle = "contains",
                                 title = "Click & select",
                                 VirtualScroll  = TRUE
                  )
                ),
                actionButton("restore", "Restore assortment", icon = icon("undo"), width = '170px'),
                actionButton("suggest_assortment", "Suggested Assortment", icon = icon("buffer"), width = '170px'),
                #  Download
                downloadButton("down_adjusted", "Download", class = "butt"),
                tags$head(tags$style(".butt{margin: 10px 10px 10px 15px;} .butt{padding: 6px 57px 6px 33px")),
                tags$style(".skin-blue .sidebar .butt { color: #444; }"),
                hr(style ="colour:white" )
                #, actionButton("hide_cols", "Apply col selection", icon = icon("check-circle"), width = "170px")
                #, checkboxInput("arrange_cols", "Rearrange columns?")
              )
              #, uiOutput("add_menu")
              
  )
  
)

body <- dashboardBody(
  
  tags$script(inactivity),  
  shinyjs::useShinyjs(),
  shinyjs::inlineCSS(list('tr' = 'cursor: pointer;')),
  tags$head(
    tags$style(
      # controlthe stylingof the tooltip
      ".tooltip-inner {min-width: 100px; max-width: 300px;}" 
      #background-color: #00acd6;
    )
  ),
  tabItems(
    
    tabItem("inout"
            
            ,fluidRow(
              column(10,
                     #VBs_before
                     #tableOutput("table_totals")
              )
              
            ),
            
            fluidRow(
              column(10,
                     conditionalPanel(
                       condition = "input.store_level == 'Planogram'",
                       #VBs_after
                     )
                     
              )
            ),
            fluidRow(
              column(12
                     , box(
                       textOutput("data_period"),
                       #textOutput("sales_before_adj"),
                       #textOutput("sales_after_adj"),
                       dataTableOutput("analysis_table")
                       #,verbatimTextOutput("test")
                       , width = NULL
                     )
              ),
              column(2
                     , htmlOutput("sortable_UI")
                     
              )
              
            )
            
    ),
    tabItem("subratios",
            box(width = 12,
                title = "Substitutability ratios"
                , p("When the Target product is removed, X% of the demand will be substituted by the Cross product")
                , downloadButton("down_subratios", "Download")
                , p("  ")
                , DTOutput("subratios")
            )
            
            
    ),
    tabItem("analytics",
            fluidRow(
              box(title = "-Product Assortment Status-",
                  textOutput("planogram_name"),
                  DTOutput("products_current_suggested")
                  , width = 6
              ),
              box(title = "-Status 9 investigation-",
                  DTOutput("status_9"),
                  width = 6
                  
              )
            ),
            fluidRow(
              box(title = "Assortment by Price Segment",
                  tableOutput("price_seg")
                  , width = 6
              )
            )
    ),
    
    tabItem("planograms",
            fluidRow(
              box(width = 5,
                  title = "-Suggested planogram-",
                  DTOutput("plano_current_sugested")
              ),
              box(width = 5,
                  title = "-Products within a suggested Planogram-",
                  selectInput("suggested_pln", "Pick a Suggested Planogram",choices = NULL),
                  DTOutput("product_in_plano")
              )
            ),
            fluidRow(
              box(width = 10,
                  title = "-Products by Suggested Planogram-",
                  DTOutput("product_by_plano_wide")
              )
            )
    ),
    
    
    tabItem("dictionary",
            column(8,
                   box(width = NULL,
                       h4("Description of the column names"),
                       DTOutput("dictionary"),
                       downloadButton("down_dictionary", "Download")
                       
                       
                   )
                   
                   , offset = 1
            )
            
    )
  )
  
  
)

ui <- dashboardPage(header, sidebar, body, title = "RZ SUB")

# Server ----------------------------------------------------------------####

server <- function(input, output, session) {
  
  rvalues <- reactiveValues(
    level = NULL,
    planogram=NULL
  )
  
  observeEvent(input$store_level, {
    rvalues$level = input$store_level
  })
  
  observeEvent(input$store_id, {
    rvalues$planogram = input$store_id
  })
  
  # https://stackoverflow.com/questions/33839543/shiny-server-session-time-out-doesnt-work
  observeEvent(input$timeOut, { 
    print(paste0("Session (", session$token, ") timed out at: ", Sys.time()))
    showModal(modalDialog(
      title = "Timeout",
      paste0("Session timeout due to ", input$timeOut, " inactivity -", Sys.time(),
             "\nRefresh your browser to reload the application"),
      footer = NULL
    ))
    session$close()
  })
  
  out_of_assortment   <- reactive({
    
    req(store_product_facts())
    req(full_products())
    
    anti_join(
      full_products(), store_product_facts()
      , by = "Productid"
    ) %>%
      pull(Productid)
    
  })
  
  store_ranks         <- reactive({
    req(input$store_id)
    store_product_facts() %>%
      #filter(storecode == input$store_id) %>%
      select(Productid, cat_rank)
  })
  
  # Reactive Processes ------------------------------------------------------
  
  
  store_assortment    <- reactive(store_product_facts()$Productid)
  
  initial_row_index   <- reactive({
    
    # invalidate when store changes
    input$store_id
    
    req(store_assortment())
    req(full_products())
    
    full_products() %>%
      rowid_to_column("id") %>%
      filter(Productid %in% store_assortment()) %>% pull(id)
  })
  
  
  # suggested_assortment_old <- reactive({
  #   
  #   req(input$store_level  == "Planogram")
  #   
  #   optimum_assortment %>% 
  #     filter(
  #       Category == input$category,
  #       storecode == input$store_id
  #     ) %>% 
  #     pull(Productid) 
  #   
  # })
  
  #Suggested assortments -
  
  # Planogram  level
  suggested_assortment <- reactive({
    
    #req(input$store_level  == "Planogram")
    #req(input$store_id != "Iki")
    
    
    tryCatch(
      {
        if(input$store_level  == "Planogram"){
          # Get the suggested planogram
          
          plano <- 
            filter(plano_mapping_filtered(), PLN.name == input$store_id) %>% 
            pull(Suggested_pln) 
          
          # perhaps some planograms do not have suggestions
          if(length(plano) >0){
            filter(fix_planograms_filtered(), Suggested_pln == plano) %>% 
              pull(Productid)
          } else {
            plano # character(0)
          }
          
        } else{
          unique(products_in_chain_filtered()$Productid)
        }
      }
      , error = function(e) {
        validate("Oups..! Something is wrong with the selected Planogram")
      }
    )
    
    
  }) 
  
  suggested_assortment_row_index <- reactive({
    
    # invalidate when store changes
    input$store_id
    
    req(full_products(), suggested_assortment())
    
    # if(input$store_level  == "Planogram"){
    #   suggestions <- suggested_assortment()
    # } else {
    #   suggestions <- chain_suggested_assortment()
    # }
    # 
    # full_products() %>%
    #   rowid_to_column("id") %>%
    #   filter(Productid %in% suggestions) %>% pull(id)
    
    full_products() %>%
      rowid_to_column("id") %>%
      filter(Productid %in% suggested_assortment()) %>% pull(id)
    
  })
  
  observeEvent(input$suggest_assortment, {
    
    #if(input$store_level  == "Planogram"){
    
    selectRows(analysis_table_proxy, suggested_assortment_row_index())
    
    showModal(modalDialog(
      title = "Suggested Assortment",
      "Suggested assortment Products are selected",
      easyClose = TRUE
    ))
    # } else (
    #   
    #   showModal(modalDialog(
    #     title = HTML('<div  style = "color: #DC143C">Suggested Assortment is enabled only for 
    #                  <code>Planogram</code> Group Level</div>'),
    #     div(p("Please select ", code("Planogram"), " in the ", code("Group Level"),
    #           " to enable Suggested Assortment",style = "color: #DC143C;")),
    #     easyClose = TRUE
    #   ))
    # )
    
    
    
  })
  
  chain_quantity      <- reactive({
    
    req(input$category)
    
    chain_facts_temp %>%
      filter(Category == input$category) %>% 
      group_by(Productid) %>%
      summarise(chain_quantity = sum(total_quantity))
  })
  
  chain_sales      <- reactive({
    
    req(input$category)
    
    chain_facts_temp %>%
      filter(Category == input$category) %>% 
      group_by(Productid) %>%
      summarise(chain_sales = sum(total_sales))
  })
  
  
  selected_rows       <- reactive({
    
    req(analysis_table())
    
    input$analysis_table_rows_selected
    
  })
  
  assortment          <- reactive({
    
    req(analysis_table())
    
    # dependency to the store_id. esential to intialise the table
    input$store_id
    
    analysis_table() %>%
      rowid_to_column() %>%
      transmute(
        Productid,
        assort_status = if_else(rowid %in% selected_rows(), "In", "Out"),
        #quantity      = store_quantity,
        #quantity_adj  = store_quantity_adj,
        
        sales = store_sales,
        sales_adj = store_sales_adj,
        
        
        new_product   = if_else(Productid %in% out_of_assortment(), TRUE, FALSE),
        dist_stores,
        exp_demand,
        exp_demand_adj
      )
    
  })
  
  # As an eventReactive so as to depend only on the store_product_facts
  # that is the lowest level of filtering.
  # Otherwise the table is recalculted because it depends on 
  # other variables. We only need to retreive their value.
  # Their value changes when the input$store_id changes. so no worries there
  analysis_table      <- eventReactive(store_product_facts(), {
    
    req(input$store_id)
    
    chain_facts       <- chain_facts()
    product_sub_table <- product_sub_table()
    acting_sub        <- acting_sub()
    
    chain_sales <- 
      chain_sales() %>% 
      left_join(
        monthly_ratios %>% 
          filter(Group == "Iki", Category ==input$category) %>% 
          select(Productid, ratio )
      ) %>% 
      transmute(
        Productid,
        chain_sales,
        chain_sales_adj =  chain_sales / ratio
      ) 
    
    #browser()
    
    # initial pct_within
    pct_within <- 
      subRatio() %>% 
      mutate(cross_status = if_else(Cross %in% store_assortment(), "In", "Out")) %>% 
      group_by(Target) %>% 
      summarise(pct_within = sum(SubRatio))
    
    initial_table <- 
      full_products() %>%
      mutate(Group  = input$store_id) %>% 
      # Bring the ratio
      left_join(
        select(monthly_ratios_filtered(), Productid, ratio)
        ,by = "Productid"
      ) %>% 
      left_join(
        acting_sub
        , by = "Productid"
      ) %>% 
      left_join(
        select(store_product_facts(),
               Productid,
               # price_seg,
               price_wtd,
               # price_uom,
               penetration,
               first_date,
               last_date,
               pct_promo_sales,
               #dist_stores,
               #store_quantity = total_quantity,
               store_sales = total_sales,
               Facings,
               Centimeters,
               RFM_555
        )
        , by = "Productid"
      ) %>%
      # the aaadjusted quantity by the ratio
      #mutate(store_quantity_adj = store_quantity / ratio) %>% 
      mutate(store_sales_adj =store_sales / ratio) %>% 
      # from SEGMENTS
      left_join(
        select(chain_facts,
               Category,
               #storecode, only IKI here.. 
               Productid,
               #price_wtd,
               price_seg,
               price_uom,
               ProductName,
               Wt1,
               #dist_stores,#the chain dist_stores
               Facings_chain = Facings,
               RFM_555_chain = RFM_555, 
               STATUS,
               Active_months
        )
        , by = "Productid"
      ) %>% 
      left_join(
        distinct_stores,
        by = c("Productid", "Category")
      ) %>% 
      # Primary and Secondary Products
      left_join(
        product_sub_table
        , by = c("Productid" = "Target")
      ) 
    
    initial_table <- 
      initial_table %>% 
      replace_na(
        list(
          #store_quantity = 0,
          #store_quantity_adj = 0,
          store_sales = 0,
          store_sales_adj = 0
          )
      ) %>%
      # left_join(
      #   chain_quantity()
      #   , by = "Productid"
      # ) %>%
      left_join(
        #chain_sales()
        chain_sales
        , by = "Productid"
      ) %>%
      # bring the intial `pct_within`. This will be updated
      left_join(
        pct_within
        , by = c("Productid" = "Target")
      ) %>% 
      mutate(
        # initialise Action- this will be updated
        Action = if_else(Productid %in% store_assortment(), "In", "Out")
      ) %>%
      mutate(
        # info for the user
        Listing_status = if_else(Productid %in% store_assortment(), "Yes", "No")
      ) %>%
      mutate(
        # store_share = store_quantity / sum(store_quantity, na.rm = TRUE),
        # # don;t need it after all
        # #store_share_adj = store_quantity_adj / sum(store_quantity_adj, na.rm = TRUE),
        # chain_share = chain_quantity / sum(chain_quantity)
        
        store_share = store_sales / sum(store_sales, na.rm = TRUE),
        # don;t need it after all
        #store_share_adj = store_quantity_adj / sum(store_quantity_adj, na.rm = TRUE),
        chain_share = chain_sales_adj / sum(chain_sales_adj)
        
      ) %>%
      # mutate(exp_demand = if_else(Listing_status == "No",
      #                             sum(store_quantity) / (1 - sum(chain_share[Listing_status == "No"]))*chain_share,
      #                             store_quantity),
      #        exp_demand_adj = if_else(Listing_status == "No",
      #                             sum(store_quantity_adj) / (1 - sum(chain_share[Listing_status == "No"]))*chain_share,
      #                             store_quantity_adj)
      #        
      #        ) %>%
      
    mutate(exp_demand = if_else(Listing_status == "No",
                                sum(store_sales) / (1 - sum(chain_share[Listing_status == "No"]))*chain_share,
                                store_sales),
           exp_demand_adj = if_else(Listing_status == "No",
                                sum(store_sales_adj) / (1 - sum(chain_share[Listing_status == "No"]))*chain_share,
                                store_sales_adj)

           ) %>% 
    
    # sum(initial_table$chain_share["Listing_status" == "No"])
    # 
    # temp <- initial_table %>% 
    #   filter(Listing_status == "No") %>% 
    #   summarise(sum(chain_share)) %>% 
    #   as.data.frame()
    #   pull
    
      
    
    # add the columns that will be updated
      mutate(
        #qty_loss = 0,
        #qty_gain = 0,
        #quantity_new = store_quantity,
        #quantity_new_adj = store_quantity_adj,
        
        sales_loss = 0,
        sales_gain = 0,
        
        
        #sales_new = store_sales,
        #sales_new_adj = store_sales_adj,
        
        
        store_share_new = store_share,
        #store_share_new_adj = store_share_adj, #it is updated but will not show-see adjusted_quantities
        sales = store_sales, #quantity_new * price_wtd,
        sales_adjusted = store_sales_adj, #store_quantity_adj * price_wtd
        
        #quantity_new = sales_new / price_wtd,
        #quantity_new_adj = sales_new_adj / price_wtd,
      ) %>% 
      left_join(
        categs_dim[c("Category", "Categ_Name")]
        , by = "Category"
      ) %>% 
      mutate(Category = paste0(Category, "-", Categ_Name)) %>% 
      #  New Columns
      mutate(
        "Sales_mnth_StrCent"  = sales/dist_stores/Active_months/Centimeters,
        #"Qty_mnth_StrCent"    = store_quantity/dist_stores/Active_months/Centimeters,
        "Qty_mnth_StrCent"    = (sales/price_wtd)/dist_stores/Active_months/Centimeters
      ) %>% 
      #Sometimes Centimeters is 0. Division by zero results in Inf
      mutate(
        across(
          c(Sales_mnth_StrCent, Qty_mnth_StrCent), ~ if_else(is.infinite(.), NA_real_, .)
        )
      )
    
    # Take care of columnss and order before sending out
    initial_table %>% 
      select(-Categ_Name) %>% 
      #select(Category, Group, Productid, everything() ) %>% 
      relocate(all_of(col_order))
    
  })
  
  
  # Analytics ----
  
  price_seg           <- reactive({
    
    assortment() %>% 
      left_join(
        select(chain_facts(), Productid, price_seg)
        , by = "Productid"
      ) %>% 
      janitor::tabyl(price_seg, assort_status) %>% 
      janitor::adorn_totals("col") %>% 
      janitor::adorn_percentages() %>% 
      janitor::adorn_pct_formatting() %>% 
      janitor::adorn_ns()
  })
  
  output$price_seg <- renderTable(price_seg())
  
  
  ## Planograms  ----
  products_current_suggested <- reactive({
    
    # req(suggested_assortment(),
    #     assortment()
    # )
    req(assortment())
    
    if(length(suggested_assortment()) == 0 ) {
      validate("Sorry, no suggestions were detected for this planogram")
      
    } else {
      #if(input$store_level== "Planogram"){
      
      assortment() %>% 
        transmute(Productid, 
                  Selected = if_else(assort_status == "In",
                                     as.character(shiny::icon("check")),
                                     as.character(shiny::icon("times"))
                  )
        ) %>% 
        mutate(
          Suggested = if_else(Productid %in% suggested_assortment(), 
                              as.character(shiny::icon("check")),
                              as.character(shiny::icon("times"))
          ),
          Current = if_else(Productid %in% store_assortment(),
                            as.character(shiny::icon("check")),
                            as.character(shiny::icon("times"))
          )
        )
      # } else {
      #   validate("! There is no 'Suggested' Planogram for the full chain")
      # }
    }
    
    
  })
  
  output$products_current_suggested <- renderDT({
    
    products_current_suggested() %>%
      DT::datatable(
        options = list(
          paging = FALSE, scrollX = TRUE, scrollY = "300px"
        ),
        escape = FALSE,
        rownames = FALSE
      )
  })
  
  output$planogram_name <- renderText({
    paste0("Your are viewing planogram: ", rvalues$planogram)
  })
  # Products by Suggested Planogram
  product_in_plano <- reactive({
    
    fix_planograms_filtered() %>% 
      filter(Suggested_pln == input$suggested_pln) %>% 
      select(
        ProductName, 
        Productid
      )
    
    
  })
  
  output$product_in_plano <- renderDT({
    
    product_in_plano() %>% 
      datatable(
        options = list(
          paging = FALSE, 
          scrollX = TRUE, scrollY = "220px",
          rownames = FALSE
        )
      )
    
  })
  
  plano_current_sugested <- reactive({
    select(plano_mapping_filtered(),
           'Current Planogram' = PLN.name, 
           'Suggested Planogram' = Suggested_pln
    )
  })
  
  output$plano_current_sugested <- renderDT({
    plano_current_sugested() %>% 
      datatable(
        options = list(
          paging = FALSE, 
          scrollX = TRUE, scrollY = "300px",
          rownames = FALSE
        )
      )
  })
  
  
  product_by_plano_wide <- reactive({
    
    fix_planograms %>% 
      filter(
        Category == input$category
      ) %>% 
      select(
        Suggested_pln,
        ProductName, 
        Productid
      ) %>% 
      mutate(exists = TRUE) %>% 
      complete(
        Suggested_pln, nesting(ProductName, Productid), fill = list(exists = FALSE)
      ) %>% 
      mutate(
        exists = if_else(exists, as.character(icon("check")), NA_character_)
      ) %>% 
      pivot_wider(
        names_from = Suggested_pln, 
        values_from = exists, 
        names_prefix= "Planogram "
      ) 
  })
  
  output$product_by_plano_wide <- renderDataTable({
    
    datatable(product_by_plano_wide(),
              escape = FALSE,
              options = list(
                paging = FALSE, 
                scrollX = TRUE, scrollY = "300px",
                rownames = FALSE
              )
    )
    
  })
  
  
  
  # Get the order of columns
  column_order <- reactive({
    
    req(analysis_table())
    
    input$pop_reorder

    if(!is.null(input$pop_reorder)){
      hidden_cols <- setdiff(names(analysis_table()), input$pop_reorder)
      cols <- c(input$pop_reorder,hidden_cols)

    } else {

      cols <- names(analysis_table())
    }

    cols
    
  })
  
  output$sortable_UI <- renderUI({
    
    req(input$arrange_cols)
    
    sortable::rank_list(
      text = "Change the column ordering",
      labels =  c(vars_stay, input$vars_show),  #names(analysis_table()),
      input_id = "pop_reorder"
    )
    
  })
  
  adjusted_quantities <- reactive({
    
    req(analysis_table())
    input$Category
    input$store_id
    #browser()
    temp <-   
      subRatio() %>%
      complete(Target = chain_products(), 
               Cross  = chain_products(), 
               fill = list(SubRatio =0)
      ) %>% 
      
      ## add the new <- Action and sales (if was in assortment)
      # for Target
      left_join(
        select(assortment(),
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
        select(assortment(),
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
        sales_gain_adj = sum(cross_gain_adj),
        
      ) %>%
      left_join(
        select(assortment(),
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
        select(chain_facts(),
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
        # store_share_new = quantity_new / sum(quantity_new),
        # store_share_new_adj = quantity_new_adj / sum(quantity_new_adj)
        # ,sales = quantity_new * price_wtd
        # , sales_adjusted = quantity_new_adj * price_wtd
        store_share_new = sales_new / sum(sales_new),
        store_share_new_adj = sales_new_adj / sum(sales_new_adj)
        ,sales = sales_new
        , sales_adjusted = sales_new_adj
      ) %>% 
      # remove what you don;t need
      #select(-sales_gain_adj, -sales_loss_adj, -store_share_new_adj) %>% 
      select(-store_share_new_adj) %>% 
      {.}
    
    adjusted
    
  })
  
  table_totals        <- reactive({
    
    req(adjusted_quantities())
    #browser()
    adjusted_quantities() %>% 
      filter(Action == "In") %>% 
      summarise(
        N_prods = n(),
        across(
          c(exp_demand, exp_demand_adj, 
          sales,sales_adjusted,
          sales_loss, sales_gain,
          sales_loss_adj, sales_gain_adj
          #, quantity_new, sales
        ), sum)
        
      )
    
  })
  
  # Outputs -----------------------------------------------------------------
  
  output$products_in         <- renderPrint(selected_rows())
  
  output$final_quantity      <- renderText({
    
    req(adjusted_quantities())
    
    adjusted_quantities() %>%
      summarise(quantity_new = sum(quantity_new)) %>% 
      pull(quantity_new)
    
    paste0("Estimated pieces sold: ", round(q,1))
    
  })
  
  output$adjusted_quantities <- renderDT(adjusted_quantities())
  
  output$assortment          <- renderDT({
    
    assortment() %>% 
      DT::datatable(options = list(paging = FALSE, scrollX = TRUE, scrollY = "200px")
                    
      )})
  
  output$analysis_table      <- renderDT({
    
    req(analysis_table())
    print("rendering analysis_table")
    #browser()
    # sort everything according the col order of thhe analysis table
    tbl_names <- names(analysis_table())
    
    col_names <- get_dictionary_names(dict_col_names, tbl_names)
    col_names <- col_names[order(match(col_names, tbl_names))]
    
    description <- get_dictionary_description(dict_description, tbl_names)
    description <- description[order(match(description,tbl_names))]
    description <- names(description)
    
    descr_html <- glue::glue('"<p>{description}</p>"')
    
    col_names_html = glue::glue(
      "<div data-container='body' title={descr_html} data-toggle='tooltip'>{names(col_names)}</div>"
    )
    
    # for colouring  the rows
    #products_out <- setdiff(full_products()$Productid, suggested_assortment())
    products_out <- setdiff(full_products()$Productid, unique(products_in_chain_filtered()$Productid))
    
    analysis_table() %>% 
      DT::datatable(
        style = "bootstrap"
        , colnames = col_names_html
        , callback = JS("$('#analysis_table').tooltip({selector:'[data-toggle=\"tooltip\"]', html: true,placement: 'bottom'})")
        , escape = FALSE
        #, extensions = "ColReorder" #  messes up with formatting of columns
        , rownames = FALSE
        ,options = list(
          paging = FALSE, 
          # pageLength= 300,
          # colReorder = list(realtime = FALSE), # TRUE,#messes up wwith formating of columns
          # columnDefs = list(list(
          #   targets = 2,
          #   render = JS(
          #     "function(data, type, row, meta) {",
          #     "return type === 'display' && data.length > 10 ?",
          #     "'<span title=\"' + data + '\">' + data.substr(0, 10) + '...</span>' : data;",
          #     "}")
          #   )
          # )
          scrollX = TRUE, scrollY = "600px"
        )
        , filter = "top"
        # Important to isolate. We don;t want a dependency on the row index.
        # only on the analysis_table(). The row index changes when the store_id chhanges so we are fine
        , selection = list(selected = isolate(initial_row_index()))
        
      ) %>%
      formatPercentage(
        columns = match(vars_percent, col_names)
        , digits = 2
        , dec.mark = ","
        , mark = " "
      ) %>%
      formatRound(
        columns=  match(vars_round_2, col_names)
        , digits = 2
        , dec.mark = ","
        , mark = " "
      ) %>%
      formatRound(
        columns=  match(vars_round_3, col_names)
        , digits = 3
        , dec.mark = ","
        , mark = " "
      ) %>%
      formatCurrency(
        columns=  match(vars_curr_rnd3, col_names)
        , currency = "\u20ac"
        , digits = 3
        , dec.mark = ","
        , mark = " "
      ) %>%
      formatRound(
        columns=  match(vars_round_0,col_names)
        , digits = 0
        , dec.mark = ","
        , mark = " "
      ) %>%
      formatCurrency(
        columns = match(vars_currency, col_names)
        , currency = "\u20ac"
        , dec.mark = ","
        , mark = " "
      ) %>%
      formatStyle(
        columns = seq_along(col_names)
        ,"white-space"="nowrap"
      ) %>%
      formatStyle("Productid",
                  target='row',
                  color = styleEqual(products_out,rep('red',length(products_out)) )
      ) %>% 
      {.}
  })
  
  output$n_assortment        <- renderText({
    
    paste0("Store currently carries ", length(store_assortment()), " products out of ", n_products)
    
  })
  
  output$segments            <- renderDT({chain_facts()})
  
  output$subratios           <- renderDT({
    
    subRatio() %>% 
      mutate_at(vars(Target, Cross), ~ as.character(.)) %>% 
      mutate(SubRatio = round(SubRatio, 3)) %>% 
      datatable(
        filter = "top",
        rownames = FALSE
      ) %>% 
      formatPercentage(
        columns = c("SubRatio")
        , digits = 2
      ) 
  })
  
  output$dictionary <- renderDT({
    
    datatable(
      dictionary %>% 
        select(col_name, full_description)
      ,
      options = list(
        scrollX = TRUE, scrollY = "700px",
        pageLength  = 50,
        paging = FALSE
      ),rownames = FALSE,
      
      colnames  = c(#"Name" = "col_id",
        "Short name"  = "col_name",
        "Full description" = "full_description")
      
    )
  })
  
  output$table_totals <- renderTable(table_totals())
  
  # output$add_menu <- renderUI({
  #   if(input$sideMenu == "inout"){
  #     list(
  #       #h3("Select columns"),
  #       hr(style ="colour:white" ),
  #       shinyWidgets::pickerInput(
  #         "vars_show",
  #         label = NULL,
  #         choices = dict_col_names,#setdiff(names(analysis_table()),  vars_stay),
  #         selected = dict_col_names,#setdiff(names(analysis_table()),  vars_stay),
  #         multiple = TRUE,
  #         options = list(`actions-box` = TRUE,
  #                        `live-Search`  = TRUE,
  #                        `selected-text-format`= "count",
  #                        `count-selected-text` = "{0} columns selected",
  #                        liveSearchStyle = "contains",
  #                        title = "Click & select",
  #                        VirtualScroll  = TRUE
  #         )
  #       ),
  #       actionButton("restore", "Restore assortment", icon = icon("undo"), width = '170px'),
  #       actionButton("suggest_assortment", "Suggested Assortment?", icon = icon("buffer"), width = '170px'),
  #       #  Download
  #       downloadButton("down_adjusted", "Download", class = "butt"),
  #       tags$head(tags$style(".butt{margin: 10px 10px 10px 15px;} .butt{padding: 6px 57px 6px 33px")),
  #       tags$style(".skin-blue .sidebar .butt { color: #444; }"),
  #       hr(style ="colour:white" )
  #       #, actionButton("hide_cols", "Apply col selection", icon = icon("check-circle"), width = "170px")
  #       #, checkboxInput("arrange_cols", "Rearrange columns?")
  #     )
  #   } else NULL
  # })
  
  output$data_period <- renderText({
    
    paste0("Data Period: ", format(min_salesDate,"%d/%m/%Y"), " - ", format(max_salesDate,"%d/%m/%Y"))
    
    
  })
  # Observers ---------------------------------------------------------------
  
  
  analysis_table_proxy       <- DT::dataTableProxy("analysis_table")
  
  
  observeEvent( input$restore ,{
    
    shinyWidgets::confirmSweetAlert(
      session = session,
      inputId = "confirm_restore",
      title = "Restore selections to original assortment?",
      text = "This will cancel all your list/delist selections, and restore the selections to the store original assortment"
    )
    
    
  })
  
  observeEvent(input$confirm_restore, {
    
    if(isTRUE(input$confirm_restore)){
      selectRows(analysis_table_proxy, initial_row_index())
      
    }
    
  })
  
  # Update the Table
  observeEvent(input$vars_show, {
    
    cols <- match(c(vars_stay, input$vars_show), names(analysis_table()))-1L
    showCols(analysis_table_proxy, show = cols, reset = TRUE )
  }, ignoreNULL = FALSE #need in case the UnselectALL is selected
  )
  
  
  observeEvent(selected_rows(),{
    
    newDt <- recreate_analysis_table(initial_data = analysis_table(),
                                     adjusted_quantities = adjusted_quantities(),
                                     vars_update =  vars_update,
                                     column_order = column_order(),
                                     store_level = rvalues$level
    )
    
    replaceData(analysis_table_proxy, newDt
                , clearSelection = "none"
                , resetPaging = FALSE
                , rownames = FALSE
    )
    
    # This is to scroll to the updated row -NOT Working
    # Also produces some weird behaviour (table in table)
    # https://github.com/rstudio/DT/issues/519
    # shinyjs::runjs(
    #   sprintf(
    #     "$('#analysis_table').find('.dataTable').DataTable().row(%s).scrollTo();",
    #     max(0, input$analysis_table_rows_selected - 1)
    #   )
    #   
    # )
    
  }
  , label = "obs_analysisTable")
  
  
  # Dash BoxValues ----------------------------------------------------------
  
  
  sales_before        <- reactive({
    
    analysis_table() %>% 
      summarise(
        sales = sum(sales, na.rm = TRUE)
      ) %>% pull(sales)
    
    
  })
  
  sales_before_adj        <- reactive({
    
    analysis_table() %>% 
      summarise(
        sales = sum(sales_adjusted, na.rm = TRUE)
      ) %>% pull(sales)
    
    
  })
  
  output$sales_before_adj <- renderText(
    paste0("Sales before adjusted: ", sales_before_adj())
  )
  
  sales_after         <- reactive({
    input$store_id
    adjusted_quantities() %>% 
      summarise(
        sales = sum(sales, na.rm = TRUE)
      ) %>% pull(sales)
  })
  
  sales_after_adj         <- reactive({
    input$store_id
    adjusted_quantities() %>% 
      summarise(
        sales = sum(sales_adjusted, na.rm = TRUE)
      ) %>% pull(sales)
  })
  
  output$sales_after_adj <- renderText(
    
    paste0("Sales after adjusted: ", sales_after_adj())
  )
  
  #-----#
  # qty_before          <- reactive({
  #   input$store_id
  #   sum(store_product_facts()$total_quantity, na.rm = TRUE)
  # })
  # 
  # qty_before_adj          <- reactive({
  #   input$store_id
  #   sum(analysis_table()$store_quantity_adj, na.rm = TRUE)
  # })
  # 
  # qty_after           <- reactive({
  #   input$store_id
  #   sum(adjusted_quantities()$quantity_new, na.rm = TRUE) %>% round()
  # })
  # 
  # qty_after_adj           <- reactive({
  #   input$store_id
  #   sum(adjusted_quantities()$quantity_new_adj, na.rm = TRUE) %>% round()
  # })
  # 
  
  
  #---#
  assort_size_before  <- reactive({
    length(store_assortment())
  })
  
  assort_size_after   <- reactive({
    assortment() %>% 
      filter(assort_status == "In") %>% 
      nrow()
  })
  
  prodStores_before   <- reactive({
    assortment() %>% 
      summarise(sum(dist_stores, na.rm = TRUE)) %>% pull()
  })
  
  prodStores_after    <- reactive({
    assortment() %>% 
      filter(assort_status == "In") %>% 
      summarise(sum(dist_stores, na.rm = TRUE)) %>% 
      pull()
  })
  
  
  # OUTPOUT VB. Here, I must use the names in 'VBs_names'outside the server
  
  output$sales_beforeVB <- renderValueBox({
    
    valueBox_thin(
      euro(sales_before())
      , subtitle = "Sales before"
      #, icon = icon("money-bill")
      , width = 2
      , color = col_box_before
    )
  })
  
  output$sales_afterVB  <- renderValueBox({
    
    pct_diff <- scales::label_percent(accuracy = 0.1)(sales_after()/sales_before()-1)
    value =  paste0(euro(sales_after()),  " (", pct_diff, ")")
    
    valueBox_thin(
      value 
      , subtitle = "Sales after"
      #, icon = icon("money-bill")
      , width = 2
      , color = col_box_after
    )
  })
  
  output$sales_adj_afterVB  <- renderValueBox({
    # Adjusted sales by the 'ratio'
    pct_diff <- scales::label_percent(accuracy = 0.01)(sales_after_adj()/sales_before_adj()-1)
    #value =  paste0(euro(sales_after_adj()),  " (", pct_diff, ")")
    value =  pct_diff
    
    valueBox_thin(
      value 
      , subtitle = "Sales Difference After (Adjusted)"
      #, icon = icon("money-bill")
      , width = 2
      , color = col_box_after
    )
  })
  
  output$qty_beforeVB <- renderValueBox({
    
    valueBox_thin(
      scales::comma(qty_before())
      , subtitle = "Quantity before"
      #, icon = icon("diamond")
      , width = 2
      , color = col_box_before
    )
  })
  
  output$qty_afterVB <- renderValueBox({
    
    pct_diff <- scales::label_percent(accuracy = 0.01)(qty_after()/qty_before()-1)
    value =  paste0(scales::comma_format()(qty_after()),  " (", pct_diff, ")")
    
    valueBox_thin(
      value 
      , subtitle = "Quantity after"
      #, icon = icon("diamond")
      , width = 2
      , color = col_box_after
    )
  })
  
  output$qty_adj_afterVB <- renderValueBox({
    
    pct_diff <- scales::label_percent(accuracy = 0.01)(qty_after_adj()/qty_before_adj()-1)
    #value =  paste0(scales::comma_format()(qty_after()),  " (", pct_diff, ")")
    value =  pct_diff
    
    valueBox_thin(
      value 
      , subtitle = "Quantity Difference After (Adjusted)"
      #, icon = icon("diamond")
      , width = 2
      , color = col_box_after
    )
  })
  
  output$products_beforeVB <- renderValueBox({
    
    valueBox_thin(
      assort_size_before()
      , subtitle = "# Products before"
      , icon = icon("tally")
      , width = 2
      , color = col_box_before
    )
  })
  
  output$products_afterVB <- renderValueBox({
    
    pct_diff <- scales::label_percent(accuracy = 0.1)(assort_size_after()/assort_size_before()-1)
    value =  paste0(assort_size_after(),  " (", pct_diff, ")")
    
    valueBox_thin(
      value 
      , subtitle = "# Products after"
      , icon = icon("tally")
      , width = 2
      , color = col_box_after
    )
  })
  
  output$prodStores_beforeVB <- renderValueBox({
    
    valueBox_thin(
      prodStores_before()
      , subtitle = "#Products multiplied by #stores before"
      , icon = icon("tally")
      , width = 2
      , color = col_box_before
    )
  })
  
  output$prodStores_afterVB <- renderValueBox({
    
    pct_diff <- scales::label_percent(accuracy = 0.1)(prodStores_after()/prodStores_before()-1)
    value =  paste0(prodStores_after(),  " (", pct_diff, ")")
    
    valueBox_thin(
      value
      , subtitle = "#Products multiplied by #stores after"
      , icon = icon("tally")
      , width = 2
      , color = col_box_after
    )
  })
  
  # Downloads ---------------------------------------------------------------
  
  output$down_adjusted <- downloadHandler(
    filename = function(){
      paste("In_Outs","-Category_", input$category,"-Planogram_", input$store_id, ".xlsx", sep="")
    },
    content = function(file){
      
      newDt <- recreate_analysis_table(initial_data = analysis_table(),
                                       adjusted_quantities = adjusted_quantities(),
                                       vars_update =  vars_update,
                                       column_order = column_order(),
                                       store_level = rvalues$level
      )
      
      
      #  dictionary
      dictionary <-
        dictionary %>%
        select("Short name" =  col_name,
               "Full description" = full_description)
      
      
      #write_excel_csv(newDt, file)
      save_as_excel(data = newDt, 
                    dictionary  = dictionary,
                    filename  = file, 
                    vars_pct = vars_percent, 
                    vars_rnd0 = c(vars_round_0,vars_currency),
                    vars_rnd2 = vars_round_2,
                    vars_rnd3 = c(vars_round_3, vars_curr_rnd3),
                    dict_col_names = dict_col_names
      )
    }
  )
  
  output$down_subratios <- downloadHandler(
    filename = function(){
      paste("SubRatio-",input$category, ".csv", sep="")
    },
    content = function(file){
      write_excel_csv(subRatio(), file)
    }
  )
  
  output$down_dictionary <- downloadHandler(
    filename = function(){
      "Data-Dictionary.csv"
    },
    content = function(file){
      write_excel_csv(dictionary %>% 
                        select("Short name" =col_name, "Full description" =  full_description), file)
    }
  )
  
  # Filter the files -------------------------------------------------------
  
  # To get the filtering to work ok 
  # Break down the process -------------#
  
  facts_cat_level    <- reactive({
    
    if(input$cat_level == "ALL"){
      product_facts_temp
    } else {
      filter(product_facts_temp, Categ_col == input$cat_level)  
    }
    
  })
  
  observeEvent(facts_cat_level(), {
    
    choices <- categories_named[categories_named %in% unique(facts_cat_level()$Category)]
    updatePickerInput(session, "category", choices = choices)
    
  })
  
  facts_cat        <- reactive({
    
    req(input$category)
    
    product_facts_temp %>% 
      filter(
        Category == input$category,
        # Categ_col %in% input$cat_level
        #Store_col == input$store_level
      )  
  })
  
  observeEvent(facts_cat(), {
    
    choices <- unique(facts_cat()$Store_col)
    updateSelectInput(session, "store_level", choices = choices, selected = "Planogram")
  })
  
  facts_st_lvl     <- reactive({
    
    req(input$store_level)
    
    facts_cat() %>% 
      filter(
        #Category == input$category,
        #Categ_col %in% input$cat_level
        Store_col == input$store_level
      ) 
    
  })
  
  observeEvent(facts_st_lvl(), {
    
    storecodes <- unique(facts_st_lvl()$storecode)
    
    choices <- 
      stores_dim %>% 
      filter(storecode %in% storecodes) %>% 
      select(StoreName, storecode) %>% 
      deframe()
    
    shinyWidgets::updatePickerInput(session, "store_id", choices = choices)
    
  })
  
  
  store_product_facts <- reactive({
    
    req(facts_st_lvl())
    req(input$store_id)
    
    facts_st_lvl() %>% 
      filter(storecode == input$store_id)
    
    
  })
  
  observeEvent(store_product_facts(),{
    
    #the cols_show stays the same as before
    shinyWidgets::updatePickerInput(session, "vars_show", selected = dict_col_names)
  })
  
  fix_planograms_filtered <- reactive({filter(fix_planograms, Category == input$category)})
  
  observeEvent(input$category, {
    choices <- unique(fix_planograms_filtered()$Suggested_pln)
    updateSelectInput(session, "suggested_pln",choices = choices )
    
  })
  
  plano_mapping_filtered <- reactive({filter(plano_mapping, Category == input$category)})
  
  products_in_chain_filtered <- reactive({filter(products_in_chain, Category == input$category)})
  
  monthly_ratios_filtered <- reactive({
    
    filter(monthly_ratios,
           Category == input$category,
           Group == input$store_id
    )
  })
  
  status_9_check_filtered <- reactive({
    filter(status_9_check,
           Category == input$category
    )
  })
  
  output$status_9 <- renderDT({
    status_9_check_filtered() %>% 
      select(Productid, ProductName, Status, "RFM position" = RFM_POSITION ) %>% 
      datatable(
        options = list(
          paging = FALSE, scrollX = TRUE, scrollY = "300px"
        ),
        rownames = FALSE
      )
  })
  # -------------------------------------#
  
  chain_facts       <- reactive({
    
    req(input$category)
    
    chain_facts_temp %>% 
      filter(Category == input$category)
  })
  
  subRatio          <- reactive({
    
    req(input$category)
    subRatio_temp %>% 
      filter(Category == input$category) 
    
    
  })
  
  acting_sub        <- reactive({
    
    subRatio() %>% 
      count(Productid = Cross, name = "acting_sub")
  })
  
  full_products     <- reactive({
    req(chain_facts())
    distinct(chain_facts(), Productid)
  })
  
  chain_products    <- reactive({pull(full_products())})
  
  chain_ranks       <- reactive({
    req(chain_facts())
    chain_facts() %>%
      select(Productid, cat_rank)
    
  })
  
  n_products        <- reactive(nrow(chain_facts()))
  
  product_sub_table <- reactive({
    
    # TODO Check Category = 8219.It breaks. No Secondary products
    subRatio() %>%
      mutate(Cross = paste0(Cross, "-", CrossProdName)) %>% 
      group_by(Target) %>%
      # create the ranking
      mutate(rank = rank(-SubRatio)) %>%
      top_n(2, wt = SubRatio) %>%
      mutate(rank = if_else(rank == 1, "primary", "secondary")) %>%
      select(Target, Cross, rank) %>% 
      spread(rank, Cross) %>% 
      separate(primary, c("PrimarySub_code","PrimarySub_name"),sep = "-",extra = "merge") %>% 
      separate(secondary, c("SecondarySub_code","SecondarySub_name"),sep = "-",extra = "merge")
    
    
    
  })
  
}
# Run the application
shinyApp(ui = ui, server = server)
