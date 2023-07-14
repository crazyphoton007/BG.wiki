install.packages("here", repos = "https://cran.rstudio.com")
options(rlib_downstream_check = FALSE)

install.packages("reactable")
install.packages("here")
install.packages("htmltools")
install.packages("ellipsis")
library(ellipsis)
library(reactable)
library(here)
library(shiny)
library(tidyverse)
library(rlang)
library(stringr)
library(dplyr)
library(tidyr)
library(data.table)
library(tinytex)
packageVersion('ellipsis')

# may need to run
tinytex::install_tinytex()

library(rmarkdown)
library(knitr)

install.packages("reactable", repos = "https://cran.rstudio.com" )
library(reactable)

install.packages("aws.s3", repos = "https://cran.rstudio.com" )
library(aws.s3)

library(shiny)
library(DT)

###################
unify_column_name <- function(df, u_or_l = 'l', replacement_of_non_alnum = '_') {
  setnames(df, names(df), gsub("[^[:alnum:]]+", replacement_of_non_alnum, switch(u_or_l, 'l' = tolower(names(df)), 'u' = toupper(names(df)))))
}

get_latest <- function(fileName, app_dir) {
  targetBucket <- 'bay-breeding-np-nadit-635590664227'
  targetPath <- '/applications/R_SHINY/product_performance'
  
  savedObject <- paste0(app_dir, '/', fileName)
  targetObject <- paste0(targetPath, '/', fileName)
  h <- head_object(targetObject, bucket = targetBucket)
  
  last_modified <- unlist(list(attributes(h)[["last-modified"]]))
  
  timestampfile <- paste0(app_dir, '/', fileName, "_last_modified_", ".txt")
  
  if (file.exists(timestampfile)) {
    old_last_modified <- readLines(timestampfile)
  } else {
    old_last_modified <- ''
  }
  
  if (!identical(last_modified, old_last_modified)) {
    downloadedFile <- save_object(targetObject, bucket = targetBucket, file = savedObject)
    write(last_modified, file = timestampfile, ncolumns = 1, append = FALSE, sep = "")
  }
}

put_latest <- function(fileName, app_dir) {
  targetBucket <- 'bay-breeding-np-nadit-635590664227'
  targetPath <- '/applications/R_SHINY/product_performance'
  
  savedObject <- paste0(app_dir, '/', fileName)
  targetObject <- paste0(targetPath, '/', fileName)
  
  last_modified <- as.character(file.info(savedObject)$ctime)
  
  timestampfile <- paste0(app_dir, '/', fileName, "_last_modified_", ".txt")
  
  if (file.exists(timestampfile)) {
    old_last_modified <- readLines(timestampfile)
  } else {
    old_last_modified <- ''
  }
  
  if (!identical(last_modified, old_last_modified)) {
    
    retryCount <- 0
    uploadStatus <- FALSE
    
    while (retryCount < 5 & uploadStatus == FALSE) {
      uploadStatus <- put_object(file = savedObject,
                                 object = targetObject,
                                 bucket = targetBucket,
                                 headers = list(`x-amz-server-side-encryption` = 'AES256'))
      
      retryCount <- retryCount + 1
      write(last_modified, file = timestampfile, ncolumns = 1, append = FALSE, sep = "")
    }
  }
  
  if (uploadStatus == FALSE) {
    print(paste0("Upload problem"))
  }
}

options(scipen = 999)

curr_year_c <- format(Sys.time(), "%Y")
curr_year <- as.integer(curr_year_c)

top_dir <- here::here()

repo_dir <- '/repos/v_product_performance_report'
file_to_search_for_dir <- 'app.R'

app_dir <- ifelse(file.exists(paste0(top_dir, '/', file_to_search_for_dir)), top_dir,
                  ifelse(file.exists(paste0(top_dir, '/inst/app/', file_to_search_for_dir)), paste0(top_dir, '/inst/app'),
                         ifelse(file.exists(paste0(repo_dir, '/inst/app/', file_to_search_for_dir)), paste0(repo_dir, '/inst/app'), 'NOT_SURE_WHERE_IS_APP_DIR')
                  )
)

log_file <- paste0('V_GPP_USER_LOG.csv')
get_latest(log_file, app_dir)

put_latest(log_file, app_dir)
global_allowed_user_file <- 'V_GLOBAL_GPP_ALLOWED_USER.csv'
get_latest(global_allowed_user_file, app_dir)

gpp_file <- "velocity_product_performance_detail.txt"
get_latest(gpp_file, app_dir)

uom_file <- 'unit_conversion.txt'
get_latest(uom_file, app_dir)

product_trait_file <- 'GPP_PRODUCT_TRAIT.csv'
get_latest(product_trait_file, app_dir)

global_allowed_user_df_0 <- read.csv(paste0(app_dir, '/', global_allowed_user_file), na.strings = c(''), stringsAsFactors = FALSE) %>%
  dplyr::mutate(USER_ID = tolower(CW_USER)) %>%
  dplyr::select(USER_ID, BRAND, `ROLE TYPE`, `BUSINESS TYPE`, `FUNCTION`) %>%
  dplyr::distinct()

gpp_df <- read.csv(paste0(app_dir, '/', gpp_file), sep = '\t', na.strings = c(''), stringsAsFactors = FALSE) %>%
  dplyr::mutate(BRAND = tolower(BRAND),
                `PRODUCT EAN` = as.character(`PRODUCT EAN`)) %>%
  dplyr::left_join(global_allowed_user_df_0, by = 'BRAND') %>%
  dplyr::filter(!is.na(BRAND)) %>%
  dplyr::select(`PRODUCT EAN`, BRAND, USER_ID, `ROLE TYPE`, `BUSINESS TYPE`, `FUNCTION`)

uom_df <- read.csv(paste0(app_dir, '/', uom_file), na.strings = c(''), stringsAsFactors = FALSE) %>%
  dplyr::mutate(`PRODUCT EAN` = as.character(`PRODUCT EAN`))

product_trait_df <- read.csv(paste0(app_dir, '/', product_trait_file), na.strings = c(''), stringsAsFactors = FALSE) %>%
  dplyr::mutate(`PRODUCT EAN` = as.character(`PRODUCT EAN`))

###################

# UI
ui <- fluidPage(
  titlePanel("Product Performance Analysis"),
  sidebarLayout(
    sidebarPanel(
      selectInput("brand", "Select Brand:", choices = unique(gpp_df$BRAND)),
      selectInput("role", "Select Role Type:", choices = unique(gpp_df$`ROLE TYPE`)),
      selectInput("business", "Select Business Type:", choices = unique(gpp_df$`BUSINESS TYPE`)),
      selectInput("function", "Select Function:", choices = unique(gpp_df$`FUNCTION`)),
      br(),
      actionButton("submit", "Submit")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Summary", reactableOutput("summary_table")),
        tabPanel("Details", DTOutput("details_table"))
      )
    )
  )
)

# Server
server <- function(input, output) {
  filtered_data <- reactive({
    gpp_df %>%
      filter(
        BRAND == input$brand,
        `ROLE TYPE` == input$role,
        `BUSINESS TYPE` == input$business,
        `FUNCTION` == input$function
      )
  })
  
  output$summary_table <- renderReactable({
    reactable(filtered_data(), defaultColDefs = colDef(align = "center"))
  })
  
  output$details_table <- renderDT({
    filtered_data()
  })
}

# Run the app
shinyApp(ui, server)
