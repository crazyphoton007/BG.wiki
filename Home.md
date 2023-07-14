
# install.packages("here", repos = "https://cran.rstudio.com")
options(rlib_downstream_check = FALSE)

# install.packages("reactable")
# install.packages("here")
# install.packages("htmltools")
# install.packages("ellipsis")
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

# install.packages("reactable", repos = "https://cran.rstudio.com" )
library(reactable)
# install.packages("aws.s3", repos = "https://cran.rstudio.com" )
library(aws.s3)

library(shiny)
library(DT)


###################
unify_column_name <- function(df,u_or_l='l',replacement_of_non_alnum='_') {
    setnames(df,names(df),gsub("[^[:alnum:]]+",
                               replacement_of_non_alnum,
                               switch(u_or_l,'l'=tolower(names(df)),'u'=toupper(names(df))
                               )
    )
    )
}

get_latest <- function (fileName,app_dir) {
    
    targetBucket<-'bay-breeding-np-nadit-635590664227'
    targetPath <- '/applications/R_SHINY/product_performance'
    
    
    
    savedObject <- paste0(app_dir,'/',fileName)
    targetObject <- paste0(targetPath,'/',fileName)
    h<-head_object(targetObject, bucket = targetBucket)
    
    last_modified <- unlist(list(attributes(h)[["last-modified"]]))
    
    timestampfile <-paste0(app_dir,'/',fileName,"_last_modified_",".txt")
    
    if(file.exists(timestampfile)) {
        old_last_modified<-readLines(timestampfile)
    } else {
        old_last_modified<-''
    }
    
    if (! identical(last_modified,old_last_modified) ) {
        downloadedFile<-save_object(targetObject, bucket = targetBucket, file = savedObject)
        write(last_modified,file=timestampfile,ncolumns=1,append=FALSE,sep="")
    }
}


put_latest <- function (fileName,app_dir) {
    

    targetBucket<-'bay-breeding-np-nadit-635590664227'
    targetPath <- '/applications/R_SHINY/product_performance'
    
    savedObject <- paste0(app_dir,'/',fileName)
    targetObject <- paste0(targetPath,'/',fileName)
    
    last_modified <- as.character(file.info(savedObject)$ctime)
    
    timestampfile <-paste0(app_dir,'/',fileName,"_last_modified_",".txt")
    
    if(file.exists(timestampfile)) {
        old_last_modified<-readLines(timestampfile)
    } else {
        old_last_modified<-''
    }
    
    if (! identical(last_modified,old_last_modified) ) {

        retryCount<-0
        uploadStatus<-FALSE
        
        while ( retryCount < 5 & uploadStatus==FALSE) {
            uploadStatus<-put_object(file = savedObject,
                                     object = targetObject,
                                     bucket = targetBucket,
                                     headers = list(`x-amz-server-side-encryption` = 'AES256'))
            
            retryCount<-retryCount+1
            write(last_modified,file=timestampfile,ncolumns=1,append=FALSE,sep="")
        }
    }
    
    if (uploadStatus == FALSE) {
        print(paste0("Upload problem"))
    }
}




###################
options(scipen = 999)


curr_year_c <- format(Sys.time(),"%Y")
curr_year <- as.integer(curr_year_c)

top_dir <- here::here()

repo_dir <- '/repos/v_product_performance_report'
file_to_search_for_dir <- 'app.R'

app_dir <- ifelse(file.exists(paste0(top_dir,'/',file_to_search_for_dir)),top_dir,
                  ifelse(file.exists(paste0(top_dir,'/inst/app/',file_to_search_for_dir)),paste0(top_dir,'/inst/app'),
                         ifelse(file.exists(paste0(repo_dir,'/inst/app/',file_to_search_for_dir)),paste0(repo_dir,'/inst/app'),
                                'NOT_SURE_WHERE_IS_APP_DIR')
                  )
)

log_file <- paste0('V_GPP_USER_LOG.csv')
get_latest(log_file,app_dir)
# put_latest(log_file,app_dir)


global_allowed_user_file <- 'V_GLOBAL_GPP_ALLOWED_USER.csv'
get_latest(global_allowed_user_file,app_dir)


gpp_file <- "velocity_product_performance_detail.txt"
get_latest(gpp_file,app_dir)

uom_file <- 'unit_conversion.txt'
get_latest(uom_file,app_dir)

product_trait_file <- 'GPP_PRODUCT_TRAIT.csv'
get_latest(product_trait_file,app_dir)


global_allowed_user_df_0 <- read.csv(paste0(app_dir,'/',global_allowed_user_file),na.strings = c(''),stringsAsFactors = F) %>% 
    dplyr::mutate(USER_ID=tolower(CWID),EMAIL=tolower(EMAIL), USER_ID_V=paste0(USER_ID,'_v')) %>% 
    dplyr::select(REGION,USER_ID,EMAIL,USER_ID_V)  %>% 
    dplyr::distinct() # %>%


global_allowed_user_df <-
    rbind(global_allowed_user_df_0,
          global_allowed_user_df_0 %>%
              dplyr::mutate(USER_ID='nobody',EMAIL='nobody@bayer.com',USER_ID_V='nobody_v')  %>%
              dplyr::distinct() %>% 
              dplyr::filter(REGION %in% c('EU','NA')) # not working due to final_choice_df, fixed now, working OK
          # dplyr::filter(REGION %in% c('EU','N_A')) # not working due to final_choice_df, fixed now, working OK
    ) %>% 
    dplyr::distinct()


unit_df <- fread(paste0(app_dir,'/',uom_file),na.strings = c(''))
product_trait_df <- fread(paste0(app_dir,'/',product_trait_file),na.strings = c('','#N/A'))



in_df_0 <- fread(paste0(app_dir,'/',gpp_file)
                 , na.strings = c('')
)[!(product_name %chin% c('NO-DATA')),
  ][,`:=`(rm=ifelse(is.na(product_rm),NA,product_rm)
          # ,stage=crop_material_stage
          ,crop=crops
          ,product=product_name
          ,region=ifelse(is.na(region),'NA',region)
          ,trait=questioncode
          ,num_value=v_trait
  ),
  ][,planting_year:=as.character(planting_year),
    ]

unify_column_name(in_df_0,'u')

in_df <- merge(in_df_0,
               product_trait_df,
               by=c('REGION','CROP','PRODUCT'),all.x=T)[
                   ]




# choice_column_v <- c('CROP','SEASON','EXPSTG','REGION','CM_TRAIT','COUNTRY','STATE','COUNTY','CITY','ORIGINATOR','GROWER','LOCID','RM','BRAND_NAME') #,'PRODUCT') # SET_RM
choice_column_v <- c('CROP','PLANTING_YEAR','SEASON','STAGE','REGION','CM_TRAIT','COUNTRY','STATE','COUNTY','OWNERS','HOMESITE_NAME','FIELD_NAME','RM','BRAND_NAME') #,'PRODUCT') # SET_RM
# need to modify line with output$x if modified


choice_df <- in_df[,..choice_column_v]

setkey(choice_df)
choice_df <- unique(choice_df)

default_crop <- 'Wheat'

default_season_0 <- in_df[CROP==default_crop,c('CROP','PLANTING_YEAR','SEASON')
                          ]
setkey(default_season_0)
default_season <- default_season_0[order(-PLANTING_YEAR,-SEASON)
                                   ][1,SEASON]

# please note default_season depends on the regions a user is able to view, thus
# it i snot used any more

default_region <- 'NA'
default_country <- 'USA'


nodename <- gsub("-","_",Sys.info()[['nodename']])


ui <- fluidPage(title="Prod_Perf",
                
                tags$style(type="text/css",
                           ".shiny-output-error { visibility: hidden; }",
                           ".shiny-output-error:before { visibility: hidden; }"
                ),
                
                
                tabsetPanel(id='inTabSet',
                            tabPanel("Select_Data",
                                     textOutput("user"),
                                     DT::dataTableOutput("x"),
                                     actionButton('submit_selectedData', 'Show selected data')
                            ),
                            tabPanel("Output_Data",
                                     DT::dataTableOutput('y'),
                                     # reactableOutput("y1"),
                                     #verbatimTextOutput("selected"),
                                     # reactableOutput("table1")
                                     #tableOutput("y2"),
                                     
                                     # textInput("sort_columns","Columns to sort by","GROWER,LOCID,STATE,COUNTY,PRODUCT,RM,REP,MST_BE,TWT_BE,desc(YLD_BE)"),
                                     # textInput("sort_columns","Columns to sort by","desc(YLD_BE),MST_BE,TWT_BE,PRODUCT,RM"),
                                     selectizeInput("st_columns","Columns to sort by",c("desc(STAGE)","desc(HOMESITE_NAME)","desc(FIELD_NAME)","desc(PRODUCT)","desc(REP)","desc(RM)",
                                                                                        "desc(GYLD_BE)","desc(LYLD_BE)","desc(SDCYLD_BE)",
                                                                                        "desc(MST)","desc(TWT)","desc(YLD)",
                                                                                        "STAGE","HOMESITE_NAME","FIELD_NAME","PRODUCT","REP","RM",
                                                                                        "GYLD_BE","LYLD_BE","SDCYLD_BE",
                                                                                        "MST","TWT","YLD"),multiple=TRUE),
                                     textInput("min_rep","Minimum rep","1"),
                                     uiOutput("downloadData") #,
                                     # downloadButton("download_csv", "Download CSV")
                            ),
                            tabPanel("Usage_Log",
                                     DT::dataTableOutput("usage_log")
                            ),
                            tabPanel("Help", 
                                     # mainPanel((""),
                                     includeHTML("helpFile.html")
                                     # ) 
                                     
                            )
                )
)


server <- function(input, output, session) {
    
    # Monsanto server
    userMonsanto<-reactive({
        user1<-ifelse(is.null(session$user),'nobody',tolower(session$user))
        print(paste('HERE1',user1))
        user1
    })
    
    
    # Amazon AWS environment
    userAmazon<-reactive({
        query <- parseQueryString(session$clientData$url_search)
        user2 <- ifelse(is.null(query$user),'nobody',tolower(query$user))
        print(paste('HERE2',user2))
        user2
        
    })
    
    curUser <- reactive ({
        if(userMonsanto() == 'nobody') {
            if(userAmazon() == 'nobody') {
                uid = 'nobody'
            } else {
                uid = userAmazon()
            }
        } else {
            uid = userMonsanto()
        }
        print(paste('HERE:',uid))
        uid
    })
    
    
    

    # show the rows of the column REGION, could be expanded to include other columns for finer control if needed
    allowedToView_df <- reactive({
        thisUser <- curUser()
        # thisUser <- 'nobody'
        # thisUser <- 'xxli4_v'
        viewUser<- global_allowed_user_df %>%
            dplyr::filter( (EMAIL==thisUser) | (USER_ID==thisUser) | (USER_ID_V==thisUser) ) %>% 
            # dplyr::filter( (USER_ID=='nobody') | (USER_ID_V=='nobody_v') ) %>% 
            dplyr::select(-c(USER_ID,USER_ID_V,EMAIL)) 
        return(viewUser)
    })
    
    
    
    output$user <- renderText({
        # fwrite(data.frame(USER='nobody',TIME=format(Sys.time(), "%Y%m%d%H%M%S")), paste0(app_dir,'/',log_file),append=T)
        get_latest(log_file,app_dir)
        fwrite(data.frame(USER=curUser(),NODE=nodename,DATE_TIME=format(Sys.time(), "%Y%m%d%H%M%S"),DOWNLOAD=NA), paste0(app_dir,'/',log_file),append=T)
        put_latest(log_file,app_dir)
        
        paste0("welcome ",curUser())
    })


    
    final_choice_df <- reactive({
        user_df <- allowedToView_df()
        f_choice_df_0 <- merge(choice_df, 
                               user_df,
                               by=c('REGION')
        )[,..choice_column_v
          ]
        setkey(f_choice_df_0)
        f_choice_df <- unique(f_choice_df_0)
        


        f_choice_df
    })
    
    
    # output$x <- renderDT({if (allowedToView()) {  
    output$x <- renderDT({ if (1==1) {  
        
        ff_choice_df <- final_choice_df()
        # ff_choice_df <- f_choice_df
        
        dt <- DT::datatable(
            # final_choice_df(),
            ff_choice_df[,SEASON:=factor(ff_choice_df$SEASON,levels=sort(unique(ff_choice_df$SEASON),decreasing=T))
                         # ][,PLANTING_YEAR:=factor(ff_choice_df$PLANTING_YEAR,levels=sort(unique(ff_choice_df$PLANTING_YEAR),decreasing=T))
                           ],
            # choice_df,
            #colnames = c('model' = 1),
            filter = list(position = 'top', clear = FALSE),
            options = list(
                pageLength = 5,
                # search = list(regex = TRUE, caseInsensitive = FALSE, search = 'M[ae]'),
                searchCols = list(
                    NULL,
                    list(search = default_crop),
                    list(search = curr_year_c),
                    # list(search = default_season),
                    NULL,
                    # list(search = default_region),
                    NULL,
                    #list(search = default_country),
                    NULL,
                    NULL, NULL, NULL, NULL,NULL,NULL,
                    NULL,NULL
                    # list(search = '["automatic"]')
                )
            )
        )
    }}, server=TRUE)
    
    
    # only allow this reactive to be updated when the button is pressed
    y_data <- eventReactive(input$submit_selectedData, {

        this_choice_df <- final_choice_df()
        
        if (! is.null(input$x_rows_selected)) {
            this_choice_df[input$x_rows_selected, ]
        } else if(! is.null(input$x_rows_all)){
            this_choice_df[input$x_rows_all, ]
        }else {
            return(NULL)
        }
    })
    

    st_column <- reactive({
        input$st_columns %>% 
            str_replace_all(",", ";") %>% 
            rlang::parse_exprs()
    })
    
    minimum_rep <- reactive({
        as.numeric(input$min_rep)
    })
    
    z_data_0 <- reactive ({

        y <- y_data()[,SEASON:=as.character(SEASON)]  
        setkey(y)
        # key(y)
        setkey(in_df)
        
        selected_crop <- y$CROP[1]
        

        # use REP of YLD_BE for all trait, of the traits, YLD_BE is sorted to be the first row
        df0 <- merge(y,in_df)[,c('HOMESITE_NAME','FIELD_NAME','STATE','COUNTY','TRAIT','PRODUCT','RM','NUM_VALUE','BRAND_NAME')
                              ][,
                                `:=`(ENTRY_MEAN1=round(mean(NUM_VALUE,na.rm=TRUE),2),REP=.N, IDX=1:.N),
                                # by=c('GROWER','LOCID','EXPSTG','STATE','COUNTY','TRAIT','PRODUCT','RM')
                                by=c('HOMESITE_NAME','FIELD_NAME','STATE','COUNTY','TRAIT','PRODUCT','RM','BRAND_NAME')
                                ][IDX==1,
                                  ][order(HOMESITE_NAME,FIELD_NAME,STATE,COUNTY,PRODUCT,RM,BRAND_NAME,-TRAIT)
                                    # -TRAIT, result in YLD,TSW,MST to ensure the first is for YLD, to get YLD REP
                                    ][,
                                      YIELD_REP:=first(REP),.(HOMESITE_NAME,FIELD_NAME,STATE,COUNTY,PRODUCT,RM,BRAND_NAME)
                                      ][,REP:=YIELD_REP,
                                        ][,-c('NUM_VALUE','IDX','YIELD_REP')
                                          ]
        

        
        df1<-data.table::dcast.data.table(df0,
                                          # GROWER+LOCID+EXPSTG+STATE+COUNTY+PRODUCT+RM+REP ~ TRAIT,
                                          ## GROWER+LOCID+STATE+COUNTY+PRODUCT+RM+REP ~ TRAIT,
                                          HOMESITE_NAME+FIELD_NAME+STATE+COUNTY+PRODUCT+RM+REP+BRAND_NAME ~ TRAIT,
                                          value.var=list('ENTRY_MEAN1') 
        )
        

        df<-df1
        

        if (selected_crop %in% c('Corn','Soybeans')) {
            
            # if MST_BE, TWT_BE, and YLD_BE are always required even if there is no data
            if (! ('MST_BE' %in% names(df))) {
                # df <- df %>% dplyr::mutate(MST_BE=NA)
                df <- df[,MST_BE:=NA]
            }
            if (! ('TWT_BE' %in% names(df))) {
                # df <- df %>% dplyr::mutate(TWT_BE=NA)
                df <- df[,TWT_BE:=NA]
            }
        }
        
        if (selected_crop %in% c('Cotton')) {
            
            # if MST_BE, TWT_BE, and YLD_BE are always required even if there is no data
            if (! ('LP' %in% names(df))) {
                df <- df[,LP:=NA]
            }
            if (! ('LYLD_BE' %in% names(df))) {
              df <- df[,LYLD_BE:=NA]
            }
            if (! ('SDCYLD_BE' %in% names(df))) {
                df <- df[,SDCYLD_BE:=NA]
            }
        }
        
        
        if (selected_crop %in% c('Wheat')) {
          
          # if MST_BE, TWT_BE, and YLD_BE are always required even if there is no data
          if (! ('GYLD_BE' %in% names(df))) {
            df <- df[,GYLD_BE:=NA]
          }
          if (! ('MST' %in% names(df))) {
            df <- df[,MST:=NA]
          }
          if (! ('TWT_BE' %in% names(df))) {
            df <- df[,TWT_BE:=NA]
          }
          
        }
        
        if (selected_crop %in% c('OSR-Canola')) {
          
          # if MST_BE, TWT_BE, and YLD_BE are always required even if there is no data
          if (! ('GYLD_BE' %in% names(df))) {
            df <- df[,GYLD_BE:=NA]
          }
          if (! ('MST_BE' %in% names(df))) {
            df <- df[,MST_BE:=NA]
          }
          if (! ('TWT' %in% names(df))) {
            df <- df[,TWT:=NA]
          }
          
        }
        

        df
    })
    
    z_data <- reactive ({
        v_column <- st_column()
        v_rep <- minimum_rep()
        
        zdf0 <- z_data_0() #%>% # as_tibble() %>%
        
        if (('MST_BE' %in% names(zdf0)) && ('TWT_BE' %in% names(zdf0))) {
            zdf <- zdf0 %>% 
                # dplyr::select(GROWER,LOCID,EXPSTG,STATE,COUNTY,PRODUCT,RM,REP,MST_BE,TWT_BE,YLD_BE) %>%
                ## dplyr::select(GROWER,LOCID,STATE,COUNTY,PRODUCT,RM,REP,MST_BE,TWT_BE,YLD_BE) %>%
                dplyr::select(HOMESITE_NAME,FIELD_NAME,STATE,COUNTY,PRODUCT,RM,REP,BRAND_NAME,MST_BE,TWT_BE,YLD_BE) %>%
                dplyr::filter(REP > v_rep | REP == v_rep ) %>%
                dplyr::arrange(!!!v_column)
        }
        

        # Cotton
        if (('LP' %in% names(zdf0)) && ('LYLD_BE' %in% names(zdf0)) && ('SDCYLD_BE' %in% names(zdf0))) {
            zdf <- zdf0 %>% 
                # dplyr::select(GROWER,LOCID,EXPSTG,STATE,COUNTY,PRODUCT,RM,REP,MST_BE,TWT_BE,YLD_BE) %>%
                ## dplyr::select(GROWER,LOCID,STATE,COUNTY,PRODUCT,RM,REP,LP,TSCYD_BE,YLD_BE) %>%
                dplyr::select(HOMESITE_NAME,FIELD_NAME,STATE,COUNTY,PRODUCT,RM,REP,BRAND_NAME,LP,LYLD_BE,SDCYLD_BE) %>%
                dplyr::filter(REP > v_rep | REP == v_rep ) %>%
                dplyr::arrange(!!!v_column)
        }
        
        # Wheat, may need to rename trait in mutate
        if (('GYLD_BE' %in% names(zdf0)) && ('TWT_BE' %in% names(zdf0)) && ('MST' %in% names(zdf0))) {
          zdf <- zdf0 %>% 
            # dplyr::select(GROWER,LOCID,EXPSTG,STATE,COUNTY,PRODUCT,RM,REP,MST_BE,TWT_BE,YLD_BE) %>%
            ## dplyr::select(GROWER,LOCID,STATE,COUNTY,PRODUCT,RM,REP,LP,TSCYD_BE,YLD_BE) %>%
            dplyr::mutate(TWT=TWT_BE,MST=MST,YLD=GYLD_BE) %>% 
            dplyr::select(HOMESITE_NAME,FIELD_NAME,STATE,COUNTY,PRODUCT,RM,REP,BRAND_NAME,TWT,MST,YLD) %>%
            dplyr::filter(REP > v_rep | REP == v_rep ) %>%
            dplyr::arrange(!!!v_column)
        }
        
        # OSR-Canola, may need to rename trait in mutate
        if (('GYLD_BE' %in% names(zdf0)) && ('TWT' %in% names(zdf0)) && ('MST_BE' %in% names(zdf0))) {
          zdf <- zdf0 %>% 
            # dplyr::select(GROWER,LOCID,EXPSTG,STATE,COUNTY,PRODUCT,RM,REP,MST_BE,TWT_BE,YLD_BE) %>%
            ## dplyr::select(GROWER,LOCID,STATE,COUNTY,PRODUCT,RM,REP,LP,TSCYD_BE,YLD_BE) %>%
            dplyr::mutate(TWT=TWT,MST=MST_BE,YLD=GYLD_BE) %>% 
            dplyr::select(HOMESITE_NAME,FIELD_NAME,STATE,COUNTY,PRODUCT,RM,REP,BRAND_NAME,TWT,MST,YLD) %>%
            dplyr::filter(REP > v_rep | REP == v_rep ) %>%
            dplyr::arrange(!!!v_column)
        }
        
        zdf
        

    })
    
    is_there_only_one_grower <- reactive ({
        
        ## num_grower<-zdf %>% dplyr::select(GROWER) %>% dplyr::distinct() %>% nrow()
        
        num_grower<-z_data() %>% dplyr::select(HOMESITE_NAME) %>% 
            dplyr::distinct() %>% 
            nrow()
        if (num_grower == 1) {
            return(TRUE)
        } else {
            return(FALSE)
        }
    })
    
    is_there_only_one_brand <- reactive ({
        
        ## num_brand<-zdf %>% dplyr::select(BRAND_NAME) %>% dplyr::distinct() %>% nrow()
        
        num_brand<-z_data() %>% dplyr::select(BRAND_NAME) %>% 
            dplyr::distinct() %>% 
            nrow()
        if (num_brand == 1) {
            return(TRUE)
        } else {
            return(FALSE)
        }
    })
    
    
    output$downloadData <- renderUI({
        req(input$submit_selectedData, is_there_only_one_grower(), is_there_only_one_brand() )
        downloadButton("download_pdf", "Download PDF")
    })
    
    
    output$y <- DT::renderDataTable({
        req(y_data())
        
        # z_data <- inner_join(y_data(),in_df)
        
        DT::datatable(z_data() # y_data(),
        )
        
        
    })
    
    output$y1 <- renderReactable({
        req(y_data())
        reactable(z_data(), selection = "multiple", selectionId = "selected", striped = T, onClick = "select")
    })
    
    
    selectedData <- reactive ({
        z <- z_data()
        z[input$selected, ]
    })
    
    output$y2 <- renderTable({
        selectedData()
    })
    

    output$usage_log <- renderDataTable({
        get_latest(log_file,app_dir)
        log_df <- fread(paste0(app_dir,'/',log_file),colClasses='character',na.strings = c('',NA,'NA'))
        
        sum_df <- inner_join(
            log_df %>% dplyr::filter(is.na(DOWNLOAD)) %>% 
                dplyr::group_by(USER) %>%
                dplyr::arrange(USER,desc(DATE_TIME)) %>% 
                dplyr::mutate(TOTAL_LOGIN=n(),LAST_LOGIN=DATE_TIME,RN=row_number()) %>% 
                dplyr::filter(RN==1) %>% 
                dplyr::select(-c(DATE_TIME,NODE,DOWNLOAD,RN)),
            
            log_df %>% dplyr::filter(! is.na(DOWNLOAD)) %>% 
                dplyr::group_by(USER) %>%
                dplyr::arrange(USER,desc(DATE_TIME)) %>% 
                dplyr::mutate(TOTAL_DOWNLOAD=n(),LAST_DOWNLOAD=DATE_TIME,RN=row_number()) %>% 
                dplyr::filter(RN==1) %>% 
                dplyr::select(-c(DATE_TIME,NODE,DOWNLOAD,RN))
        ) %>% dplyr::filter(!(USER=='nobody')) %>% 
            dplyr::arrange(USER)
        
        
        sum_df 
        
    })
    
    
    
    observeEvent(input$submit_selectedData, {updateTabsetPanel(session,'inTabSet',selected="Output_Data")})
    
    saved_file <- reactive({
        req(z_data())
        # req(selectedData())
        

        tmp_f <- paste0('selected_data_',format(Sys.time(), "%Y%m%d%H%M%S"),'_',sample(1000:9000,1))
        tmp_data_file <- file.path(tempdir(), tmp_f)
        
        # fwrite(df1,tmp_data_file,row.names=F,quote=F,sep="\t")
        write.table(z_data(),tmp_data_file,row.names=F,quote=F,sep="\t")
        # write.table(selectedData(),tmp_data_file,row.names=F,quote=F,sep="\t")
        
        get_latest(log_file,app_dir)
        fwrite(data.frame(USER=curUser(),NODE=nodename,DATE_TIME=format(Sys.time(), "%Y%m%d%H%M%S"),DOWNLOAD=tmp_f), paste0(app_dir,'/',log_file),append=T)
        put_latest(log_file,app_dir)
        
        tmp_data_file
    })
    
    
    output$download_pdf <- downloadHandler(
        
        

        filename = function() {
            # paste("data-", Sys.Date(), ".csv", sep="")
            grower_count <- z_data() %>% dplyr::select(HOMESITE_NAME) %>% dplyr::distinct() %>% nrow()
            
            if ( grower_count == 1 ) {
                paste("performance_", gsub("^.*selected_","",saved_file()), ".pdf", sep="")
            } else {
                paste("do_not_distribute_performance_", gsub("^.*selected_","",saved_file()), ".pdf", sep="")
            }
        },
        
        content = function(file) {
            tempReport <- file.path(tempdir(), "report.Rmd")
            file.copy("report1.Rmd", tempReport, overwrite = TRUE)
            
            tempLogo <- file.path(tempdir(), "bayer_logo.png")
            file.copy("bayer_logo.png", tempLogo, overwrite = TRUE)
            
            
            
            # Set up parameters to pass to Rmd document
            params <- list(n = 1 ,x=saved_file())
            
            rmarkdown::render(tempReport, output_file = file,
                              params = params,
                              envir = new.env(parent = globalenv())
            )
        }
    )

    
}


shinyApp(ui, server)
