
# shiny app ---------------------------------------------------------------

# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

# Load required libraries
library(shiny)
library(rmarkdown)
library(markdown)
library(tidyverse)
library(ODataQuery)
library(shinyWidgets)
library(shinyjs)
library(shinyalert)
library(shinythemes)

# Get lookup tables
service <- ODataQuery$new("https://xmart-api-public.who.int/DEX_CMS")
whs2025_data <- service$path("WHS2025_DATADOWNLOAD")$retrieve()$value
indicator_table <- whs2025_data %>% 
  distinct(IndicatorName, IndicatorCode)

country_table <- ghost::gho_dimension_values("COUNTRY")

# remove missing locations
missing_locs <- c('ABW','AIA','AND','ANT530','ANT532','ASM','BMU','CHI','COK','CSK200','CUW','CYM',
                  'DDR278','DEU280','DEU284','DMA','FLK','FRO','GIB','GLP','GLP312','GRL','GUF','GUM',
                  'HKG','IMN','IND975','KIR984','KNA','LIE','MAC','MCO','ME1','MHL','MNP','MSR',
                  'MTQ','MYT','NCL','NIU','NRU','PLW','PRI','PSE','PYF','REU','SCG891','SDF',
                  'SDN736','SHN','SMR','SPM','SUN810','SXM','TCA','TKL','TUV','VGB','VIR','VNM977',
                  'WLF','XKX','YEM886','YUG890','YUG891')
country_table <- country_table %>% filter(!Code %in% missing_locs)
afro <- test <- country_table %>% filter(ParentTitle=="Africa") %>% pull(Title)


# UI part
ui <- fluidPage(
  includeCSS("www/app_theme.css"),
  
  fluidRow(
    column(
      width = 1
    ),
    
    column(
      width = 10,
      style="background-color: #C8D9E8;",
      
      fluidRow(
        div("Generate country profile", style="font-size:25px;font-weight:bold;background-color: #00205C;color: white;padding:0.2in")
        ),
      
      fluidRow(
        column(
          width = 3,
          br(),
          virtualSelectInput("country", div("Select country:", style="font-size:18px;font-weight:bold;"), 
                             choices = country_table$Title, search = TRUE, multiple = FALSE)
        ),
        column(
          width = 3,
          br(),
          sliderInput("year", div("Select year range:", style="font-size:18px;font-weight:bold;"),
                      min = 2000, max = 2021, value = c(2000, 2021), sep = ""),
        )
      ),
      
      hr(),
      
      fluidRow(
        div("Select Graphs", style="font-size:18px;font-weight:bold;padding-left:0.2in")
        ),

      fluidRow(
        style = "padding:0.2in",
        column(
          width = 3,
          br(),
          div("Death and DALYs:", style="font-size:16px;font-weight:bold;"),
          br(),
          checkboxInput("include_treemap", "Treemap of total deaths for feature year and comparison year", value = T),
          checkboxInput("include_treemap_reg", "Treemap of total deaths in WHO region for feature and comparison year", value = F),
          checkboxInput("include_treemap_global", "Treemap of total deaths, global, for feature and comparison year", value = F),
          checkboxInput("include_arrow_deaths", "Arrow diagram of deaths", value = T),
          checkboxInput("include_arrow_dalys", "Arrow diagram of DALYs", value = F),
          checkboxInput("include_heatmap_deaths", "Heatmap of deaths", value = F),
          checkboxInput("include_heatmap_dalys", "Heatmap of DALYs", value = F),
          checkboxInput("include_barchart_fraction", "Barchart of percent of total deaths", value = F),
          checkboxInput("include_barchart_rate", "Barchart of death rate", value = F),
          checkboxInput("include_barchart_count", "Barchart of count of deaths", value = F),
          checkboxInput("include_pyramid_deaths", "Pyramid plot of deaths", value = T),
          checkboxInput("include_pyramid_dalys", "Pyramid plot of DALYs", value = F)
        ),
        column(
          width = 3,
          br(),
          div("Triple Billions:", style="font-size:16px;font-weight:bold;"),
          br(),
          checkboxInput("include_sdg_table", "Triple Billions indicator progress, 2018-2030", value = T),
          checkboxInput("include_donut_uhc", "UHC tracer indicator progress, 2018-2030", value = T),
          br(),
          br(),
          br(),
          div("World Heath Statistics indicators to map:", style="font-size:16px;font-weight:bold;"),
          br(),
          virtualSelectInput("map_indicator_1", "Indicator 1:", 
                             choices = c("None", 
                                         indicator_table$IndicatorName),
                             selected = "UHC: Service coverage index", search = TRUE, multiple = FALSE),
          virtualSelectInput("map_indicator_2", "Indicator 2:", 
                             choices = c("None",
                                         indicator_table$IndicatorName),
                             selected = "Life expectancy at birth (years)", search = TRUE, multiple = FALSE),
          virtualSelectInput("map_indicator_3", "Indicator 3:", 
                             choices = c("None", 
                                         indicator_table$IndicatorName),
                             selected = "Tuberculosis incidence (per 100 000 population)", search = TRUE, multiple = FALSE)
        ),
        column(
          width = 3,
          br(),
          div("Maternal Mortality:", style="font-size:16px;font-weight:bold;"),
          br(),
          checkboxInput("include_mmr_barchart", "Barchart of change in MMR since 2000 by country, region and global", value = T),
          checkboxInput("include_mmr_maps", "Region map of latest MMR data and number of years to reach SDG target for MMR", value = T),
          checkboxInput("include_mmr_forecast", "Estimates and potential trajectories of MMR from latest data to 2030", value = T),
          checkboxInput("include_mmr_annual", "Scaterplot of annualized rate of change MMR", value = T),
          br(),
          div("*The following are only applicable to African Region countries:", style="font-size:14px;"),
          checkboxInput("include_mmr", "Table of estimates of maternal mortality indicators", value = F),
          checkboxInput("include_rmnch", "Maps of sub-national estimates of RMNCH", value = F)
        ),
      ),
      br(),
      hr(),
      
      fluidRow(
        br(),
        br(),
        column(width = 1),
        column(width = 10,
               downloadButton("download_button", "Download Report", class = "btn-lg btn-block")
               ),
        column(width = 1)
        ),
      tags$head(
        tags$style(
          HTML(".shiny-notification {
             position:fixed;
             bottom: calc(30%);
             right: calc(10%);
             width: 700px;
             }
             "
          )
        )
      ),
      br(),
      br(),
      br(),
      fluidRow(
        div("Data source: Global Health Observatory and Global Health Estimates, 2024.", 
            style="font-size:14px; color:white; background-color:#00205C; padding:0.2in")
        )
      
    ),
    column(
      width = 1
    )
  )

  # titlePanel("Generate country profile"),
  

)

server <- function(input, output) {
  
  reactive_filename_v1 <- reactive({
    country_iso <- country_table %>% filter(Title == input$country) %>% pull(Code)
    paste0("country-report-", country_iso, ".pdf")
  })
  
  output$download_button <- downloadHandler(
    filename = function() {
      reactive_filename_v1()
    },
    content = function(file) {
      
      params <- list(
        country = input$country,
        country_iso = country_table %>% filter(Title == input$country) %>% pull(Code),
        year = input$year[2],
        comp_year = input$year[1],
        data_filepath_tracers = "input/SDG381.csv",
        dict_filepath_tracers = "input/SDG381_data_dictionary_2023.csv",
        whs2025_data = whs2025_data,
        data_rmnch_filepath = "input/rmnch/map_estimates_rmnch_all_scaled_update.shp",
        poly_filepath = "shapefiles/MapTemplate_generalized_2013/Shapefiles/",
        map_indicator_1 = indicator_table %>% filter(IndicatorName == input$map_indicator_1) %>% pull(IndicatorCode),
        map_indicator_2 = indicator_table %>% filter(IndicatorName == input$map_indicator_2) %>% pull(IndicatorCode),
        map_indicator_3 = indicator_table %>% filter(IndicatorName == input$map_indicator_3) %>% pull(IndicatorCode),
        textbox_text = input$textbox_text,
        include_treemap = input$include_treemap,
        include_treemap_reg = input$include_treemap_reg,
        include_treemap_global = input$include_treemap_global,
        include_sdg_table = input$include_sdg_table,
        include_donut_uhc = input$include_donut_uhc,
        include_arrow_deaths = input$include_arrow_deaths,
        include_arrow_dalys = input$include_arrow_dalys,
        include_heatmap_deaths = input$include_heatmap_deaths,
        include_heatmap_dalys = input$include_heatmap_dalys,
        include_barchart_fraction = input$include_barchart_fraction,
        include_barchart_rate = input$include_barchart_rate,
        include_barchart_count = input$include_barchart_count,
        include_pyramid_deaths = input$include_pyramid_deaths,
        include_pyramid_dalys = input$include_pyramid_dalys,
        include_uhc_table = input$include_uhc_table,
        include_mmr = input$include_mmr,
        include_mmr_forecast = input$include_mmr_forecast,
        include_mmr_maps = input$include_mmr_maps,
        include_mmr_barchart = input$include_mmr_barchart,
        include_mmr_annual = input$include_mmr_annual,
        include_rmnch = input$include_rmnch
      )
      
      # id <- showNotification(
      #   "Rendering General report...", 
      #   duration = NULL, 
      #   closeButton = FALSE
      # )
      
      # on.exit(removeNotification(id), add = TRUE)
      
      withProgress(
        message = 'Report production in progress',
        detail = 'This may take a while...', value = 0, max = 8,
        rmarkdown::render("country-report.Rmd", 
                          output_file = file,
                          params = params,
                          envir = new.env(parent = globalenv())
      )
      )
    }
  )
  
  # reactive_filename_mmr <- reactive({
  #   country_iso <- country_table %>% filter(Title == input$country) %>% pull(Code)
  #   paste0("who-country-report-", country_iso, "_mmr.pdf")
  # })
  # 
  # output$download_button_mmr <- downloadHandler(
  #   filename = function() {
  #     reactive_filename_mmr()
  #   },
  #   content = function(file) {
  #     params <- list(
  #       country = input$country,
  #       country_iso = country_table %>% filter(Title == input$country) %>% pull(Code),
  #       year = input$year,
  #       comp_year = input$comp_year,
  #       data_filepath = "input/data_2021.csv",
  #       data_filepath_comp_year = "input/data_2000.csv",
  #       data_filepath_all_age_by_sex = "input/data_by_sex.csv",
  #       data_rmnch_filepath = "input/rmnch/map_estimates_rmnch_all_scaled_update.shp",
  #       data_mmr_filepath = "input/mmr.csv",
  #       poly_filepath = "shapefiles/MapTemplate_generalized_2013/Shapefiles/",
  #       data_mmr_region_filepath = "input/mmr_region.csv",
  #       data_2000_filepath = "input/deaths_2000.csv",
  #       data_mmr_forecast_filepath = "input/mmr_forecast.csv",
  #       data_le_filepath = "input/ghole.csv"
  #     )
  #     
  #     id <- showNotification(
  #       "Rendering MMR report...", 
  #       duration = NULL, 
  #       closeButton = FALSE
  #     )
  #     on.exit(removeNotification(id), add = TRUE)
  #     
  #     rmarkdown::render("country-report-mh.Rmd", 
  #                       output_file = file,
  #                       params = params,
  #                       envir = new.env(parent = globalenv())
  #     )
  #   }
  # )
}

# Run the Shiny app
shinyApp(ui, server)


