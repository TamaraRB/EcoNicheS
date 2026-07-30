#This is a Shiny web application. You can run the application by clicking the 'Run App' button above.

#Find out more about building applications with Shiny here:

#http://shiny.rstudio.com/


# Raise the maximum upload size Shiny will accept for file inputs (fileInput) to ~80 GB
# (80000 MiB). Without this, Shiny's default 5 MB limit would reject the raster/shapefile
# uploads used throughout the app (environmental layers, species occurrence files, etc.).
options(shiny.maxRequestSize = 80000*1024^2)

# ---- Package dependencies -------------------------------------------------
# Everything the app needs is loaded here up front: spatial/raster handling (terra, sf, sp,
# raster, geodata), niche-modeling engines (biomod2, dismo, ENMTools, ntbox, MIAmaxent,
# usdm, earth, xgboost, gam, spatstat.*), occurrence data access/cleaning (rgbif, rvertnet,
# CoordinateCleaner, spThin, countrycode), the Shiny UI stack (shiny, shinydashboard,
# shinyjs, shinyBS, leaflet/leaflet.extras, DT), plotting/reporting (ggplot2, ggthemes,
# viridis, RColorBrewer, gt/gtExtras), connectivity analysis (gdistance), and parallel
# processing (foreach, doParallel). Some libraries are loaded more than once further down
# (harmless, just redundant) - not cleaned up here since that would touch existing code.
library(shiny)
library(terra)
library(usdm)
library(spatstat.univar)
library(spatstat.explore)
library(spatstat.model)
library(spatstat.geom)
library(spatstat.geom)
library(gam)
library(ENMTools)
library(biomod2)
library(RColorBrewer)
library(dismo)
library(tiff)
library(rJava)
library(tidyterra)
library(shinydashboard)
library(pROC)
library(R.utils)
library(countrycode)
library(CoordinateCleaner)
library(dplyr)
library(ggplot2)
library(rgbif)
library(rvertnet)
library(sf)
library(rnaturalearthdata)
library(spThin)
library(shinyjs)
library(leaflet)
library(DT)
library(shinyBS)
library(prettymapr)
library(ntbox)
library(gt)
library(tidyverse)
library(gtExtras)
library(shinyBS)
library(leaflet.extras)
library(geodata)
library(viridis)
library(ggthemes)
library(sp)
library(earth)
library(xgboost)
library(gdistance)
library(foreach)
library(doParallel)
library(raster)
library(progress)
library(readr)
library(MIAmaxent)
library(shiny)
library(terra)
library(sf)
library(gdistance)
library(viridis)



# ============================================================================
# UI DEFINITION
# ============================================================================
# The whole app is a single shinydashboard page: a header (title/logo/link to the
# GitHub user manual), a sidebar with one menu item per analysis step, and a body
# made of one tabItem() per menu entry. Each tabItem() below is a self-contained
# "page" of the wizard-like workflow (get environmental data -> get/clean occurrence
# data -> build correlation/pseudoabsence layers -> run biomod2 models -> evaluate
# with partial ROC -> post-process rasters -> connectivity analysis).
# Definir UI de la aplicación principal
ui <- dashboardPage(
  dashboardHeader(title = 'EcoNicheS V. 1.5.0',
                  tags$li(class = "dropdown",
                          tags$style(HTML("
             .skin-pink .main-header {
               background-color: #FFC0CB; 
             }
           "))
                  ),
                  tags$li(
                    class = "dropdown",
                    a(href = "https://github.com/armandosunny/EcoNicheS",
                      icon("github"),
                      "USER MANUAL"
                    )
                  )
  ), #aqui le moví
  # Sidebar: one entry per workflow step/tab. Sub-menus (menuSubItem) are used where a
  # step has more than one distinct page (occurrence processing, functional connectivity).
  dashboardSidebar(
    sidebarMenu(
      menuItem(text = HTML("<i class='fa-solid fa-frog'></i> EcoNicheS"), tabName = "tab1"),
      menuItem(text = HTML("<i class='fa-solid fa-cloud-sun'></i> Environmental Data"), tabName = "tab2"),
      menuItem(text = HTML("<i class='fas fa-globe'></i> Occurrence processing"), tabName = "tab3",
               menuSubItem("Get and clean GBIF data", tabName = "subtab1"),
               menuSubItem("Clean my own database", tabName = "subtab2")),
      menuItem(text = HTML("<i class='fas fa-map'></i> Load and Plot Maps"), tabName = "tab4"),
      menuItem(text = HTML("<i class='fa-solid fa-clipboard-check'></i> Correlation layers"), tabName = "tab5"),
      menuItem(text = HTML("<i class='fas fa-dot-circle'></i> Points and pseudoabsences"), tabName = "tab6"),
      menuItem(text = HTML("<i class='fas fa-cogs'></i> biomod2"), tabName = "tab7"),
      menuItem(text = HTML("<i class='fas fa-map'></i> Load and Plot Maps"), tabName = "tab8"),
      menuItem(text = HTML("<i class='fas fa-chart-bar'></i> Partial ROC Analysis"), tabName = "tab9"),
      menuItem(text = HTML("<i class='fa-solid fa-mountain-city'></i> Remove urbanization"), tabName = "tab10"),
      menuItem(text = HTML("<i class='fa-solid fa-mountain-sun'></i> Calculate area"), tabName = "tab11"),
      menuItem(text = HTML("<i class='fas fa-chart-line'></i> Gains and Losses Plot"), tabName = "tab12"),
      menuItem(text = HTML("<i class='fa-solid fa-mountain'></i> ENMTools"), tabName = "tab13"),
      menuItem(text = HTML("<i class='fa-solid fa-route'></i> Functional Connectivity"), tabName = "tabC",
               menuSubItem("Map Inverter", tabName = "invert_raster"),
               menuSubItem("Connectivity Circuit theory", tabName = "tab14"),
               menuSubItem("LCP Corridors", tabName = "lcp_analysis"))
    )
  ),
  dashboardBody(
    tags$style(HTML("
    .content-wrapper {
      background-color: white;
    }
  ")),
    useShinyjs(),
    tabItems(

      ###################################################################################
      # TAB "tab1": Welcome / landing page. Just shows the app title, logo, a thank-you
      # message and the citation to use if the app is used in a publication. No inputs
      # or outputs of its own.
      tabItem(tabName = "tab1",
              fluidPage(


                ## The tags$head(tags$script(...)) blocks below inject small jQuery snippets.
                ## Each one watches a specific numeric input (by its input id, e.g. #limit_occ)
                ## and, if the user clears the field (leaves it blank), resets it to a sane
                ## default value. This just prevents empty/NA inputs from breaking downstream
                ## calculations; it has no effect on the actual analysis logic.
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#limit_occ").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(1000);
          }
        });
      });
    ')
                ),
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#km").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(100);
          }
        });
      });
    ')
                ),
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#Year_Y").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(2000);
          }
        });
      });
    ')
                ),
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#study_area").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(40);
          }
        });
      });
    ')
                ),
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#km_redonda").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(1);
          }
        });
      });
    ')
                ),

                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#dataRep").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(10);
          }
        });
      });
    ')
                ),
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#iter").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(500);
          }
        });
      });
    ')
                ),
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#omission").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(0.1);
          }
        });
      });
    ')
                ),
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#randper").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(50);
          }
        });
      });
    ')
                ),
                tags$head(
                  tags$script('
      $(document).on("shiny:connected", function() {
        $("#umbralSuitability").on("change", function() {
          if ($(this).val() === "") {
            $(this).val(0.7);
          }
        });
      });
    ')
                ),
                
                
                
                ### tooltip
                
                tags$head(
                  tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/5.15.4/css/all.min.css")
                ),
                tags$style(HTML("
      .box-title {
        display: flex;
        align-items: center;
      }
      .fa-question-circle {
        margin-left: 5px;
        color: #337ab7;
        cursor: help;
      }
    ")),
                
                ##cosos
                
                h1("Welcome to EcoNicheS!", style = "font-size: 48px; text-align: center; font-weight: bold; font-family: Arial;"),
                img(src = "https://armandosunny.weebly.com/uploads/9/8/0/6/98067990/published/logo-shiny2.png?1721439587", height = "250px",  style = "display: block; margin: 0 auto;"),
                p("Thanks for using our app! We hope you enjoy your experience.", style = "font-size: 36px; text-align: center;font-family: Arial;"),
                p("Please cite as:", style = "font-size: 24px; text-align: center;font-weight: bold; font-family: Arial;"),
                p("Sunny A, Marmolejo C, Vidal-López R, Falconi-Briones FA, Cuervo-Robayo ÁP, Bolom-Huet R. 2025. EcoNicheS: enhancing ecological niche modeling, niche overlap and connectivity analysis using the shiny dashboard and R package. PeerJ 13:e19136 https://doi.org/10.7717/peerj.19136. GitHub. https://github.com/armandosunny/EcoNicheS", style = "font-size: 16px; text-align: center;font-family: Arial;")
                ## creo que estos parentesis de abajo son los que cierran el tab
              )
      ),
      #############3333
      
      
      # TAB "tab2": Environmental Data. Lets the user obtain WorldClim climate rasters
      # (globally, by country, by drawing an area on an interactive map, or by uploading
      # their own layers), optionally crop/mask them to a region of interest, and preview
      # the result. This is the first real analysis step of the workflow.
      tabItem(tabName = "tab2",
              fluidPage(
                titlePanel("Environmental Data"),
                column(width = 4,
                       box(
                         title = "Environmental variables", 
                         width = NULL,
                         radioButtons("options_env_mode", div("Select a work method", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Choose a method to download WorldClim data for the geographic area of ​​interest or select the last option to provide your own data.")), choices = list("Worldclim Global" = 1, "Worldclim by Country" = 2, "Interactive map" = 3, "Use my own files" = 4), selected = 1),
                         conditionalPanel(
                           condition = "input.options_env_mode == 2",
                           textInput("country_env", div("Country of interest", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Only names in English, written with upper or lower case, are accepted.")))
                         ),
                         conditionalPanel(
                           condition = "input.options_env_mode == 1 || input.options_env_mode == 2 || input.options_env_mode == 3",
                           selectInput("varclim_options", div("Select environmental variables", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "These are the WorldClim monthly average climate data. Please refer to the user manual to see its description and units.")),
                                       choices = list("tmin", "tmax", "tavg", "prec", "wind", "vapr", "bio"), multiple=FALSE),
                           radioButtons("resoltion_env", div("Spatial Resolution (minutes of a degree)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Please refer to the user manual to see its description.")),
                                        choices = list("10" = 1, "5" = 2, "2.5" = 3, "0.5" = 4), selected = 1))
                       ), #box
                       box(
                         title = div("Edition and storage", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "You can crop the area contained in your environmental files or work with the files without editing them.")),
                         width = NULL,
                         conditionalPanel(
                           condition = "input.options_env_mode == 1",
                           radioButtons("options_crop_global", div("Select an editing/cropping method", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Using longitude and latitude requires that you know their maximum values ​​or values ​​within the geographic area.")),
                                        choices = list("Get the data without editing" = 1, "Use longitude and latitude" = 2), selected = 1)),
                         
                         conditionalPanel(
                           condition = "input.options_env_mode == 2",
                           radioButtons("options_crop", div("Select an editing/cropping method", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Using longitude and latitude requires that you know their maximum values ​​or values ​​within the geographic area. The mask file and shape files are created with other apps. Remember that to crop with a shapefile you need to upload all the related files, even if they have different extensions.")),
                                        choices = list("Get the data without editing" = 1, "Use longitude and latitude" = 2, "Use a mask(.asc)" = 3), selected = 1)),
                         conditionalPanel(
                           condition = "input.options_env_mode == 4",
                           radioButtons("options_crop_myown", div("Select an editing/cropping method", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Remember that to crop with a shapefile you need to upload all the related files, even if they have different extensions.")),
                                        choices = list("Use a mask" = 1, "Use shape files" = 2), selected = 1)),
                         conditionalPanel(
                           condition = "input.options_crop == 2 && input.options_env_mode == 2|| input.options_crop_global == 2 && input.options_env_mode == 1",
                           numericInput("xmin", "Minimum longitude (xmin, west)", value =-10),
                           numericInput("xmax", "Maximum longitude (xmax, east)", value =17),
                           numericInput("ymin", "Minimum latitude (ymin, south)", value =39),
                           numericInput("ymax", "Maximum latitude (ymax, north)", value =48)
                         ),
                         conditionalPanel(
                           condition = "input.options_env_mode == 1 && input.options_crop_global == 1 || input.options_env_mode == 2 && input.options_crop == 1",
                           radioButtons("save_data", div("Data saving", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This option will automatically save the downloaded layers in .asc format along with their complementary files to your working directory. You can also choose not to save the data if you are just exploring your data or the options that EcoNicheS offers.")),
                                        choices = list("Save layers" = 1, "Do not save" = 2), selected = 1)),
                         conditionalPanel(
                           condition = "input.options_env_mode == 1 && input.options_crop_global == 2 || input.options_env_mode == 2 && input.options_crop == 2",
                           radioButtons("save_data_env", div("Data saving", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This option will automatically save the downloaded layers in .asc format along with their complementary files to your working directory. You can also choose to save only the edited layers or not save the data if you are just exploring your data or the options that EcoNicheS offers.")),
                                        choices = list("Save all layers" = 1, "Save edited layers" = 2, "Do not save" = 3), selected = 1)),
                         conditionalPanel(
                           condition = "input.options_env_mode == 3",
                           radioButtons("save_data_env_inter", div("Data saving", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This option will automatically save the downloaded layers in .asc format along with their complementary files to your working directory. You can also choose not to save the data if you are just exploring your data or the options that EcoNicheS offers.")),
                                        choices = list("Save layers" = 1, "Do not save" = 2), selected = 1)),
                         conditionalPanel(
                           condition = "input.options_env_mode == 1 && input.save_data == 1 && input.options_crop_global == 1 || input.options_env_mode == 1 && input.save_data_env == 1 && input.options_crop_global == 2 ",
                           textInput("identifier_env", div("Identifier", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Please enter some useful identifier for you. This helps us to store the data in order and avoid its loss.")))),
                         conditionalPanel(
                           condition = "input.options_env_mode == 1 && input.options_crop_global == 2 && input.save_data_env == 1 || input.options_env_mode == 1 && input.options_crop_global == 2 && input.save_data_env == 2",
                           textInput("identifier_env_crop", div("Identifier Edited Files", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Please enter some useful identifier for you. This helps us to store the data in order and avoid its loss.")))),
                         
                         conditionalPanel(
                           condition = "input.options_env_mode == 2 && input.save_data == 1 && input.options_crop == 1 || input.options_env_mode == 2 && input.save_data_env == 1 && input.options_crop == 2",
                           textInput("identifier_country", div("Identifier", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Please enter some useful identifier for you. This helps us to store the data in order and avoid its loss.")))),
                         conditionalPanel(
                           condition = "input.options_env_mode == 2 && input.options_crop == 2 && input.save_data_env == 1 || input.options_env_mode == 2 && input.options_crop == 2 && input.save_data_env == 2",
                           textInput("identifier_country_crop", div("Identifier Edited Files", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Please enter some useful identifier for you. This helps us to store the data in order and avoid its loss.")))),
                         conditionalPanel(
                           condition = "input.options_env_mode == 3 && input.save_data_env_inter == 1",
                           textInput("identifier_interactive", div("Identifier Edited Files", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Please enter some useful identifier for you. This helps us to store the data in order and avoid its loss.")))),
                         conditionalPanel(
                           condition = "input.options_env_mode == 1 && input.options_crop_global == 1 || input.options_env_mode == 1 && input.options_crop_global == 2 || input.options_env_mode == 2 && input.options_crop == 1 || input.options_env_mode == 2 && input.options_crop == 2",
                           actionButton("envRun", "Obtain data")),
                         conditionalPanel(
                           condition = "input.options_env_mode == 3",
                           actionButton("envRun2", "Obtain data"))
                       ), #box
                       
                       box(
                         width = NULL,
                         conditionalPanel(
                           condition = "input.options_crop == 3",
                           fileInput("mask_file_eco", div("Upload mask file (.asc)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload the .asc file that will act as a mask to crop the layers downloaded from WorldClim.")), accept = ".asc"),
                           actionButton("process_mask_eco", "Process and Mask Layers p")
                         ),
                         conditionalPanel(
                           condition = "input.options_crop_myown == 1 && input.options_env_mode == 4",
                           fileInput("layers_set", div("Upload environmental layers (.asc)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload the layers in .asc format that you want to edit using another .asc file as a reference for cropping.")), multiple = TRUE, accept = ".asc"),
                           fileInput("mask_file", div("Upload mask file (.asc)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload the .asc file that will act as a mask to crop the layers.")), accept = ".asc"),
                           actionButton("process_mask", "Process and Mask Layers")
                         ),
                         conditionalPanel(
                           condition = "input.options_crop_myown == 2 && input.options_env_mode == 4",
                           fileInput("shape_set", div("Upload shape files", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload all files related to the.shp file.")), multiple = TRUE),
                           fileInput("maskCut", div("Upload environmental layers (.asc)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload the layers in .asc format that you want to edit using another .asc file as a reference for cropping.")), accept = ".asc", multiple = TRUE),
                           textInput("output_maskcut", div("Output Identifier", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Please enter some useful identifier for you. This helps us to store the data in order and avoid its loss.")), value = "Edited-Crop"),
                           actionButton("shape_cut", "Process and Mask Layers")
                         )
                       ) #box
                ), #column
                column(width = 8,
                       box(
                         width = NULL,
                         title = div("Visualization", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "You will be able to see a graphical preview of the downloaded data through maps. In addition, here you can delimit the geographical area of ​​your interest through an interactive map if you select that option.")),
                         conditionalPanel(
                           condition = "input.options_env_mode == 1 && input.options_crop_global == 1 || input.options_env_mode == 1 && input.options_crop_global == 2",
                           plotOutput("env_plot_all")),
                         conditionalPanel(
                           condition = "input.options_env_mode == 2 && input.options_crop == 3",
                           plotOutput("env_plot_all_mask")),
                         conditionalPanel(
                           condition = "input.options_env_mode == 2 && input.options_crop == 1 || input.options_env_mode == 2 && input.options_crop == 2",
                           plotOutput("env_plot_country")),
                         conditionalPanel(
                           condition = "input.options_crop == 2 && input.options_env_mode == 2",
                           plotOutput("env_plot_crop")),
                         conditionalPanel(
                           condition = "input.options_crop_global == 2 && input.options_env_mode == 1",
                           plotOutput("env_plot_crop_all")),
                         conditionalPanel(
                           condition = "input.options_env_mode == 3",
                           leafletOutput("map_envlayers") # Mapa interactivo para recortar
                         ),    
                         conditionalPanel(
                           condition = "input.options_env_mode == 3",
                           plotOutput("env_plot_crop_all_map")
                         ),
                         conditionalPanel(
                           condition = "input.options_crop_myown == 1 && input.options_env_mode == 4",
                           plotOutput("env_plot_mask_mo")),
                         conditionalPanel(
                           condition = "input.options_crop == 3 && input.options_env_mode == 2",
                           plotOutput("env_plot_mask__eco")),
                         conditionalPanel(
                           condition = "input.options_crop_myown == 2 && input.options_env_mode == 4",
                           plotOutput("cropshp_output", height = "800px"))
                       ) #box
                ) #column
              ) #fluipage
      ), #tabitem
      
      
      
      ########## environmental
      
      # TAB "subtab1" (under "Occurrence processing"): Get and clean GBIF data. Lets the
      # user search GBIF for a species' occurrence records, then filter them by
      # geography/year, optionally cross-check them against VertNet (see the
      # "vertnet_corroborate" module further down) and flag climate outliers, and
      # visualize the resulting distribution on a map/table.
      tabItem(tabName = "subtab1",
              fluidPage(
                titlePanel("Get and clean GBIF data"),
                fluidRow(
                  column(width = 4,
                         box(
                           title = div("Species Search", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This is the species search engine that allows you to obtain data directly from GBIF. Make sure you enter the correct name composed of the genus and the species as you will not be able to cancel the action until the data search is complete.")),
                           width = NULL,
                           
                           textInput("species_name",  div("Species scientific name", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Enter the scientific name of the species of interest with a space between the genus and the species. The search engine is not case sensitive."))),
                           numericInput("limit_occ",  div("Data Limit", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "It is the amount of data that will be downloaded from GBIF. The download is carried out prioritizing the most current data in case the number entered does not cover all the records.")), value =1000),
                           actionButton("runOcc", "Obtain occurrences")
                         ), #box
                         
                         
                         ## pls dios
                         # Quite el conditional panel un momento
                         
                         box(
                           title = div("Filters", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "The raw data of the geographical distribution of the searched species is saved automatically, once you obtain the search results, you can filter it by geographical area and year in this section.")),
                           width = NULL,
                           conditionalPanel(condition = "output.wmPlot === undefined || output.wmPlot === null",
                                            
                                            "This box will display the filters available to clean the occurrence data once the data search is complete.",
                           ),
                           conditionalPanel(
                             condition = "output.wmPlot !== undefined && output.wmPlot !== null",
                             
                             numericInput("km", "Limit (km)", value = 100),
                             numericInput("Year_Y", div("Year from which the information is desired", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Data older than the year entered will be deleted.")), value = 2000),
                             selectInput("geographicfilter", div("Select a geographic filter type", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "You can limit the distribution data to the geographic area of ​​your interest using latitude and longitude data or using a country or set of countries of interest.")), choices = c('Filter by country', 'Filter by latitude and longitude'), multiple = TRUE),
                             conditionalPanel(
                               condition = "input.geographicfilter.indexOf('Filter by latitude and longitude') !== -1",                        
                               numericInput("study_area", "Maximum latitude (Y)", value=40),
                               numericInput("study_long", "Maximum longitude (X)", value=180)
                             ), #conditional panel
                             conditionalPanel(
                               condition = "input.geographicfilter.indexOf('Filter by country') !== -1",
                               uiOutput("country_select")
                             ),
                             checkboxInput("vertnet_corroborate", div("Corroborate with VertNet", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Checks each filtered record against an independent database (VertNet) to see if there is a nearby record of the same species.")), value = TRUE),
                             conditionalPanel(
                               condition = "input.vertnet_corroborate == true",
                               numericInput("vertnet_radius", div("VertNet search radius (km)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Maximum distance to consider a VertNet record as corroborating a GBIF record.")), value = 50)
                             ),
                             checkboxInput("climate_check", div("Check biological plausibility (WorldClim)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Flags records whose climate (temperature, precipitation) is atypical compared to the rest of the sample. Downloads global WorldClim data (~48MB) the first time it runs.")), value = TRUE),
                             actionButton("Remove_l_p_r", "Filter occurrences")
                           ) #gbif y uotput
                           
                         ) # box
                         
                  ), #colum
                  column(width = 8,
                         box(
                           width = NULL,
                           title = div("Visualization of Geographic distribution of the species", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Here you can see through maps and tables a summary of the distribution of the species of interest.")),
                           leafletOutput("wmPlotleaf"),
                           plotOutput("wmPlot"),
                           conditionalPanel(
                             condition = "output.wmPlot !== undefined && output.wmPlot !== null",
                             uiOutput("cleaning_summary_text"),
                             plotOutput("plotflag_output"),
                             plotOutput("plot_remove"),
                             dataTableOutput("Countryr_R"),
                             tableOutput("Year_R"),
                             uiOutput("vertnet_summary"),
                             dataTableOutput("vertnet_table"),
                             uiOutput("climate_summary"),
                             dataTableOutput("climate_table")




                           )#mainp creo que este es box
                         ) #box y este column 
                  ) #column
                ) #fluidrow
              )
      ),
      
      
      
      ######################################################################################
      # TAB "subtab2" (under "Occurrence processing"): Clean my own database. Alternative
      # entry point to "subtab1" for users who already have their own occurrence CSV
      # (not downloaded through GBIF here). Applies spThin-style spatial thinning so that
      # only one record remains within a given radius (km_redonda) and lets the user
      # preview the raw points on a map before/after cleaning.
      tabItem(tabName = "subtab2",
              fluidPage(
                titlePanel("Clean my own database"),
                fluidRow(
                  column(width = 4,
                         box(         
                           title = div("Clean data out of GBIF", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "In this section you can process the GBIF data using the spThin library. The data is filtered such that within a certain number of kilometers around there is only one record.")),
                           width = NULL,
                           fileInput("file_for_cleaning", "Load Database with occurrences (.csv)", accept = ".csv"), 
                           actionButton("vis_map", div("View on a map", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "PView presence data on a map before processing it."))),
                           textInput("LAT", div("Column name with latitudes (Y)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Enter the name of the column in your file where the latitude data is located. Respect uppercase, lowercase, spaces and numbers."))),
                           textInput("LONG", div("Column name with longitudes (X)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Enter the name of the column in your file where the longitude data is located. Respect uppercase, lowercase, spaces and numbers."))),
                           textInput("SPEC", div("Column name with species name", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Enter the name of the column in your file where the name of your species is located. Respect uppercase, lowercase, spaces and numbers."))),
                           textInput("nameSPEC", "Species name"),
                           numericInput("km_redonda", div("Limit (km)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Number of kilometers around where you expect to filter to keep a single record.")), value = 1),
                           textInput("cleaned_name", "Cleaned database output name:", value = "SpeciesOccurrences"),
                           actionButton("check", div("Check that the data matches", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Please first use this button to verify that the requested data matches your database. Confirm the information provided if this is not the case."))
                           ),
                           verbatimTextOutput("status_message_display"),
                           
                           actionButton("clean_my_odb", "Clean database"),
                           tags$script("shinyjs::disable(\"clean_my_odb\")")
                           
                         ) #box
                  ), #column
                  
                  column(width = 8,
                         box(
                           title = div("Visualization", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "View your data before processing it.")),
                           width = NULL,
                           tableOutput("onlyclean_table"),
                           leafletOutput("mywonPlotleaf")
                         ) # box
                  ) # column
                ) #fluidrow
              ) #fluidpage
      ), #tabitem
      ##########################################################
      #############################################################
      
      # TAB "tab4": Load and Plot Maps. Generic raster viewer: upload any single raster
      # (.tiff/.tif/.asc/.bil), see it as an interactive Leaflet map and as a static plot,
      # and optionally export that plot as a PDF. Used to sanity-check any raster produced
      # elsewhere in the workflow.
      tabItem(tabName = "tab4",
              fluidPage(
                titlePanel("Load and Plot Maps"),
                column(width = 4,
                       box(
                         title = "Upload map for visualization",
                         width = NULL,
                         fileInput("file_maps", "Select map file:",
                                   accept = c('.tiff','.tif', '.asc', '.bil')),
                         actionButton("load_leaflet_button", "Load Leaflet Map")
                       ) #box
                ), #column
                column(width = 4,
                       box(
                         title = div("Interactive Plot", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "In this section you can view your file on an interactive map after you have loaded the map.")),
                         width = NULL,
                         leafletOutput("leaflet_map"))),
                column(width = 4,
                       box(
                         title = div("PDF preview", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "You will be able to see a visualization of the graph of your map, and you will also be able to download the same graph in pdf.")),
                         width = NULL,
                         plotOutput("mapPlot"),
                         conditionalPanel(
                           condition = "output.mapPlot !== undefined && output.mapPlot !== null", 
                           downloadButton("download_pdf_button", "Download Map as PDF", disabled = TRUE))
                       ))
              ) #fluidpage
      ), #tabitem
      ##################################################
      ##########################################
      
      # TAB "tab5": Correlation layers. Uploads a set of environmental rasters and computes
      # pairwise Pearson correlation plus Variance Inflation Factor (VIF, via the `usdm`
      # package) so the user can identify and drop redundant/highly-collinear variables
      # before modeling. Shows a heatmap and lets it be downloaded as PDF.
      tabItem(tabName = "tab5",
              fluidPage(
                titlePanel("Correlation Layers"),
                column(width = 4,
                       box(
                         title = div("Obtain the Pearson correlation and Variance inflation factor", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "The raster layers are processed, the result allows you to discard highly correlated variables.")),
                         width = NULL,
                         fileInput("file_input", div("Upload the environmental variables", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Multiple file selection button, the allowed formats are '.tiff', '.tif', '.asc' and '.bil'.")), multiple = TRUE, accept = c('.tiff','.tif', '.asc', '.bil')),
                         sliderInput("threshold_hm", div("Umbral (th)", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Correlation threshold above which the correlation between the variables will be determined.")), min = 0, max = 1, value = 0.7, step = 0.1),
                         actionButton("analyze_button", "Calculate Correlation")
                       ) #box
                ), #column
                column(width = 8,
                       box(
                         title = div("Heatmap", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "The heatmap graph will be shown here in addition to the complementary data that provides information about the variables with respect to them.")),
                         width = NULL,
                         plotOutput("cor_plot"),
                         uiOutput("cor_output"),
                         uiOutput("v2_output"),
                         conditionalPanel(
                           condition = "output.cor_plot !== undefined && output.cor_plot !== null",                    
                           downloadButton("download_heatmap_pdf", "Download Heatmap (PDF)")
                         )
                       ) #box
                ) #column
              ) #fluidpage
      ),  
      ##################################################
      ##########################################
      
      
      # TAB "tab6": Points and pseudoabsences. Given cleaned occurrence points and a
      # reference raster mask, generates random background/pseudo-absence points (coded
      # response = 0) to pair with the real presence points (response = 1), producing the
      # presence/pseudo-absence table that biomod2 needs as training data.
      tabItem(tabName = "tab6",
              fluidPage(
                titlePanel("Points and pseudoabsences"),
                fluidRow(
                  column(width = 4,
                         box(
                           title = div("Distribution base data", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "In this section, pseudo-absences are generated from the distribution data. This data serves as background for niche modeling.")),
                           width = NULL,
                           fileInput("occurrences", div("Upload occurrence data", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Provides the file with the points of presence of the species. The file must be processed and filtered if applicable, always in .csv format. For data obtained outside of EcoNiches, remember to edit the file so that the column names match those required for analyzes in the application. Visit the user manual for more information.")), accept = ".csv"),
                           fileInput("mask", div("Upload an .asc file", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload any of the environmental layers relevant to your study. The accepted formats are '.tiff','.tif', '.asc' and '.bil'.")), accept = c('.tiff','.tif', '.asc', '.bil')),
                           textInput("num_points", div("Number of random points", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Number of pseudo-absence data that will be generated. This data will be assigned a response, 0, while the original presence points will show the value 1 as a response. The execution time depends on the number entered, if you are carrying out tests we recommend carrying them out with small values.")), value = "1000"),
                           textInput("output_name", div("Database output name", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Enter a valid name to save the database, a .csv file where, in addition to the original data, you will find the Pseudoabsences generated and the responses of both data. Doing this makes it easier to create and store the data.")), value = "Speciespointspa.csv"),
                           actionButton("run_script", "Generate data")
                         ) #box 
                  ), #column
                  column(width = 8,
                         box(
                           title = div("Pseudoabsences Results", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "In this section you can view the results with the data generated through maps.")),
                           width = NULL,
                           plotOutput("abs_output"),
                           conditionalPanel(
                             condition = "output.abs_output !== undefined && output.abs_output !== null",   
                             downloadButton("download_pdfpseudo", "Download PDF"))
                         ), #box
                         box(
                           width = NULL,
                           leafletOutput("abs_output_inte")
                         )#box
                         
                  ) #column
                ) #fluidrow
              )
      ), #tabitem
      
      
      ####################333
      ###################33
      #######33
      
      # TAB "tab7": biomod2. The core niche-modeling step. Takes the presence/pseudo-absence
      # table (from "tab6") and the environmental layers, lets the user pick which
      # single-algorithm models to fit (CTA, GLM, MAXENT, RF, etc.), the calibration/
      # validation strategy (random split, k-fold, block, etc.), evaluation metrics
      # (TSS, KAPPA, AUC, BOYCE...) and how to build the ensemble model, then runs
      # biomod2 and shows model outputs, evaluation scores, variable importance and
      # response curves.
      tabItem(tabName = "tab7",
              fluidPage(
                titlePanel("biomod2"),
                fluidRow(
                  column(width = 4,
                         box(
                           title = div("Database repository", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Provides the databases necessary for ecological niche modeling. For more information click on the user manual.")),
                           width = NULL,
                           fileInput("file", div("Presence - Pseudoabsence Data", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload the file generated in the previous section of EcoNiches (Points and Pseudoabsences). The points of presence with the generated pseudo-absences and their response in .csv format are required.")), accept = ".csv"),
                           fileInput("layerFiles", div("Environmental variables", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload related environmental variables. In EcoNiches these are pre-processed in the 'Correlation Layers' section. The accepted formats are '.tiff','.tif', '.asc' and '.bil'.")), multiple = TRUE, accept = c('.tiff','.tif', '.asc', '.bil'))
                         ), #box1
                         box(
                           title = div("Configuration of models for niche analysis", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Adjust the parameters for Ecological Niche Modeling. For more information and details visit the User Manual.")),
                           width = NULL,
                           selectInput("modelSelection", div("Single Models", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Choose the models or algorithms used during the analysis and evaluation. These are the single models functions, for more information go to the User Manual and/or visit the biomod2 vignette on github.")),
                                       choices = c('CTA', 'FDA', 'GAM', 'GBM', 'GLM', 'MARS', 'MAXENT', 'MAXNET', 'RF', 'RFd', 'SRE', 'XGBOOST'),
                                       multiple = TRUE),
                           selectInput("strategy_Selection", div("Select Strategy", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Strategy used during the calibration and validation of the models, for more information go to the User Manual and/or visit the biomod2 vignette on github.")),
                                       choices = c('random','kfold','block','strat','env','user.defined'),
                                       multiple = FALSE),
                                       conditionalPanel(condition = "input.strategy_Selection == 'kfold' || input.strategy_Selection == 'strat' || input.strategy_Selection == 'env'",
                                        numericInput("cvKbut", "Number of partitions:", value = 2, min = 2, max = 20)),
                           selectInput("metricSelection", div("Select Evaluation Metrics", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Model performance and accuracy evaluation metrics, for more information go to the User Manual and/or visit the biomod2 vignette on github.")),
                                       choices = c('TSS', 'KAPPA', 'ACCURACY', 'AUCroc', 'BOYCE'), # ROC ed
                                       multiple = TRUE),
                           numericInput("dataRep", div("Number of Repetitions", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Repetitions applied for each of the selected models, for more information go to the User Manual and/or visit the biomod2 vignette on github.")), value = 10),
                           selectInput("ensembleMetrics", div("Select Ensemble Metrics", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Adjust the parameters for Ecological Niche Modeling.")),
                                       choices = c('TSS', 'KAPPA', 'ACCURACY', 'AUCroc', 'BOYCE'), # ROC ed
                                       multiple = TRUE),
                          uiOutput("threshold_ui"),
                           selectInput("evalMetrics", div("Select Evaluation Metrics", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Adjust the parameters for Ecological Niche Modeling.")),
                                       choices = c('TSS', 'KAPPA', 'ACCURACY', 'AUCroc', 'BOYCE'), # ROC ed
                                       multiple = FALSE),
                           actionButton("runBiomod", "Run biomod2 models")
                         ) #box2
                  ), #column
                  
                  column(width = 8,
                         box(
                           title = "Model Results",
                           width = NULL,
                           tabsetPanel(
                             tabPanel("Database", tableOutput("data_table")),
                             tabPanel("Model Output", verbatimTextOutput("modelOutput")),
                             tabPanel("Evaluation", 
                                      plotOutput("evalScoresPlot"),
                                      downloadButton("downloadEvalScoresPlotPDF", "Download PDF")),
                             tabPanel("Important Variables", 
                                      plotOutput("varImpBoxplot"),
                                      downloadButton("downloadVarImpBoxplotPDF", "Download PDF")),
                             tabPanel("Response Curves", 
                                      plotOutput("responseCurvesPlot"),
                                      downloadButton("downloadResponseCurvesPlotPDF", "Download PDF"),
                                      plotOutput("responseCurvesPlotMin"),
                                      downloadButton("downloadResponseCurvesPlotMinPDF", "Download PDF"),
                                      plotOutput("responseCurvesBivariatePlot"),
                                      downloadButton("downloadResponseCurvesBivariatePlotPDF", "Download PDF"))                    
                           ) #tabset
                         )) # column y box
                ) #fluidrow
              ) #fluidpage
      ), # tab      
      
      
      #################################
      #############################################
      #######################################################
      
      # TAB "tab8": Load and Plot Maps (second instance). Same generic raster-viewer idea
      # as "tab4" but with independent inputs/outputs (file_maps2, leaflet_map_2), placed
      # right after the biomod2 tab so the user can immediately inspect a model output
      # raster without leaving the modeling workflow.
      tabItem(tabName = "tab8",
              fluidPage(
                titlePanel("Load and Plot Maps"),
                column(width = 4,
                       box(
                         title = "Upload map for visualization",
                         width = NULL,
                         fileInput("file_maps2", "Select map file:",
                                   accept = c('.tiff','.tif', '.asc', '.bil')),
                         actionButton("load_leaflet_button_2", "Load Leaflet Map")
                       ) #box
                ), #column
                column(width = 8,
                       box(
                         title = div("Interactive Plot", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "In this section you can view your file on an interactive map after you have loaded the map.")),
                         width = NULL,
                         leafletOutput("leaflet_map_2", height = "600px")
                       ) #box
                ) #column
              ) #fluidpage
      ),
      
      #################################
      #############################################
      #######################################################
      
      # TAB "tab9": Partial ROC Analysis. Evaluates a model's prediction raster against
      # independent validation occurrence points using the partial ROC test (bootstrap
      # iterations, omission threshold, percent of data used), an alternative/complement
      # to biomod2's built-in evaluation metrics. Offers two run modes depending on
      # whether the raster is scaled 0-1 (ENMeval-style) or 0-100 (biomod2-style).
      tabItem(tabName = "tab9",
              fluidPage(
                titlePanel("Partial ROC Analysis"),
                column(width = 4,
                       box(
                         title = div("Upload your databases", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This is a tooltip for the title")),
                         width = NULL,
                         fileInput("sdm_mod", div("Upload prediction raster", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload the consensus map obtained during the Ecological Niche Modeling. Visit the user manual for more information.")), accept = c('.tiff','.tif', '.asc')),
                         fileInput("occ_proc", div("Upload Validation Data", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload the file that contains only the presence points of the species of interest. The format must be (.csv).")), accept = ".csv"),
                         numericInput("iter", div("Number of bootstrap iterations ", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Iterations to be performed. Visit the user manual for more information.")), value = 500),
                         numericInput("omission", "Threshold", value = 5),
                         numericInput("randper", "Percent", value = 50),
                         actionButton("runButtonEnmEval", "Run ROC (0-1)"),
                         actionButton("runButtonBiomod2", "Run ROC (0-100)")
                       ) #box
                ), #column
                column(width = 8,
                       box(
                         title = "Results",
                         width = NULL,
                         verbatimTextOutput("errorMessage"),
                         uiOutput("roc_summary_text"),
                         tableOutput("summaryroc"),
                         dataTableOutput("resultsroc")
                       ) #box
                ) #column
              ) #fluidpage
      ),
      
      
      #
      #################################
      #############################################
      #######################################################
      # TAB "tab10": Remove urbanization. Takes a potential-distribution (modeled
      # suitability) raster and an urbanization/land-use raster used as reference, and
      # masks out the urbanized cells from the potential distribution, producing a more
      # realistic "achievable" distribution map.
      tabItem(tabName = "tab10",
              fluidPage(
                titlePanel("Remove urbanization"),
                column(width = 4,
                       box(
                         title = div("Environmental data", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This section allows you to remove information from your environmental layers using another file as a reference. Below you can upload the necessary files.")),
                         width = NULL,
                         fileInput("archivoUrban", div("Select the urbanization file", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This file should contain the data you want to remove. The allowed extensions are '.tiff','.tif', '.asc' and '.bil'.")),
                                   accept = c('.tiff','.tif', '.asc', '.bil')),
                         fileInput("archivomodelado", div("Select the Potential distribution map", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This is the file you want to be edited. The allowed extensions are '.tiff','.tif', '.asc' and '.bil'.")),
                                   accept = c('.tiff','.tif', '.asc', '.bil')),
                         textInput("nombreSalida", div("Output file name", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "The edited version will be automatically saved in your working directory, enter the output name for easy storage and identification."))),
                         actionButton("ejecutar", "Run Analysis")
                       )
                ), #column
                column(width = 8,
                       box(
                         title = div("Urbanization", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Visualization of the map with urbanization data.")),
                         width = NULL,
                         leafletOutput("mapa_urban")
                       ),
                       box(
                         title = div("Potencial distribution", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Visualization of the map with potential distribution data before editing.")),
                         width = NULL,
                         leafletOutput("mapa_modelado")
                       ),
                       box(
                         title = div("Result", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Visualization of the edited raster layer.")),
                         width = NULL,
                         leafletOutput("mapa_urbancapa")
                       )
                ) #column 8
              ) #fluidpage
      ),
      #            
      #################################
      #############################################
      #######################################################
      # TAB "tab11": Calculate area. Applies a suitability threshold to a modeled raster
      # (cells above threshold = suitable) and reports the corresponding suitable area,
      # with a map highlighting it; the thresholded raster can be downloaded as .asc or PDF.
      tabItem(
        tabName = "tab11",
        fluidPage(
          titlePanel("Calculate area"),
          column(
            width = 4,
            box(
              title = div("Data", tags$i(class = "fas fa-question-circle",
                                         "data-toggle" = "tooltip",
                                         "title" = "Upload a raster file for the calculation of the area of suitability. The allowed formats are '.tiff', '.tif', '.asc', and '.bil'.")),
              width = NULL,
              # NOTE: `condition` is not a real argument of shinydashboard::box() (that
              # parameter only exists on conditionalPanel()) - it is silently ignored here
              # and has no effect. There is also no "opcionAnalisis" input defined anywhere
              # in this tab, so even if box() supported it, it wouldn't do anything. Looks
              # like a leftover from an earlier version of this tab. Left as-is per task
              # instructions (not modifying existing code).
              condition = "input.opcionAnalisis == 'Calculate area'",
              fileInput("archivoRaster", "Select raster file", accept = c('.tiff', '.tif', '.asc', '.bil')),
              numericInput("umbralSuitability", "Suitability Threshold:", value = 0.7, min = 0, max = 1, step = 0.01),
              actionButton("calcularArea", "Calculate Area of Suitability"),
              br(), br(),
              downloadButton("downloadAscThreshold", "Download Map (.asc)"),
              downloadButton("downloadPdfThreshold", "Download Map (PDF)")
            )
          ),
          column(
            width = 8,
            box(
              title = "Result",
              width = NULL,
              verbatimTextOutput("Result"),    # Display numerical area result
              uiOutput("area_summary_text"),
              plotOutput("areaMap")           # Display raster map highlighting the suitable area
            )
          )
        )
      ),
      
      #################################
      #############################################
      #######################################################
      
      # TAB "tab12": Gains and Losses Plot. Compares two rasters representing different
      # time periods/scenarios (e.g. present vs future suitability) and computes/plots
      # which cells were gained vs lost, with separate downloadable maps for each.
      tabItem(tabName = "tab12",
              fluidPage(
                titlePanel("Gains and Losses Plot"),
                column(width = 4,
                       box(
                         title = div("Environmental data from different periods", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "You can obtain prediction of environmental changes from different raster layers.")),
                         width = NULL,
                         fileInput("mapa_presente_input", div("Load Map 1", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload different maps to evaluate the differences, losses and gains between them. The allowed formats are '.tiff','.tif', '.asc' and '.bil'.")), accept = c('.tiff','.tif', '.asc', '.bil')),
                         fileInput("mapa_futuro_input", div("Load Map 2", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Upload different maps to evaluate the differences, losses and gains between them. The allowed formats are '.tiff','.tif', '.asc' and '.bil'.")), accept = c('.tiff','.tif', '.asc', '.bil')),
                         actionButton("run_analysis_btn", "Run Analysis"),
                         uiOutput("gains_losses_summary_text")
                       )
                ),
                column(width = 4,
                       box(
                         width = NULL,
                         title = div("Gains Plot", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Through a graph you will observe the evaluation of the quantitative changes concerning the gains in the landscape.")),
                         status = "primary",
                         plotOutput("Gains_plot"),
                         conditionalPanel(
                           condition = "output.Gains_plot !== undefined && output.Gains_plot !== null",
                           downloadButton("download_Gains", "Download Gains Map")
                         )
                       )
                ),#column
                column(width = 4,
                       box(
                         width = NULL,
                         title = div("Losses Plot", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Through a graph you will observe the evaluation of the quantitative changes concerning the losses in the landscape.")),
                         status = "danger",
                         plotOutput("Losses_plot"),
                         conditionalPanel(
                           condition = "output.Losses_plot !== undefined && output.Losses_plot !== null",
                           downloadButton("download_Losses", "Download Losses Map")
                         )
                       )
                ) #column
              )
      ),
      #################################
      #############################################
      #######################################################
      # TAB "tab13": ENMTools. Niche-overlap analysis between two species. Given each
      # species' presence/pseudo-absence data and shared environmental layers, this tab
      # can (a) build an ENM for each species with the chosen algorithm(s) (glm, gam, dm,
      # bc, mx via the ENMTools package), (b) run niche identity/equivalency and
      # background/similarity hypothesis tests, and (c) run "rangebreak" tests
      # (Glor & Warren 2011) to test biogeographic hypotheses about the two ranges.
      tabItem(tabName = "tab13",
              fluidPage(
                titlePanel("Niche Overlap Analysis via ENMTools"),
                fluidRow(
                  column(width = 4,
                         box(
                           title = div("Upload data for analysis", 
                                       tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", 
                                              "title" = "Provides the databases for the analysis and construction of models and niche overlap analysis through ENMTools.")),
                           width = NULL,
                           fileInput("sp1_enmtools", 
                                     div("Distribution data of Species 1", 
                                         tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", 
                                                "title" = "Database with the points of presence and pseudo-absences of species 1 in .csv format. The column names should be Species, X and Y. X refers to the longitude data and Y to the latitude data.")), 
                                     accept = ".csv"),
                           fileInput("sp2_enmtools", 
                                     div("Distribution data of Species 2", 
                                         tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", 
                                                "title" = "Database with the points of presence and pseudo-absences of species 2 in .csv format. The column names should be Species, X and Y. X refers to the longitude data and Y to the latitude data.")), 
                                     accept = ".csv"),
                           fileInput("layerFilesENM", 
                                     div("Upload environmental layers", 
                                         tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", 
                                                "title" = "Upload the environmental variables relevant to your study (evaluated through correlation).")), 
                                     multiple = TRUE, accept = c('.tiff', '.tif', '.asc', '.bil')),
                           selectInput("model_niche", 
                                       div("Select Model(s)", 
                                           tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", 
                                                  "title" = "Model for the construction and projection of ENMs. You can select multiple models; the selection will apply to both species.")),
                                       choices = c('glm', 'gam', 'dm', 'bc', 'mx'), 
                                       multiple = TRUE),
                           radioButtons("options_species_model", 
                                        "Would you like to build an ENM for both species?",
                                        choices = list("Yes" = 1, "No, species 2 data is for overlap analysis only." = 2), 
                                        selected = 1)
                         ),
                         box(
                           title = div("Hypothesis testing", 
                                       tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", 
                                              "title" = "Different tests can be performed to evaluate niche overlap. Go to the user manual or visit ENMTools on GitHub.")),
                           width = NULL,
                           solidHeader = TRUE,
                           checkboxGroupInput("checkbox_opciones", 
                                              "Select the analyzes to perform:", 
                                              choices = list("Niche identity or equivalency test" = 1, "Background or similarity test (Asymmetric)" = 2, "Background or similarity test (Symmetric)" = 3), 
                                              selected = 1),
                           selectInput("model_niche_s", 
                                       div("Select Model(s)", 
                                           tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", 
                                                  "title" = "Type of model to be built for the selected tests.")), 
                                       choices = c('glm', 'gam', 'dm', 'bc', 'mx'), 
                                       multiple = TRUE)
                         ),
                         box(
                           title = div("Rangebreak tests", 
                                       tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", 
                                              "title" = "Select a model to carry out the test according to Glor and Warren (2011). For questions and details, refer to the user manual or GitHub.")),
                           width = NULL,
                           solidHeader = TRUE,
                           radioButtons("options_rblmodel", 
                                        "Select an option:", 
                                        choices = list("GLM" = 1, "GAM" = 2, "DM" = 3, "BC" = 4, "MAXENT" = 5), 
                                        selected = 1)
                         ),
                         box(
                           width = NULL,
                           solidHeader = TRUE,
                           actionButton("run_enmtools", "Run ENMTools")
                         )
                  ),
                  # Results panel for ENMTools: one tabPanel per kind of output (per-model
                  # summaries/plots for species 1, their response curves, the same two for
                  # species 2, the raw occurrence points, the hypothesis-test results, and
                  # the ecospat niche-overlap/rangebreak test). Inside each tabPanel, a
                  # conditionalPanel per algorithm (glm/gam/dm/bc/mx) shows only the boxes
                  # for the model(s) actually selected in "model_niche".
                  column(width = 8,
                         box(
                           title = "Model Results",
                           width = NULL,
                           tabsetPanel(
                             tabPanel("Model Summary Sp1",
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('glm')",
                                        box(title = "GLM model",
                                            width = NULL,
                                            plotOutput("modelPlot_glm"),
                                            downloadButton("downloadPdf_glmmodel", "Download PDF"),
                                            verbatimTextOutput("modelSummary_glm")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('gam')",
                                        box(title = "GAM model",
                                            width = NULL,
                                            plotOutput("modelPlot_gam"),
                                            downloadButton("downloadPdf_gammodel", "Download PDF"),
                                            verbatimTextOutput("modelSummary_gam")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('dm')",
                                        box(title = "DM model",
                                            width = NULL,
                                            plotOutput("modelPlot_dm"),
                                            downloadButton("downloadPdf_dmmodel", "Download PDF"),
                                            verbatimTextOutput("modelSummary_dm")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('bc')",
                                        box(title = "BC model",
                                            width = NULL,
                                            plotOutput("modelPlot_bc"),
                                            downloadButton("downloadPdf_bcmodel", "Download PDF"),
                                            verbatimTextOutput("modelSummary_bc")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('mx')",
                                        box(title = "MX model",
                                            width = NULL,
                                            plotOutput("modelPlot_mx"),
                                            downloadButton("downloadPdf_mxmodel", "Download PDF"),
                                            verbatimTextOutput("modelSummary_mx")
                                        )
                                      )
                             ),
                             tabPanel("Model responses Sp1",
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('glm')",
                                        box(title = "GLM model",
                                            width = NULL,
                                            plotOutput("resp_plot_glm"),
                                            plotOutput("test_data_glm")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('gam')",
                                        box(title = "GAM model",
                                            width = NULL,
                                            plotOutput("resp_plot_gam"),
                                            plotOutput("test_data_gam")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('dm')",
                                        box(title = "DM model",
                                            width = NULL,
                                            plotOutput("resp_plot_dm"),
                                            plotOutput("test_data_dm")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('bc')",
                                        box(title = "BC model",
                                            width = NULL,
                                            plotOutput("resp_plot_bc"),
                                            plotOutput("test_data_bc")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('mx')",
                                        box(title = "MX model",
                                            width = NULL,
                                            plotOutput("resp_plot_mx"),
                                            plotOutput("test_data_mx")
                                        )
                                      )
                             ),
                             tabPanel("Model Summary Sp2",
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('glm')",
                                        box(title = "GLM model",
                                            width = NULL,
                                            plotOutput("modelPlot_glm2"),
                                            downloadButton("downloadPdf_glmmodel2", "Download PDF"),
                                            verbatimTextOutput("modelSummary_glm2")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('gam')",
                                        box(title = "GAM model",
                                            width = NULL,
                                            plotOutput("modelPlot_gam2"),
                                            downloadButton("downloadPdf_gammodel2", "Download PDF"),
                                            verbatimTextOutput("modelSummary_gam2")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('dm')",
                                        box(title = "DM model",
                                            width = NULL,
                                            plotOutput("modelPlot_dm2"),
                                            downloadButton("downloadPdf_dmmodel2", "Download PDF"),
                                            verbatimTextOutput("modelSummary_dm2")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('bc')",
                                        box(title = "BC model",
                                            width = NULL,
                                            plotOutput("modelPlot_bc2"),
                                            downloadButton("downloadPdf_bcmodel2", "Download PDF"),
                                            verbatimTextOutput("modelSummary_bc2")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('mx')",
                                        box(title = "MX model",
                                            width = NULL,
                                            plotOutput("modelPlot_mx2"),
                                            downloadButton("downloadPdf_mxmodel2", "Download PDF"),
                                            verbatimTextOutput("modelSummary_mx2")
                                        )
                                      )
                             ),
                             tabPanel("Model responses Sp2",
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('glm')",
                                        box(title = "GLM model",
                                            width = NULL,
                                            plotOutput("resp_plot_glm2"),
                                            plotOutput("test_data_glm2")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('gam')",
                                        box(title = "GAM model",
                                            width = NULL,
                                            plotOutput("resp_plot_gam2"),
                                            plotOutput("test_data_gam2")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('dm')",
                                        box(title = "DM model",
                                            width = NULL,
                                            plotOutput("resp_plot_dm2"),
                                            plotOutput("test_data_dm2")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('bc')",
                                        box(title = "BC model",
                                            width = NULL,
                                            plotOutput("resp_plot_bc2"),
                                            plotOutput("test_data_bc2")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.model_niche.includes('mx')",
                                        box(title = "MX model",
                                            width = NULL,
                                            plotOutput("resp_plot_mx2"),
                                            plotOutput("test_data_mx2")
                                        )
                                      )
                             ),
                             tabPanel("Points",
                                      tags$h3(style = "color: black; font-size: 16px;", "Species 1"),
                                      leafletOutput("map_sp1"),
                                      tags$h3(style = "color: black; font-size: 16px;", "Species 2"),
                                      leafletOutput("map_sp2")
                             ),
                             tabPanel("Hypothesis testing",
                                      conditionalPanel(
                                        condition = "input.checkbox_opciones.includes('1')",
                                        box(title = "MX model",
                                            width = NULL,
                                            plotOutput("plot_idtest"),
                                            verbatimTextOutput("summary_idtest")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.checkbox_opciones.includes('2')",
                                        box(title = "MX model",
                                            width = NULL,
                                            plotOutput("plot_bctest"),
                                            verbatimTextOutput("summary_bctest")
                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.checkbox_opciones.includes('3')",
                                        box(title = "MX model",
                                            width = NULL,
                                            plotOutput("plot_sym"),
                                            verbatimTextOutput("summary_sym")
                                        )
                                      )
                             ),
                             tabPanel("Ecospat test",
                                      plotOutput("plot1"),
                                      conditionalPanel(
                                        condition = "output.plot1 !== undefined && output.plot1 !== null",
                                        downloadButton("downloadPdf_ecospat", "Download PDF")
                                      ),
                                      verbatimTextOutput("summary_nicheover"),
                                      plotOutput("plot_rbl"),
                                      conditionalPanel(
                                        condition = "output.plot_rbl !== undefined && output.plot_rbl !== null",
                                        downloadButton("downloadPdf_rbl", "Download PDF")
                                      ),
                                      verbatimTextOutput("summary_rbl")
                             )
                           )) #box
                  )#column
                  ###cambio aqui resultados
                ) #fluidrow
              ) #fluidpage
      ), #tabitem
      
      
      
      #################################
      #############################################
      #######################################################
      ########################################################Circuit Theory Analysis
      # TAB "tab14" (under "Functional Connectivity" > "Connectivity Circuit theory"):
      # Ecological connectivity via circuit theory (gdistance). Takes occurrence points and
      # a potential-distribution raster (from biomod2) and computes the modeled ecological
      # "flow"/connectivity surface between populations, downloadable as .asc or PDF.
      tabItem(
        tabName = "tab14",
        fluidPage(
          titlePanel("Ecological connectivity"),
          
          fluidRow(
            column(
              width = 4,
              box(
                width = NULL,
                title = div("Environmental and biological data", 
                            tags$i(class = "fas fa-question-circle", 
                                   "data-toggle" = "tooltip", 
                                   "title" = "Section where you can upload the geographic distribution data and the potential distribution map necessary to perform the connectivity analysis, which allows you to obtain the ecological flow of your species. This analysis requires high computing power, see the user manual for more details.")),
                
                # Cargar datos de distribución geográfica
                fileInput("points_connectivity", 
                          div("Geographic distribution data", 
                              tags$i(class = "fas fa-question-circle", 
                                     "data-toggle" = "tooltip", 
                                     "title" = "Upload the database with points of presence of your study species (.csv)")), 
                          accept = ".csv", multiple = FALSE),
                
                # Cargar el mapa de distribución potencial
                fileInput("pot_map_connectivity", 
                          div("Potential distribution map", 
                              tags$i(class = "fas fa-question-circle", 
                                     "data-toggle" = "tooltip", 
                                     "title" = "Upload the file with the environmental distribution of your species. It is the .tif file that contains the consensus of the models used in the biomod2 section. Allowed formats are '.tiff','.tif', '.asc' and '.bil'.")), 
                          accept = c('.tiff', '.tif', '.asc', '.bil')),
                
                # Botón para ejecutar el análisis de conectividad
                actionButton("run_connectivity", "Run Analysis")
              ) # box
            ), # column
            
            column(
              width = 8,
              box(
                width = NULL,
                title = "Ecological Flow Map", 
                
                # Salida gráfica del mapa de conectividad
                plotOutput("connectivity_output"),
                
                # Botón de descarga condicional para exportar el mapa en PDF
                # NOTE: the second half of this condition is missing the "output." prefix
                # (should likely be "output.connectivity_output !== null"); as written,
                # "connectivity_output" refers to a non-existent bare JS variable, which
                # is always undefined/falsy in this context of the boolean expression.
                # Left unchanged since fixing UI logic is out of scope here.
                conditionalPanel(
                  condition = "output.connectivity_output !== undefined && connectivity_output !== null",
                  downloadButton("download_asc_connec", "Download Connectivity Map (.asc)"),
                  downloadButton("download_pdf_connec", "Download Map as PDF", disabled = FALSE)
                )
              ) # box
            ) # column
          ) # fluidRow
        ) # fluidPage
      ), # tabItem
      
      #################################
      #############################################
      #######################################################
      #########################################################
      
      # TAB "invert_raster" (under "Functional Connectivity" > "Map Inverter"): inverts the
      # values of a raster (e.g. turns a suitability surface into a resistance surface, or
      # vice versa) - a common pre-processing step before circuit-theory or LCP corridor
      # analysis, which need "resistance to movement" rather than "habitat suitability".
      tabItem(
        tabName = "invert_raster",
        fluidPage(
          titlePanel("Map Inverter"),
          column(width = 4,
                 box(
                   title = div("Databases", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "This section allows you to ... Below you can upload the necessary files.")),
                   width = NULL,
                   fileInput("invertRasterFile", "Select ASC file to invert", accept = c('.tiff','.tif', '.asc', '.bil')),
                   actionButton("invertRaster", "Invert Raster"),
                   downloadButton("downloadInvertedRaster", "Download Inverted Raster (.asc)"),
                   uiOutput("invertProgress") # Progress bar
                 ) #box
          ), #column
          column(width = 8,
                 box(
                   title = div("Loaded Raster Map", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Visualization of the loaded raster map.")),
                   width = NULL,
                   plotOutput("loadedRasterPlot")), #box
                 box(
                   title = div("Inverted Raster Map", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = "Visualization of the Inverted Raster Map.")),
                   width = NULL,
                   plotOutput("invertedRasterPlot")) #box
          ) # column
        ) #fluidpagee
      ), #tabitem
      #########################################################
      #################################
      #############################################
      #######################################################       
      # TAB "lcp_analysis" (under "Functional Connectivity" > "LCP Corridors"): Least Cost
      # Path corridor analysis. Given a set of coordinates and a resistance raster, finds
      # the lowest-resistance path(s) connecting the points (wildlife corridors) and lets
      # the user download the corridor routes (.csv), the corridor raster (.asc) and a
      # PDF map.
      tabItem(
        tabName = "lcp_analysis",
        fluidPage(
          titlePanel("LCP Corridors"),
          
          fluidRow(
            column(
              width = 4,
              box(
                title = div("Databases", 
                            tags$i(class = "fas fa-question-circle", 
                                   "data-toggle" = "tooltip", 
                                   "title" = "This section allows you to upload the necessary files for the Least Cost Path (LCP) corridor analysis.")),
                width = NULL,
                
                # Entrada de archivo CSV para coordenadas
                fileInput("pointsCSV", "Coordinates CSV for LCP", accept = c(".csv")),
                
                # Entrada de archivo para el raster de resistencia con múltiples formatos permitidos
                fileInput("resistanceRasterLCP", "Resistance Raster for LCP", 
                          accept = c('.asc', '.tif', '.tiff', '.bil')),
                
                # Botón para ejecutar el análisis
                actionButton("runLCP", "Run Corridor Analysis"),
                br(), br(),
                
                # Botones de descarga
                downloadButton("downloadRoutesCSV", "Download Corridor Information (.csv)"),
                downloadButton("downloadLCPMapASC", "Download LCP Map (.asc)"),
                downloadButton("downloadCorridorsPDF", "Download Corridors Map (PDF)")
              ) # box
            ), # column
            
            column(
              width = 8,
              box(
                title = div("Resistance Map with Important Corridors", 
                            tags$i(class = "fas fa-question-circle", 
                                   "data-toggle" = "tooltip", 
                                   "title" = "Visualization of the resistance map with identified important corridors.")),
                width = NULL,
                
                # Salida gráfica para el mapa de resistencia y corredores
                plotOutput("resistancePlot"),
                br(),
                
                # Tabla con información de los corredores generados
                tableOutput("routesTable"),
                br(),
                
                # Barra de progreso del análisis
                uiOutput("lcpProgress")
              ) # box
            ) # column
          ) # fluidRow
        ) # fluidPage
      ) # tabItem
      
      
      
      #################################
      #############################################
      #######################################################
      #########################################################
      
    ) #tabitems
  )
)

# ====================================
# Server logic CORREGIDO
# ====================================

# --- Modulo de corroboracion cruzada GBIF vs VertNet ---
# Contrasta cada registro filtrado de GBIF contra VertNet: si existe un
# registro independiente de la misma especie a <= radius_km, se marca como
# corroborado. La API de VertNet es intermitente, asi que una falla de
# conexion se distingue de "sin coincidencia" en vez de tratarse como lo mismo.
haversine_km <- function(lat1, lon1, lat2, lon2) {
  R <- 6371
  rad <- pi / 180
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  2 * R * asin(pmin(1, sqrt(a)))
}

vertnet_corroborate <- function(species_name, occ_df, radius_km = 50) {
  status <- rep(NA_character_, nrow(occ_df))

  vn <- tryCatch(
    rvertnet::searchbyterm(scientificname = species_name, limit = 5000, messages = FALSE),
    error = function(e) NULL
  )

  if (is.null(vn) || is.null(vn$data) || nrow(vn$data) == 0) {
    status[] <- if (is.null(vn)) "VertNet no disponible" else "Sin registros en VertNet"
    return(list(status = status, n_vertnet = 0))
  }

  vd <- vn$data
  latcol <- grep("^decimallat", colnames(vd), ignore.case = TRUE, value = TRUE)[1]
  loncol <- grep("^decimallon", colnames(vd), ignore.case = TRUE, value = TRUE)[1]

  if (is.na(latcol) || is.na(loncol)) {
    status[] <- "Sin coordenadas utilizables en VertNet"
    return(list(status = status, n_vertnet = nrow(vd)))
  }

  vd[[latcol]] <- as.numeric(vd[[latcol]])
  vd[[loncol]] <- as.numeric(vd[[loncol]])
  vd <- vd[!is.na(vd[[latcol]]) & !is.na(vd[[loncol]]), ]

  if (nrow(vd) == 0) {
    status[] <- "Sin coordenadas utilizables en VertNet"
    return(list(status = status, n_vertnet = 0))
  }

  for (i in seq_len(nrow(occ_df))) {
    d <- haversine_km(occ_df$decimalLatitude[i], occ_df$decimalLongitude[i],
                       vd[[latcol]], vd[[loncol]])
    status[i] <- if (min(d) <= radius_km) "Corroborado" else "Sin coincidencia cercana"
  }

  list(status = status, n_vertnet = nrow(vd))
}

# --- Modulo de plausibilidad biologica/climatica ---
# Descarga bioclimaticas globales de WorldClim y marca como "Atypical"
# cualquier registro cuyo clima se salga del rango tipico observado en la
# propia muestra de la especie (regla de Tukey, 1.5*IQR). No usa un LLM:
# es deteccion de outliers climaticos, transparente y reproducible.
climate_plausibility <- function(occ_df, res = 10, min_n = 5) {
  n <- nrow(occ_df)
  if (n < min_n) {
    return(list(status = rep("Muestra insuficiente", n), detail = rep("", n)))
  }

  bio <- tryCatch(
    geodata::worldclim_global(var = "bio", res = res,
                               path = file.path(getwd(), "geodata_cache")),
    error = function(e) NULL
  )
  if (is.null(bio)) {
    return(list(status = rep("Clima no disponible", n), detail = rep("", n)))
  }

  var_idx <- c(1, 5, 6, 12)
  labels <- c("Annual Mean Temperature (C)", "Max Temperature Warmest Month (C)",
              "Min Temperature Coldest Month (C)", "Annual Precipitation (mm)")

  pts <- occ_df[, c("decimalLongitude", "decimalLatitude")]
  vals <- terra::extract(bio[[var_idx]], pts)[, -1, drop = FALSE]
  colnames(vals) <- labels

  bounds <- lapply(vals, function(x) {
    q <- stats::quantile(x, probs = c(0.25, 0.75), na.rm = TRUE)
    iqr <- q[2] - q[1]
    c(lower = unname(q[1] - 1.5 * iqr), upper = unname(q[2] + 1.5 * iqr))
  })

  status <- character(n)
  detail <- character(n)
  for (i in seq_len(n)) {
    reasons <- character(0)
    for (v in labels) {
      x <- vals[i, v]
      if (is.na(x)) next
      b <- bounds[[v]]
      if (x < b["lower"] || x > b["upper"]) {
        reasons <- c(reasons, sprintf("%s = %.1f (typical %.1f to %.1f)", v, x, b["lower"], b["upper"]))
      }
    }
    if (length(reasons) == 0) {
      status[i] <- "Typical"
    } else {
      status[i] <- "Atypical"
      detail[i] <- paste(reasons, collapse = "; ")
    }
  }

  list(status = status, detail = detail)
}

# --- Resumen en lenguaje natural de la limpieza de ocurrencias ---
# Traduce los conteos de CoordinateCleaner y de vertnet_corroborate a un
# parrafo legible para el reporte, sin depender de un LLM externo.
summarize_cleaning_report <- function(species_name, n_raw, sumflag, vn = NULL, clim = NULL) {
  reasons <- c(
    .val = "invalid coordinates",
    .equ = "identical latitude/longitude values",
    .zer = "coordinates at zero",
    .cap = "coordinates matching a country capital",
    .cen = "coordinates matching a country centroid",
    .con = "coordinates outside the stated country"
  )

  n_flagged <- unname(sumflag[".summary"])
  n_clean <- n_raw - n_flagged

  reason_counts <- sumflag[names(reasons)]
  reason_counts <- reason_counts[!is.na(reason_counts) & reason_counts > 0]
  reason_text <- if (length(reason_counts) == 0) {
    "No coordinate quality issues were detected."
  } else {
    parts <- paste0(reason_counts, " for ", reasons[names(reason_counts)])
    paste0("The most common issues were: ", paste(parts, collapse = "; "), ".")
  }

  base <- sprintf(
    paste0("Of %d records retrieved from GBIF for %s, %d (%.0f%%) passed automated ",
           "coordinate quality checks and %d were flagged as unreliable. %s"),
    n_raw, species_name, n_clean, 100 * n_clean / n_raw, n_flagged, reason_text
  )

  if (!is.null(vn) && vn$n_total > 0) {
    n_corrob <- sum(vn$status == "Corroborado")
    n_nomatch <- sum(vn$status == "Sin coincidencia cercana")
    n_unavail <- vn$n_total - n_corrob - n_nomatch

    if (n_corrob + n_nomatch == 0) {
      vn_text <- paste("VertNet cross-corroboration could not be completed for any record",
                        "in this session (service unavailable or no records for this species).")
    } else {
      share <- n_corrob / (n_corrob + n_nomatch)
      confidence <- if (share >= 0.7) "high" else if (share >= 0.3) "moderate" else "low"
      vn_text <- sprintf(
        paste0("Of the final filtered dataset, %d of %d records were independently ",
               "corroborated by a nearby VertNet record (%d had no nearby match%s). ",
               "Overall confidence in this dataset is %s."),
        n_corrob, n_corrob + n_nomatch, n_nomatch,
        if (n_unavail > 0) sprintf("; %d could not be checked", n_unavail) else "",
        confidence
      )
    }
    base <- paste(base, vn_text)
  }

  if (!is.null(clim)) {
    n_typical <- sum(clim$status == "Typical")
    n_atypical <- sum(clim$status == "Atypical")
    n_checked <- n_typical + n_atypical

    clim_text <- if (n_checked == 0) {
      "Climatic plausibility could not be assessed (WorldClim data unavailable or sample too small)."
    } else if (n_atypical == 0) {
      "All records fall within the typical climatic range observed for this sample."
    } else {
      sprintf(
        paste0("%d of %d records have a temperature or precipitation atypical for the rest ",
               "of the sample and may warrant manual review before forensic use."),
        n_atypical, n_checked
      )
    }
    base <- paste(base, clim_text)
  }

  base
}

# --- Resumen en lenguaje natural del area de idoneidad ---
summarize_area_result <- function(area_suitable_km2, area_total_km2, threshold) {
  pct <- if (area_total_km2 > 0) 100 * area_suitable_km2 / area_total_km2 else NA
  sprintf(
    paste0("At a suitability threshold of %.2f, %.1f km2 are predicted as suitable habitat, ",
           "representing %.1f%% of the mapped extent (%.1f km2 total)."),
    threshold, area_suitable_km2, pct, area_total_km2
  )
}

# --- Resumen en lenguaje natural de ganancias y perdidas ---
summarize_gains_losses <- function(gain_km2, loss_km2, pres_km2, fut_km2) {
  net <- fut_km2 - pres_km2
  direction <- if (net > 0) "an overall expansion" else if (net < 0) "an overall contraction" else "no net change"
  pct_change <- if (pres_km2 > 0) 100 * net / pres_km2 else NA
  sprintf(
    paste0("Comparing the two maps, the species is projected to gain %.1f km2 of new suitable habitat and lose ",
           "%.1f km2 of currently suitable habitat, resulting in %s of %.1f km2 ",
           "(from %.1f km2 to %.1f km2, a %.1f%% change)."),
    gain_km2, loss_km2, direction, abs(net), pres_km2, fut_km2, pct_change
  )
}

# --- Resumen en lenguaje natural del analisis de Partial ROC ---
interpret_partial_roc <- function(pROC_summary) {
  auc <- unname(pROC_summary["Mean_AUC"])
  ratio <- unname(pROC_summary["Mean_pAUC_ratio_at_5%"])
  pval <- unname(pROC_summary["P_value"])
  significant <- !is.na(pval) && pval < 0.05

  verdict <- if (significant && !is.na(ratio) && ratio > 1) {
    "performs significantly better than a random prediction"
  } else if (!significant) {
    "is not significantly different from a random prediction"
  } else {
    "does not clearly outperform a random prediction"
  }

  sprintf(
    paste0("Across bootstrap iterations, the model achieved a mean AUC of %.3f and a mean ",
           "partial-AUC ratio of %.2f (p = %.4f), meaning the model %s. ",
           "A ratio greater than 1 with p < 0.05 indicates the model discriminates suitable ",
           "from unsuitable areas better than chance, following Peterson et al. (2008)."),
    auc, ratio, pval, verdict
  )
}

  # ============================================================================
  # SERVER LOGIC
  # ============================================================================
  # This is where the app actually does its work. `input` holds the current value of
  # every widget defined in the UI above (e.g. input$envRun is the "Obtain data" button
  # click count); `output` is where rendered plots/tables/text get assigned so the UI can
  # display them; `session` gives access to the current user's browser session. Almost
  # everything below is either an observeEvent() block (runs some code whenever a given
  # button is clicked / input changes) or an output$xxx <- render...() block (recomputes
  # a specific output whenever the reactive values it depends on change).
  server <- function(input, output, session) {

  # Small pieces of state shared across observers/outputs for the connectivity/corridor
  # analyses (holds the last computed raster/routes so later steps - e.g. downloads - can
  # reuse them without recomputing).
  # ✅ Variables reactivas bien definidas
  reactiveRaster <- reactiveVal(NULL)
  routes_data <- reactiveVal(NULL)
  route_list <- reactiveVal(list())
  corridors_raster <- reactiveVal(NULL)

  #### empieza environmental
  # Dynamically builds one threshold slider per ensemble metric the user picked in the
  # biomod2 tab (input$ensembleMetrics), since the number of metrics - and therefore the
  # number of sliders needed - isn't known until the user selects them.
  output$threshold_ui <- renderUI({

  req(input$ensembleMetrics)

  lapply(input$ensembleMetrics, function(metric) {

    sliderInput(
      inputId = paste0("threshold_", metric),
      label = paste("Threshold for", metric),
      min = 0,
      max = 1,
      value = 0.4,
      step = 0.1
    )

  }) |> tagList()

})


  # Triggered by the "Obtain data" button on the Environmental Data tab (mode 1: global
  # WorldClim / mode 2: WorldClim by country). Validates that the required "Identifier"
  # text field(s) were filled in (needed to name the saved files), then downloads the
  # WorldClim layers and optionally crops/saves them further down in this block.
  observeEvent(input$envRun, {

    # The next several nested if/else blocks are all input validation: for every
    # combination of "mode" (global/country) x "crop option" x "save option" that
    # requires an identifier text field, check that the relevant identifier was actually
    # typed in; if not, show an error modal and stop before touching the network/disk.
    # Only once all the relevant identifiers check out does execution reach the
    # tryCatch({...}) below that actually downloads data.
    if (input$options_env_mode == 1 && input$options_crop_global == 1 && input$save_data == 1 && !is.character(input$identifier_env) || input$options_env_mode == 1 && input$options_crop_global == 1 && input$save_data == 1 && input$identifier_env == "" || input$options_env_mode == 1 && input$options_crop_global == 2 && input$save_data_env == 1 && !is.character(input$identifier_env) || input$options_env_mode == 1 && input$options_crop_global == 2 && input$save_data_env == 1 && input$identifier_env == "") {
      showModal(modalDialog(
        title = "Error",
        "To continue you have to fill out the Identifier field, this helps to store the data in order and avoid its loss."
      ))
    } else {
      
      if (input$options_env_mode == 1 && input$options_crop_global == 2 && input$save_data_env == 1 && (!is.character(input$identifier_env_crop)) || input$options_env_mode == 1 && input$options_crop_global == 2 && input$save_data_env == 1 && input$identifier_env_crop == "" || input$options_env_mode == 1 && input$options_crop_global == 2 && input$save_data_env == 2 && (!is.character(input$identifier_env_crop)) || input$options_env_mode == 1 && input$options_crop_global == 2 && input$save_data_env == 2 && input$identifier_env_crop == "") {
        showModal(modalDialog(
          title = "Error",
          "To continue you have to fill out the Identifier field, this helps to store the data in order and avoid its loss."
        ))
      } else {
        
        if (input$options_env_mode == 2 && !is.character(input$country_env) || input$options_env_mode == 2 && input$country_env == "" || input$options_env_mode == 2 && input$options_crop == 1 && input$save_data == 1 && !is.character(input$identifier_country) || input$options_env_mode == 2 && input$options_crop == 1 && input$save_data == 1 && input$identifier_country == "" || input$options_env_mode == 2 && input$options_crop == 2 && input$save_data_env == 1 &&  !is.character(input$identifier_country) || input$options_env_mode == 2 && input$options_crop == 2 && input$save_data_env == 1 && input$identifier_country == "") {
          showModal(modalDialog(
            title = "Error",
            "Please make sure you have filled out the country field and provided an identifier."
          ))
        } else {
          
          if (input$options_env_mode == 2 && input$options_crop == 2 && input$save_data_env == 1 && (!is.character(input$identifier_country_crop)) || input$options_env_mode == 2 && input$options_crop == 2 && input$save_data_env == 1 && input$identifier_country_crop == "" || input$options_env_mode == 2 && input$options_crop == 2 && input$save_data_env == 2 && (!is.character(input$identifier_country_crop)) || input$options_env_mode == 2 && input$options_crop == 2 && input$save_data_env == 2 && input$identifier_country_crop == "") {
            showModal(modalDialog(
              title = "Error",
              "To continue you have to fill out the Identifier field, this helps to store the data in order and avoid its loss."
            ))
          } else {
            
            tryCatch({  
              
              
              resolution_selection <- c(10, 5, 2.5, 0.5)[as.numeric(input$resoltion_env)]

              # ---- Mode 1: global WorldClim download ----
              # Downloads the chosen variable at the chosen resolution for the whole
              # world, plots it, optionally saves each layer as .asc, and if a bounding
              # box (xmin/xmax/ymin/ymax) was requested, crops the global layers to it and
              # saves/plots the cropped version too.
              if (input$options_env_mode == 1) {

                withProgress(message = 'Doing important stuff...', value = 0, {
                  total_iterations_glo <- 1
                  total_progress_glo <- 1
                  # Aquí va el código para realizar el análisis
                  # Actualiza el valor de la barra de progreso en porcentaje
                  for (i in 1:total_iterations_glo) {
                    env_dat_all <- try(worldclim_global(var=input$varclim_options, res=resolution_selection, path = "./"), silent = TRUE)
                    
                    if (inherits(env_dat_all, "try-error") || is.null(env_dat_all)) {
                      showModal(modalDialog(
                        title = "Error",
                        "Failed to download WorldClim global data. Please check your internet connection or try again later.",
                        easyClose = TRUE,
                        footer = NULL
                      ))
                    } else {
                      
                      incProgress(1/10, detail = "Ploting...")
                      incProgress(1/10, detail = "Ploting...")
                      
                      output$env_plot_all <- renderPlot({
                        plot(env_dat_all)
                      })
                      # Guardar cada capa con su nombre original en formato ASC
                      if (input$options_crop_global == 1 && input$save_data == 1 || input$options_crop_global == 2 && input$save_data_env == 1 ) {
                        for (i in 1:nlyr(env_dat_all)) {
                          writeRaster(env_dat_all[[i]], filename = paste0(names(env_dat_all)[i], input$identifier_env, ".asc"), overwrite=TRUE)
                        }
                      } #save
                      incProgress(1/10, detail = "Ploting...")
                      incProgress(1/10, detail = "Ploting...")
                      incProgress(1/10, detail = "Ploting...")
                      incProgress(1/10, detail = "Ploting...")
                      
                      if (input$options_crop_global == 2) {
                        xmin <- as.numeric(input$xmin)
                        xmax <- as.numeric(input$xmax)
                        ymin <- as.numeric(input$ymin)
                        ymax <- as.numeric(input$ymax)
                        env_dat_crop_all <- try(crop(env_dat_all, extent(xmin, xmax, ymin, ymax)), silent = TRUE)
                        
                        incProgress(1/10, detail = "Ploting...")
                        incProgress(1/10, detail = "Ploting...")
                        
                        if (inherits(env_dat_crop_all, "try-error") || is.null(env_dat_crop_all)) {
                          showModal(modalDialog(
                            title = "Error",
                            "Failed to crop the data. Please check your inputs and try again.",
                            easyClose = TRUE,
                            footer = NULL
                          ))
                        } else {
                          output$env_plot_crop_all <- renderPlot({
                            plot(env_dat_crop_all)
                            
                          })
                          # Guardar cada capa con su nombre original y añadiendo "finales"
                          if (input$options_crop_global == 2 && input$save_data_env == 1 || input$options_crop_global == 2 && input$save_data_env == 2) {
                            for (i in 1:nlyr(env_dat_crop_all)) {
                              writeRaster(env_dat_crop_all[[i]], filename = paste0(names(env_dat_all)[i], input$identifier_env_crop, "_crop_lat_lon.asc"))
                            }
                          } #save
                          
                        }
                      }
                    }
                    incProgress(1/10, detail = "Ploting...")
                    incProgress(1/10, detail = "Ploting...")
                    incProgress(total_progress_glo, detail = "Proceso completado")
                  }
                }) #withprogress
              }
              
              # ---- Mode 2: WorldClim by country ----
              # Same idea as mode 1 but downloads data already clipped to the named
              # country (geodata::worldclim_country) instead of the whole globe, with the
              # same optional further crop/save/plot steps.
              if (input$options_env_mode == 2) {

                withProgress(message = 'Doing important stuff...', value = 0, {
                  total_iterations_cou <- 1
                  total_progress_cou <- 1
                  # Aquí va el código para realizar el análisis
                  # Actualiza el valor de la barra de progreso en porcentaje
                  for (i in 1:total_iterations_cou) {
                    
                    incProgress(1/10, detail = "Ploting...")
                    incProgress(1/10, detail = "Ploting...")
                    
                    env_dat <- try(worldclim_country(input$country_env, var=input$varclim_options, res=resolution_selection, path = "./"), silent = TRUE)
                    incProgress(1/10, detail = "Ploting...")
                    incProgress(1/10, detail = "Ploting...")
                    
                    if (inherits(env_dat, "try-error") || is.null(env_dat)) {
                      showModal(modalDialog(
                        title = "Error",
                        "Failed to download WorldClim data for the selected country. Please check your internet connection or try again later.",
                        easyClose = TRUE,
                        footer = NULL
                      ))
                    } else {
                      output$env_plot_country <- renderPlot({
                        plot(env_dat)
                      })
                      if (input$options_crop == 1 && input$save_data == 1 || input$options_crop == 2 && input$save_data_env == 1) {
                        for (i in 1:nlyr(env_dat)) {
                          writeRaster(env_dat[[i]], filename = paste0(names(env_dat)[i], input$identifier_country, ".asc"), overwrite=TRUE)
                        }
                      } #save
                      incProgress(1/10, detail = "Ploting...")
                      incProgress(1/10, detail = "Ploting...")
                      
                      if (input$options_crop == 2) {
                        xmin <- as.numeric(input$xmin)
                        xmax <- as.numeric(input$xmax)
                        ymin <- as.numeric(input$ymin)
                        ymax <- as.numeric(input$ymax)
                        env_dat_crop <- try(crop(env_dat, extent(xmin, xmax, ymin, ymax)), silent = TRUE)
                        incProgress(1/10, detail = "Ploting...")
                        incProgress(1/10, detail = "Ploting...")
                        
                        if (inherits(env_dat_crop, "try-error") || is.null(env_dat_crop)) {
                          showModal(modalDialog(
                            title = "Error",
                            "Failed to crop the data. Please check your inputs and try again.",
                            easyClose = TRUE,
                            footer = NULL
                          ))
                        } else {
                          output$env_plot_crop <- renderPlot({
                            plot(env_dat_crop)
                          })
                          if (input$options_crop == 2 && input$save_data_env == 1 || input$options_crop == 2 && input$save_data_env == 2) {
                            for (i in 1:nlyr(env_dat_crop)) {
                              writeRaster(env_dat_crop[[i]], filename = paste0(names(env_dat_crop)[i], input$identifier_country_crop, "_crop_lat_lon.asc"))
                            }
                          } #save
                        }
                      }
                    }
                    incProgress(1/10, detail = "Ploting...")
                    
                    incProgress(1/10, detail = "Ploting...")
                    incProgress(total_progress_cou, detail = "Proceso completado")
                  }
                }) #withprogress
              }
              
              #################################################
              #################33
              #####################3
            }, error = function(e) {
              # Error handling for a bad internet connection
              if (inherits(e, "error")) {
                
                showModal(
                  modalDialog(
                    title = "Error",
                    paste("Something went wrong:", e$message),
                    easyClose = TRUE,
                    footer = NULL
                  )
                )
              }
            })  #trycatch
          } # need to
        }
      }
    } # need to
  })
  
  # Mode 3 (interactive map): builds a Leaflet map with a rectangle-drawing toolbar so the
  # user can define their own bounding box by drawing on the map instead of typing
  # lon/lat values.
  # Crear el mapa interactivo con opciones de dibujo
  output$map_envlayers <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      addDrawToolbar(
        targetGroup = "draw",
        polylineOptions = FALSE,
        polygonOptions = FALSE,
        circleOptions = FALSE,
        rectangleOptions = TRUE,
        markerOptions = FALSE,
        circleMarkerOptions = FALSE,
        editOptions = leaflet.extras::editToolbarOptions(selectedPathOptions = leaflet.extras::selectedPathOptions())
      )
  })
  
  # Capturar el rectángulo dibujado
  # Fires whenever the user finishes drawing a rectangle on the map above. Converts the
  # drawn GeoJSON coordinates into an sf polygon and stores it as "drawn_polygon" in the
  # global environment so the envRun2 handler below (and possibly other code) can read it
  # later - note this uses a global variable rather than a reactiveVal, so it persists
  # across sessions/redraws until overwritten.
  observeEvent(input$map_envlayers_draw_new_feature, {
    feature <- input$map_envlayers_draw_new_feature
    coords <- feature$geometry$coordinates[[1]]
    polygon <- st_polygon(list(do.call(rbind, lapply(coords, function(coord) c(coord[[1]], coord[[2]])))))
    assign("drawn_polygon", polygon, envir = .GlobalEnv)
  })

  # Triggered by the "Obtain data" button in interactive-map mode (options_env_mode == 3).
  # Requires a polygon to have been drawn first; downloads global WorldClim data, crops it
  # to the drawn polygon, plots and optionally saves the result.
  observeEvent(input$envRun2, {
    if (!exists("drawn_polygon")) {
      showModal(modalDialog(
        title = "Error",
        "The drawn polygon does not exist. Please draw a polygon before proceeding."
      ))
    } else {
      if (input$options_env_mode == 3 && !is.character(input$identifier_interactive) || input$options_env_mode == 3 && input$identifier_interactive == "") {
        showModal(modalDialog(
          title = "Error",
          "Please make sure you have provided an identifier."
        ))
      } else {
        tryCatch({  
          
          withProgress(message = 'Doing important stuff...', value = 0, {
            total_iterations_int <- 1
            total_progress_int <- 1
            # Aquí va el código para realizar el análisis
            # Actualiza el valor de la barra de progreso en porcentaje
            for (i in 1:total_iterations_int) {
              
              resolution_selection <- c(10, 5, 2.5, 0.5)[as.numeric(input$resoltion_env)]
              incProgress(1/10, detail = "Ploting...")
              incProgress(1/10, detail = "Ploting...")
              
              if (input$options_env_mode == 3) {
                env_dat_allm <- try(worldclim_global(var=input$varclim_options, res=resolution_selection, path = "./"), silent = TRUE)
                
                if (inherits(env_dat_allm, "try-error") || is.null(env_dat_allm)) {
                  showModal(modalDialog(
                    title = "Error",
                    "Failed to download WorldClim global data. Please check your internet connection or try again later.",
                    easyClose = TRUE,
                    footer = NULL
                  ))
                } else {
                  
                  incProgress(1/10, detail = "Ploting...")
                  incProgress(1/10, detail = "Ploting...")
                  incProgress(1/10, detail = "Ploting...")
                  
                  if (exists("drawn_polygon")) {
                    env_dat_crop_allm <- try(crop(env_dat_allm, vect(drawn_polygon)), silent = TRUE)
                    incProgress(1/10, detail = "Ploting...")
                    incProgress(1/10, detail = "Ploting...")
                    
                    if (inherits(env_dat_crop_allm, "try-error") || is.null(env_dat_crop_allm)) {
                      showModal(modalDialog(
                        title = "Error",
                        "Failed to crop the data. Please check your inputs and try again.",
                        easyClose = TRUE,
                        footer = NULL
                      ))
                    } else {
                      output$env_plot_crop_all_map <- renderPlot({
                        plot(env_dat_crop_allm)
                      })
                      
                      if (input$save_data_env_inter == 1) {
                        for (i in 1:nlyr(env_dat_crop_allm)) {
                          writeRaster(env_dat_crop_allm[[i]], filename = paste0(names(env_dat_crop_allm)[i], input$identifier_interactive, "_map.asc"))
                        }
                      } #save
                      incProgress(1/10, detail = "Ploting...")
                      incProgress(1/10, detail = "Ploting...")
                    }
                  }
                }
              }
              
              incProgress(1/10, detail = "Ploting...")
              incProgress(total_progress_int, detail = "Proceso completado")
            }
          }) #withprogress
          
        }, error = function(e) {
          # Error handling for a bad internet connection
          if (inherits(e, "error")) {
            
            showModal(
              modalDialog(
                title = "Error",
                paste("Something went wrong:", e$message),
                easyClose = TRUE,
                footer = NULL
              )
            )
          }
        })  #trycatch
      } #drawn 
    } #identifier
  })
  
  
  #################3#########33
  #########################
  ############################3 mask con econiches
  # Triggered by "Process and Mask Layers p" (country-mode masking). Downloads WorldClim
  # data for the given country, then uses the uploaded .asc mask file to crop/mask those
  # layers (resampling the mask to match the WorldClim grid first) and saves each masked
  # layer as a GeoTIFF.
  observeEvent(input$process_mask_eco, {

    if (!is.character(input$country_env) || input$country_env == "") {
      showModal(modalDialog(
        title = "Error",
        "You have to indicate a country to continue."
      ))
    } else {
      
      withProgress(message = 'Doing important stuff...', value = 0, {
        total_iterations_mask_eco <- 1
        total_progress_mask_eco <- 1
        # Aquí va el código para realizar el análisis
        # Actualiza el valor de la barra de progreso en porcentaje
        for (i in 1:total_iterations_mask_eco) {
          
          
          tryCatch({    
            
            if (is.null(input$mask_file_eco)) {
              showModal(modalDialog(
                title = "Error",
                "You need to upload a database to continue."
              ))
            } else {
              
              
              resolution_selection <- c(10, 5, 2.5, 0.5)[as.numeric(input$resoltion_env)]
              
              if (input$options_env_mode == 2) {
                env_dat_all <- try(worldclim_country(input$country_env, var=input$varclim_options, res=resolution_selection, path = "./"), silent = TRUE)
                
                if (inherits(env_dat_all, "try-error") || is.null(env_dat_all)) {
                  showModal(modalDialog(
                    title = "Error",
                    "Failed to download WorldClim global data. Please check your internet connection or try again later.",
                    easyClose = TRUE,
                    footer = NULL
                  ))
                } else {
                  
                  # condición global me falta me faltan ambas alv
                  env_dat_all <- worldclim_country(input$country_env, var=input$varclim_options, res=resolution_selection, path = "./")
                  output$env_plot_all_mask <- renderPlot({
                    plot(env_dat_all)
                  })
                  env_dat_all <- stack(env_dat_all)
                  incProgress(1/10, detail = "Analyzing...")
                  
                  
                  # Cargar la máscara
                  mask <- raster(input$mask_file_eco$datapath)
                  incProgress(1/10, detail = "Analyzing...")
                  
                  # Ajustar la máscara para que tenga la misma extensión y resolución que las capas
                  
                  mask_resampled <- projectRaster(mask, env_dat_all, method = "bilinear")
                  incProgress(1/10, detail = "Analyzing...")
                  incProgress(1/10, detail = "Analyzing...")
                  
                  
                  # Aplicar la máscara ajustada
                  hisp.env_masked <- mask(env_dat_all, mask_resampled)
                  incProgress(1/10, detail = "Analyzing...")
                  
                  
                  # Guardar cada capa individualmente
                  for (i in 1:nlayers(hisp.env_masked)) {
                    layer_name <- names(hisp.env_masked)[i]
                    writeRaster(hisp.env_masked[[i]], filename = paste0(layer_name, ".tif"), format = "GTiff", overwrite = TRUE)
                  }
                  
                  output$env_plot_mask__eco <- renderPlot({
                    plot(hisp.env_masked)
                  })
                  
                }
              }}
            
          }, error = function(e) {
            # Error handling for a bad internet connection
            if (inherits(e, "error")) {
              
              showModal(
                modalDialog(
                  title = "Error",
                  paste("Something went wrong:", e$message),
                  easyClose = TRUE,
                  footer = NULL
                )
              )
            }
          })  #trycatch
          incProgress(1/10, detail = "Ploting...")
          incProgress(total_progress_mask_eco, detail = "Proceso completado")
        }
      }) #withprogress
      
    } #showmodal country
  })
  
  
  
  
  #################3#########33
  #########################
  ############################3 mask con econiches
  
  ### mask and my own files
  # Triggered by "Process and Mask Layers" (own-files mode). Same masking idea as above,
  # but here the environmental layers themselves are user-uploaded .asc files rather than
  # a WorldClim download; stacks them, resamples the uploaded mask to match, applies it,
  # and writes each masked layer as GeoTIFF.
  observeEvent(input$process_mask, {

    withProgress(message = 'Doing important stuff...', value = 0, {
      total_iterations_mask <- 1
      total_progress_mask <- 1
      # Aquí va el código para realizar el análisis
      # Actualiza el valor de la barra de progreso en porcentaje
      for (i in 1:total_iterations_mask) {
        
        
        tryCatch({    
          
          if (is.null(input$mask_file) || is.null(input$layers_set)) {
            showModal(modalDialog(
              title = "Error",
              "You need to upload a database to continue."
            ))
          } else {
            
            # Cargar las capas de WorldClim
            bio_files <- input$layers_set$datapath
            incProgress(1/10, detail = "Analyzing...")
            bio_rasters <- lapply(bio_files, raster)
            incProgress(1/10, detail = "Analyzing...")
            hisp.env <- stack(bio_rasters)
            incProgress(1/10, detail = "Analyzing...")
            
            # Asignar nombres a las capas del stack
            names(hisp.env) <- sub("\\.asc$", "", basename(input$layers_set$name))
            incProgress(1/10, detail = "Analyzing...")
            
            # Cargar la máscara
            mask <- raster(input$mask_file$datapath)
            incProgress(1/10, detail = "Analyzing...")
            
            # Ajustar la máscara para que tenga la misma extensión y resolución que las capas
            
            mask_resampled <- projectRaster(mask, hisp.env, method = "bilinear")
            incProgress(1/10, detail = "Analyzing...")
            incProgress(1/10, detail = "Analyzing...")
            
            
            # Aplicar la máscara ajustada
            hisp.env_masked <- mask(hisp.env, mask_resampled)
            incProgress(1/10, detail = "Analyzing...")
            
            
            # Guardar cada capa individualmente
            for (i in 1:nlayers(hisp.env_masked)) {
              layer_name <- names(hisp.env_masked)[i]
              writeRaster(hisp.env_masked[[i]], filename = paste0(layer_name, ".tif"), format = "GTiff", overwrite = TRUE)
            }
            output$env_plot_mask_mo <- renderPlot({
              plot(hisp.env_masked)
            })
            
          }
          
        }, error = function(e) {
          # Error handling for a bad internet connection
          if (inherits(e, "error")) {
            
            showModal(
              modalDialog(
                title = "Error",
                paste("Something went wrong:", e$message),
                easyClose = TRUE,
                footer = NULL
              )
            )
          }
        })  #trycatch
        incProgress(1/10, detail = "Ploting...")
        incProgress(total_progress_mask, detail = "Proceso completado")
      }
    }) #withprogress
    
    
  })
  
  
  ########################### shape
  # Triggered by "Process and Mask Layers" in the shapefile-based cropping panel. Copies
  # the uploaded shapefile parts (.shp/.shx/.dbf/etc.) into a temp dir so they can be read
  # together with st_read(), reprojects the shapefile to match the uploaded rasters' CRS,
  # then crops+masks each uploaded raster to the shapefile boundary and writes it out as
  # .asc, plotting all resulting layers in a grid.
  observeEvent(input$shape_cut, {

    tryCatch({
      
      if (is.null(input$shape_set) || is.null(input$maskCut)) {
        showModal(modalDialog(
          title = "Error",
          "You need to upload a database to continue."
        ))
      } else {
        req(input$shape_set)
        req(input$maskCut)
        withProgress(message = 'Doing important stuff...', value = 0, {
          total_iterations_mask <- length(input$maskCut$datapath)
          total_progress_mask <- 1 / total_iterations_mask
          
          temp_dir <- tempdir()
          shape_files <- input$shape_set
          
          for (i in 1:nrow(shape_files)) {
            file.copy(shape_files$datapath[i], file.path(temp_dir, shape_files$name[i]))
          }
          
          shp_name <- tools::file_path_sans_ext(shape_files$name[grep(".shp$", shape_files$name)])
          shape_file <- st_read(dsn = temp_dir, layer = shp_name)
          shape_file <- st_transform(shape_file, crs(raster(input$maskCut$datapath[1])))
          
          output_list <- list()
          
          for (i in 1:total_iterations_mask) {
            tryCatch({
              incProgress(1 / total_iterations_mask, detail = paste("Processing layer", i))
              
              asc_file <- raster(input$maskCut$datapath[i])
              asc_crop <- crop(asc_file, shape_file)
              asc_masked <- mask(asc_crop, shape_file)
              
              output_name <- paste0(gsub(".asc$", "", input$maskCut$name[i]), input$output_maskcut, ".asc")
              
              writeRaster(asc_masked, output_name, format = "ascii")
              
              output_list[[i]] <- asc_masked
              
            }, error = function(e) {
              showModal(modalDialog(
                title = "Error",
                paste("Something went wrong with layer", i, ":", e$message),
                easyClose = TRUE,
                footer = NULL
              ))
            })
          }
          
          output$cropshp_output <- renderPlot({
            num_layers <- length(output_list)
            rows <- if (num_layers > 1) ceiling(sqrt(num_layers)) else 1
            cols <- if (num_layers > 1) ceiling(num_layers / rows) else 1
            layout(matrix(1:num_layers, nrow = rows, ncol = cols))
            
            lapply(output_list, function(raster_layer) {
              plot(raster_layer, main = names(raster_layer))
            })
          }, height = 800)
          
          incProgress(1 / total_iterations_mask, detail = "Process completed")
        })
        
      } #else si falta una base de datos
      
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })  #trycatch
  })
  
  
  
  #######33##### shapeeconiches             
  
  ###########33 termina environmental  
  
  
  ##############################################################################################################3
  # ---- "Get and clean GBIF data" tab (subtab1) ----
  # Triggered by "Obtain occurrences". Queries GBIF (rgbif::occ_search) for the species
  # name typed in, keeps only records that have coordinates, drops columns that don't
  # exist for this species/dataset, then runs CoordinateCleaner::clean_coordinates() to
  # flag likely-bad records (duplicated equal lat/lon, zeros, country centroids/capitals,
  # coordinates outside the stated country). Produces the raw/leaflet/ggplot map outputs,
  # the per-country and per-year summary tables, and writes several CSV snapshots (raw,
  # coordinates-only, cleaned, flagged) to a timestamped folder. Also builds the
  # "country_select" dropdown used by the filtering step below, and registers the
  # observeEvent(input$Remove_l_p_r, ...) handler (see NOTE further down).
  observeEvent(input$runOcc, {

    if (!is.character(input$species_name) || input$species_name == "") {
      showModal(modalDialog(
        title = "Error",
        "You need to fill in the fields to continue."
      ))
    } else {
      
      ########################modalito abierto
      
      showModal({
        modalDialog(
          "Corroborating the existence of records in the database...",
          footer = NULL
        )
      })
      
      ########################
      
      ####################INTERNET
      tryCatch({    
        
        ####################INTERNET
        
        
        dat <- occ_search(
          scientificName = input$species_name, 
          limit = input$limit_occ, 
          hasCoordinate = TRUE
        )
        
        
        #######################****************************************#############################3
        #######################****************************************#############################3
        #######################****************************************#############################3
        
        if (length(dat$data) == 0) {
          
          ################### modalito cierre
          removeModal()
          ###################
          
          showModal(
            modalDialog(
              title = "Error",
              "No records found."
              
            )
          )
        } else {
          
          ########################modalito abierto
          
          showModal({
            modalDialog(
              "Corroborating the existence of records in the database...",
              footer = NULL
            )
          })
          
          ########################
          
          #######################****************************************#############################3
          #######################****************************************#############################3
          ######################################*********************#########
          dat <- dat$data
          
          ###################### perro natasha
          
          if (!("coordinateUncertaintyInMeters" %in% colnames(dat))) {
            # Seleccionar las columnas si existen
            ################### modalito cierre
            removeModal()
            ###################
            
            showModal(modalDialog(
              title = "Error",
              "One of the metadata used for data cleaning is not available. This is probably because there is a large amount of data on the matter, the data cannot be recorded, is not accurate or is very old data. The data cannot be processed beyond deleting records without coordinates. The corresponding database was saved in the working directory."
            ))
            dat_e <- dat %>%
              dplyr::select(species, decimalLongitude, 
                            decimalLatitude)
            
            dat_e <- dat_e %>%
              filter(!is.na(decimalLongitude)) %>%
              filter(!is.na(decimalLatitude))
            
            timestampe <- format(Sys.time(), "%Y%m%d%H%M%S")
            
            write.csv(dat_e, file = paste0("simple coordinates", "_", input$species_name, "_", timestampe , ".csv"), row.names = FALSE)
            
          } else {
            
            ########################modalito abierto
            
            removeModal()
            
            
            withProgress(message = 'Doing important stuff...', value = 0, {
              total_iterations <- 1
              total_progress <- 1
              # Aquí va el código para realizar el análisis
              # Actualiza el valor de la barra de progreso en porcentaje
              for (i in 1:total_iterations) {
                
                
                ########################
                
                #########33perro natasha
                
                
                columnas <- c("species", "decimalLongitude", "decimalLatitude",
                              "countryCode", "individualCount", "gbifID",
                              "family", "taxonRank", "coordinateUncertaintyInMeters",
                              "year", "basisOfRecord", "institutionCode", "datasetName")
                
                # Filtrar solo las columnas que existen
                columnas_existen <- columnas[ sapply(columnas, function(col) exists(col, where = dat)) ]
                
                # Seleccionar solo las columnas que existen en el dataframe
                dat <- dat %>%
                  dplyr::select(all_of(columnas_existen))
                
                incProgress(1/10, detail = "Analyzing...")
                
                dat <- dat %>%
                  filter(!is.na(decimalLongitude)) %>%
                  filter(!is.na(decimalLatitude))
                
                output$wmPlotleaf <- renderLeaflet({
                  leaflet() %>%
                    addProviderTiles("OpenStreetMap.Mapnik") %>%
                    addMarkers(data = dat,
                               lng = ~decimalLongitude,
                               lat = ~decimalLatitude,
                               popup = ~paste("Lat:", decimalLatitude, "<br>Lon:", decimalLongitude),
                               clusterOptions = markerClusterOptions())
                })
                
                wmPlot <- borders("world", colour = "gray50", fill = "gray50")
                output$wmPlot <- renderPlot({
                  ggplot() +
                    coord_fixed() +
                    wmPlot +
                    geom_point(data = dat,
                               aes(x = decimalLongitude, y = decimalLatitude),
                               colour = "darkred",
                               size = 3) +
                    theme_bw() 
                })
                
                
                dat_coordinates <- dat %>%
                  dplyr::select(species, decimalLongitude, decimalLatitude)
                
                dat$countryCode <-  countrycode(dat$countryCode, 
                                                origin =  'iso2c',
                                                destination = 'iso3c')
                
                incProgress(1/10, detail = "Analyzing...")
                
                incProgress(2/10, detail = "Analyzing...") 
                
                incProgress(2/10, detail = "Analyzing...")
                incProgress(1/10, detail = "Analyzing...")
                #flag problems
                
                dat <- data.frame(dat)
                n_raw_records <- nrow(dat)
                flags <- clean_coordinates(x = dat,
                                           lon = "decimalLongitude", 
                                           lat = "decimalLatitude",
                                           countries = "countryCode",
                                           species = "species",
                                           tests = c("capitals", "centroids",
                                                     "equal", "zeros", "countries")) # most test are on by default
                
                
                incProgress(1/10, detail = "Analyzing...")
                
                sumflag <- summary(flags)
                incProgress(1/10, detail = "Analyzing...")
                plotflags <- plot(flags, lon = "decimalLongitude", lat = "decimalLatitude")
                
                #Exclude problematic records
                dat_cl <- dat[flags$.summary,]
                
                #The flagged records
                dat_fl <- dat[!flags$.summary,]
                
                summaryTable <- data.frame(Resultado = names(sumflag), Valor = as.numeric(sumflag))
                
                ################### modalito cierre
                
                ###################
                
                
                output$plotflag_output <- renderPlot({plotflags})
                
                remove_plot <- dat_cl %>% 
                  mutate(Uncertainty = coordinateUncertaintyInMeters / 1000) %>% 
                  ggplot(aes(x = Uncertainty)) + 
                  geom_histogram() +
                  xlab("Coordinate uncertainty in meters") +
                  theme_bw()
                
                output$plot_remove <- renderPlot({remove_plot})
                
                
                Country_r <- table(dat_cl$countryCode)
                output$Countryr_R <- DT::renderDataTable({
                  data.frame(Country = names(Country_r), Amount_of_Records = as.numeric(Country_r)) %>%
                    DT::datatable(options = list(dom = 't', paging = FALSE, ordering = FALSE))
                })
                
                
                Yea_r <- table(dat_cl$year)
                output$Year_R <- renderTable({
                  data.frame(Year=names(Yea_r), Amount_of_Records=as.numeric(Yea_r))
                })
                
                output$country_select <- renderUI({
                  selectInput("country_selection",  
                              div("Country", tags$i(class = "fas fa-question-circle", "data-toggle" = "tooltip", "title" = 'If you do not want to filter the data by geographic area, you can select "All" to filter only by year. Otherwise you can select one or multiple countries.')),
                              choices = c("All", unique(dat_cl$countryCode)),
                              selected = "All",
                              multiple = TRUE)
                })
                
                
                ############################################################ Guardar los archivos en la carpeta "output_files"
                ############################################################
                ############################################################
                timestamp2 <- format(Sys.time(), "%Y%m%d%H%M%S")
                out_dir <- paste0(input$species_name, "_files_", timestamp2)    
                
                
                clean_proj <- file.path(getwd(), out_dir)
                if (!file.exists(clean_proj)) {
                  dir.create(clean_proj)
                }
                
                data_file <- file.path(clean_proj, paste0("Raw Data_", input$species_name, ".csv"))
                coordinates_file <- file.path(clean_proj, paste0("Raw Coordinates_", input$species_name, ".csv"))
                cleaned_data <- file.path(clean_proj, paste0("Cleaned Data_", input$species_name, ".csv"))
                flagged_data <-file.path(clean_proj, paste0("Flagged Data_", input$species_name, ".csv"))
                flag_record <- file.path(clean_proj, paste0("Flagged records test_", input$species_name, ".csv"))
                observe ({write.csv(dat, file = data_file, row.names = FALSE)})
                observe ({write.csv(dat_coordinates, file = coordinates_file, row.names = FALSE)})
                observe ({write.csv(dat_cl, file = cleaned_data, row.names = FALSE)})
                observe ({write.csv(dat_fl, file = flagged_data, row.names = FALSE)})
                observe ({write.csv(summaryTable, file= flag_record, row.names = FALSE)})
                
                incProgress(1/10, detail = "Analyzing...")
                incProgress(total_progress, detail = "Proceso completado")
                
              }
            })
            # aqui termina progress
            ###################ahora aqui lo puse
            # NOTE: this observeEvent(input$Remove_l_p_r, ...) is defined *inside* the
            # observeEvent(input$runOcc, ...) handler above, instead of at the top level of
            # server(). That means every time the user clicks "Obtain occurrences" again
            # (e.g. to search a new species), a brand-new observer for the "Filter
            # occurrences" button is registered on top of the previous one(s) - old
            # observers are never destroyed. Clicking "Filter occurrences" would then run
            # this filtering logic once per accumulated observer (using stale closures
            # from earlier searches), which can duplicate side effects (file writes,
            # popups) and worsen with each new species search in the same session. Left
            # unchanged since restructuring this would change execution behavior.
            observeEvent(input$Remove_l_p_r, {

              if (is.null(input$geographicfilter) || length(input$geographicfilter) == 0) {
                showModal(
                  modalDialog(
                    title = "Error",
                    "You need to select a geographic filter type ('Filter by country' or 'Filter by latitude and longitude') before filtering occurrences."
                  )
                )
                return()
              }

              #100 km
              dat_cl_uncertanity <- dat_cl %>%
                filter(coordinateUncertaintyInMeters / 1000 <= input$km | is.na(coordinateUncertaintyInMeters))
              
              # Remove unsuitable data sources, especially fossils 
              # which are responsible for the majority of problems in this case
              
              
              
              ################################year
              
              dat_cl_bof_ic_y <-       dat_cl_uncertanity %>%
                filter(year > input$Year_Y) 
              
              ####filtro geografico
              
              if ('Filter by latitude and longitude' %in% input$geographicfilter) {
                
                dat_cl_bof_ic_y_f_fin <- filter(dat_cl_bof_ic_y, decimalLatitude < input$study_area & decimalLongitude < input$study_long)
                
              } else {
                
                if ('Filter by country' %in% input$geographicfilter)
                  
                  # cambio aqui
                  if("All" %in% input$country_selection && length(input$country_selection) > 1) {
                    showModal(
                      modalDialog(
                        title = "Error",
                        "Sorry, if you select the 'All' option you cannot indicate countries to filter."
                      )
                    )
                    return() 
                  } else {
                    #cambio aqui
                    
                    if ('All' %in% input$country_selection) {
                      dat_cl_bof_ic_y_f_fin <- dat_cl_bof_ic_y
                    } else {      
                      
                      
                      selected_countries <- input$country_selection
                      sorted_countries <- sort(selected_countries)
                      dat_cl_bof_ic_y_f_fin <- filter(dat_cl_bof_ic_y, countryCode %in% sorted_countries)
                      
                      
                      
                      
                    }
                  } # ya por favor aqui esta all 
              }
              
              
              
              ################################Latitude
              #exclude based on study area
              
              
              c_f_coordinates <- dat_cl_bof_ic_y_f_fin %>%
                dplyr::select(species, decimalLongitude, decimalLatitude)
              colnames(c_f_coordinates) <- c("Species", "X", "Y")
              
              timestampe <- format(Sys.time(), "%Y%m%d%H%M%S")
              
              fil_cle_da <-paste0("Filtered and cleaned data_", input$species_name, input$km, input$Year_Y, "_", timestampe, ".csv")
              fil_cle_ocu <- paste0("Filtered and cleaned occurrences_", input$species_name, input$km, input$Year_Y, "_", timestampe, ".csv")         
              observe ({write.csv(dat_cl_bof_ic_y_f_fin, file =fil_cle_da, row.names = FALSE)})
              observe ({write.csv(c_f_coordinates, file =fil_cle_ocu, row.names = FALSE)})

              vn_for_summary <- NULL
              if (isTRUE(input$vertnet_corroborate) && nrow(dat_cl_bof_ic_y_f_fin) > 0) {
                withProgress(message = 'Corroborating with VertNet...', value = 0.3, {
                  vn_result <- vertnet_corroborate(input$species_name, dat_cl_bof_ic_y_f_fin,
                                                    radius_km = input$vertnet_radius)
                  incProgress(0.7)
                })

                dat_cl_bof_ic_y_f_fin$VertNet_status <- vn_result$status

                n_total <- nrow(dat_cl_bof_ic_y_f_fin)
                n_corrob <- sum(vn_result$status == "Corroborado")
                vn_for_summary <- list(status = vn_result$status, n_total = n_total)

                output$vertnet_summary <- renderUI({
                  div(strong(paste0(n_corrob, " of ", n_total, " records corroborated by VertNet ",
                                     "(", vn_result$n_vertnet, " VertNet records found for this species)")))
                })

                output$vertnet_table <- DT::renderDataTable({
                  DT::datatable(
                    dat_cl_bof_ic_y_f_fin[, c("species", "decimalLongitude", "decimalLatitude", "VertNet_status")],
                    options = list(pageLength = 5)
                  )
                })

                vertnet_file <- paste0("VertNet corroboration_", input$species_name, "_", timestampe, ".csv")
                observe({write.csv(dat_cl_bof_ic_y_f_fin, file = vertnet_file, row.names = FALSE)})
              }

              clim_for_summary <- NULL
              if (isTRUE(input$climate_check) && nrow(dat_cl_bof_ic_y_f_fin) > 0) {
                withProgress(message = 'Checking climatic plausibility (WorldClim)...', value = 0.3, {
                  clim_result <- climate_plausibility(dat_cl_bof_ic_y_f_fin)
                  incProgress(0.7)
                })

                dat_cl_bof_ic_y_f_fin$Climate_status <- clim_result$status
                dat_cl_bof_ic_y_f_fin$Climate_detail <- clim_result$detail
                clim_for_summary <- clim_result

                n_atypical <- sum(clim_result$status == "Atypical")
                n_climate_total <- sum(clim_result$status %in% c("Typical", "Atypical"))

                output$climate_summary <- renderUI({
                  div(strong(paste0(n_atypical, " of ", n_climate_total,
                                     " records show an atypical climate (temperature/precipitation) for this species")))
                })

                output$climate_table <- DT::renderDataTable({
                  DT::datatable(
                    dat_cl_bof_ic_y_f_fin[, c("species", "decimalLongitude", "decimalLatitude",
                                               "Climate_status", "Climate_detail")],
                    options = list(pageLength = 5)
                  )
                })

                climate_file <- paste0("Climate plausibility_", input$species_name, "_", timestampe, ".csv")
                observe({write.csv(dat_cl_bof_ic_y_f_fin, file = climate_file, row.names = FALSE)})
              }

              output$cleaning_summary_text <- renderUI({
                div(class = "well",
                    summarize_cleaning_report(input$species_name, n_raw_records, sumflag,
                                               vn_for_summary, clim_for_summary))
              })

              showModal(modalDialog(
                title = "Success",
                "Database created successfully!"
              ))
              
              
            })
          } ##################añadido al cuadrado
        } ###################añadido lo añadi añadí aquí
        
      }, error = function(e) {
        # Error handling for a bad internet connection
        if (inherits(e, "error")) {
          
          showModal(
            modalDialog(
              title = "Error",
              paste("Something went wrong:", e$message),
              easyClose = TRUE,
              footer = NULL
            )
          )
        }
      }) #######3internet
    }###############################quetzal
  })
  
  #####################################################################33
  
  ## my own
  # ---- "Clean my own database" tab (subtab2) ----
  # Fires as soon as a file is uploaded via fileInput("file_for_cleaning", ...): just
  # reads the CSV and renders it as a preview table, before any cleaning happens.
  observeEvent(input$file_for_cleaning, {

    tryCatch({
      file_clean_mio1 <- input$file_for_cleaning
      filecleaningonly1 <- read.csv(file_clean_mio1$datapath)
      output$onlyclean_table <- renderUI({
        fluidPage(
          column(
            width = 12,
            h4("Tabla de datos limpios:"),
            div(style = "overflow-x: auto;", DT::dataTableOutput("table"))
          )
        )
      })
      
      output$table <- DT::renderDataTable({
        datatable(filecleaningonly1, 
                  options = list(scrollX = TRUE))
      })
      
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })
  })
  
  
  # Triggered by "Check that the data matches". Verifies that the column names typed in
  # (LAT/LONG/SPEC) actually exist in the uploaded file, and enables/disables the "Clean
  # database" button (clean_my_odb) accordingly, showing a match/no-match status message.
  # NOTE: this registers observeEvent(input$file_for_cleaning, ...) again *inside* this
  # handler (same pattern as the runOcc/Remove_l_p_r nesting above) - every click on
  # "Check that the data matches" adds another observer reacting to future file uploads,
  # instead of replacing the previous one. Left unchanged (not modifying existing logic).
  observeEvent(input$check, {
    dataMatch <- reactiveVal(FALSE)
    cleanedFlag <- reactiveVal(FALSE)

    if (is.null(input$file_for_cleaning)) {
      showModal(modalDialog(
        title = "Error",
        "You need to upload a database to continue."
      ))
    } else {
      
      
      
      cleanedFlag <- reactiveVal(TRUE)
      observeEvent(input$file_for_cleaning, {
        file_clean_mio <-input$file_for_cleaning
        filecleaningonly <- read.csv(file_clean_mio$datapath)
        
        #############################################################################################
        #############################################################################################
        #############################################################################################
        
        
        if (!is.null(input$file_for_cleaning)) {
          filecleaningonly <- read.csv(input$file_for_cleaning$datapath)
          
          
          if (!is.character(input$LAT) || !is.character(input$LONG) || !is.character(input$SPEC) ||
              input$LAT == "" || input$LONG == "" || input$SPEC == "") {
            showModal(modalDialog(
              title = "Error",
              "You need to fill in the fields to continue."
            ))
          } else {
            
            
            if (input$LAT %in% colnames(filecleaningonly) && 
                input$LONG %in% colnames(filecleaningonly) && 
                input$SPEC %in% colnames(filecleaningonly)) {
              dataMatch(TRUE)
              shinyjs::enable("clean_my_odb")
            } else {
              dataMatch(FALSE)
              shinyjs::disable("clean_my_odb")
            }
          }}
      })
      
      output$status_message_display <- renderPrint({
        if (dataMatch()) {
          "The data match"
        } else {
          "The data does not match"
        }
      })
    }############################AQUIIIII FFFFFFFFFFFFFFFFFFFFFFFFF################
    
  })############################AQUIIIII FFFFFFFFFFFFFFFFFFFFFFFFF################
  
  ##############################3
  
  
  # Triggered by "Clean database" (enabled only after a successful column-name check
  # above). Runs the actual spatial thinning of the user's own occurrence file: keeps one
  # record per km_redonda-kilometer radius, similar in spirit to the GBIF cleaning tab but
  # for user-supplied data.
  observeEvent(input$clean_my_odb, {
    tryCatch({
      if (!input$check) {
        showModal(modalDialog(
          title = "Error",
          "Before performing this action you need to verify that the data matches"
        ))
      } else {
        
        
        if (is.null(input$file_for_cleaning)) {
          showModal(modalDialog(
            title = "Error",
            "You need to upload a database to continue."
          ))
        } else {
          if (!is.character(input$LAT) || !is.character(input$LONG) || !is.character(input$SPEC) ||
              input$LAT == "" || input$LONG == "" || input$SPEC == "") {
            showModal(modalDialog(
              title = "Error",
              "You need to fill in the fields to continue."
            ))
          } else {
            
            
            ########################################################33
            
            file_clean_mio_2 <-input$file_for_cleaning
            filecleaningonly_2 <- read.csv(file_clean_mio_2$datapath)         
            
            timestamp <- format(Sys.time(), "%Y%m%d%H%M%S")
            out_base <- paste0(input$nameSPEC, "_", timestamp)
            out_dir <- paste0(input$cleaned_name, "_", timestamp)
            out_log <-  paste0(input$cleaned_name, "_log_", timestamp, ".txt")
            
            thin(
              filecleaningonly_2,
              lat.col = input$LAT,
              long.col = input$LONG,
              spec.col = input$SPEC,
              thin.par=as.numeric(input$km_redonda),
              reps=1,
              locs.thinned.list.return = FALSE,
              write.files = TRUE,
              max.files = 5,
              out.dir=out_dir,
              out.base = out_base,
              write.log.file = TRUE,
              log.file = out_log,
              verbose = TRUE)
            
            
            showModal(modalDialog(
              title = "Success",
              "Results have been saved."
            ))
            # aqui quite un parentesis y llave
          }
        }
      }##############################3acabas de poner esto añadido
      
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })
    
  })
  
  #######3333mywon mapa
  # Triggered by "View on a map" (subtab2): pops up a small modal dialog asking the user
  # to (re-)pick a CSV file just to preview it on a map before running the actual cleaning.
  observeEvent(input$vis_map, {
    showModal(modalDialog(
      title = "Selecciona el archivo .csv",
      fileInput("mapFile", "Selecciona el archivo .csv"),
      footer = actionButton("selectviewButton", "View"),
      clickable = TRUE
    ))
  })

  # Triggered by the "View" button inside the modal above: reads the picked CSV, keeps
  # only the species/lon/lat columns (named via the LAT/LONG/SPEC inputs), and shows the
  # raw points on a Leaflet map with marker clustering.
  observeEvent(input$selectviewButton, {
    removeModal()
    map_mywon <- input$mapFile
    df_map_mywon <- read.csv(map_mywon$datapath, stringsAsFactors = FALSE)
    
    # Seleccionar las columnas indicadas por el usuario
    df_map_mywon <- df_map_mywon[, c(input$SPEC, input$LONG, input$LAT)]
    
    # Renombrar las columnas
    colnames(df_map_mywon) <- c("Species", "Longitude", "Latitude")
    
    
    output$mywonPlotleaf <- renderLeaflet({
      leaflet() %>%
        addProviderTiles("OpenStreetMap.Mapnik") %>%
        addMarkers(data = df_map_mywon,
                   lng = ~Longitude,
                   lat = ~Latitude,
                   popup = ~paste("Lat:", Latitude, "<br>Lon:", Longitude),
                   clusterOptions = markerClusterOptions())
    })
  })
  
  ######33mywonmapa
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  
  
  # ---- "Load and Plot Maps" tab (tab4) ----
  # Triggered by "Load Leaflet Map". Sets up an empty Leaflet map placeholder and, via
  # output$mapPlot, renders the uploaded raster (terra::rast) as a static plot; if the
  # Leaflet map is already initialized, overlays the raster on it too. Also wires up the
  # PDF download button for the currently loaded raster.
  observeEvent(input$load_leaflet_button, {
    tryCatch({
      if (is.null(input$file_maps)) {
        showModal(modalDialog(
          title = "Error",
          "You need to upload a database to continue."
        ))
      } else {
        
        withProgress(message = 'Loading maps...', value = 0, {
          total_iterations_leaf1 <- 1
          total_progress_leaf1 <- 1
          
          for (i in 1:total_iterations_leaf1) {
            incProgress(5/10, detail = "Loading for viewing...")
            
            # Reactive values for Leaflet map
            leaflet_data <- reactiveValues(map = NULL)
            
            output$leaflet_map <- renderLeaflet({
              leaflet_data$map
            })
            
            incProgress(5/10, detail = "Loading for viewing...")
            incProgress(total_progress_leaf1, detail = "Finished")
          }
        })
        
        output$mapPlot <- renderPlot({
          req(input$file_maps)
          
          withProgress(message = 'Loading maps...', value = 0, {
            total_iterations_leaf11 <- 1
            total_progress_leaf11 <- 1
            
            for (i in 1:total_iterations_leaf11) {
              incProgress(5/10, detail = "Loading for viewing...")
              
              # Read raster file using terra
              raster_file <- rast(input$file_maps$datapath)
              
              # Plot the map
              plot(raster_file, main = "Raster Map")
              
              incProgress(5/10, detail = "Loading for viewing...")
              
              # If a Leaflet map is loaded, overlay it
              if (!is.null(leaflet_data$map)) {
                leafletProxy("leaflet_map") %>%
                  addRasterImage(raster_file, colors = colorNumeric("viridis", values(raster_file), na.color = "transparent"))
              }
              
              incProgress(5/10, detail = "Loading for viewing...")
              incProgress(total_progress_leaf11, detail = "Finished")
            }
          })
        })
        
        # Initialize Leaflet map
        leaflet_data$map <- leaflet() %>%
          addTiles() %>%
          setView(0, 0, zoom = 1)
        
        # Enable download button when file is uploaded
        observeEvent(input$file_maps, {
          shinyjs::toggleState("download_pdf_button", !is.null(input$file_maps))
        })
        
        # Download raster as PDF
        output$download_pdf_button <- downloadHandler(
          filename = function() {
            paste(gsub("\\.[^.]*$", "", input$file_maps$name), ".pdf")
          },
          content = function(file) {
            pdf(file)
            plot(rast(input$file_maps$datapath), main = "Raster Map") # Replaced raster() with rast()
            dev.off()
          }
        )
      }
    }, error = function(e) {
      showModal(
        modalDialog(
          title = "Error",
          paste("Something went wrong:", e$message),
          easyClose = TRUE,
          footer = NULL
        )
      )
    })
  })
  #################3termina aqui leaf
  
  
  ####################################--------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  
  
  
  
  ####################################################################################
  
  #correlation layers
  # ---- "Correlation layers" tab (tab5) ----
  # NOTE: this observer fires whenever files are uploaded to "file_input" but its result
  # (bioFinal) is a local variable that is never stored anywhere (no reactiveVal/output
  # assignment), so this whole block currently has no visible effect - the real work
  # happens in the observeEvent(input$analyze_button, ...) block below instead. Also,
  # `input$file_input1$name` looks like a typo for `input$file_input$name` (there is no
  # "file_input1" widget defined in the UI), which would make `names(file_list1)` NULL.
  # Left unchanged since this doesn't seem to affect the tab's actual behavior.
  observeEvent(input$file_input, {

    tryCatch({
      file_list1 <- input$file_input$datapath
      names(file_list1) <- input$file_input1$name
      bioFinal <- stack(file_list1)


    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })
    
  })
  
  # Triggered by "Calculate Correlation". Stacks the uploaded environmental rasters,
  # computes the Pearson correlation matrix and heatmap (ntbox::raster.cor.matrix /
  # raster.cor.plot) and the Variance Inflation Factor (usdm::vifcor) at the chosen
  # threshold, and renders the resulting tables/plot/download button.
  observeEvent(input$analyze_button, {

    tryCatch({

      if (is.null(input$file_input)) {
        showModal(modalDialog(
          title = "Error",
          "You need to upload a database to continue."
        ))
      } else {
        
        file_list <- input$file_input$datapath
        names(file_list) <- input$file_input$name
        bioFinal <- stack(file_list)
        
        withProgress(message = 'Evaluating...', value = 0, {
          total_iterationsheat <- 1
          total_progressheat <- 1
          # Aquí va el código para realizar el análisis
          # Actualiza el valor de la barra de progreso en porcentaje
          for (i in 1:total_iterationsheat) {
            
            if (!is.null(bioFinal)) {
              incProgress(1/10, detail = "Evaluating...")
              cor_matrix <- raster.cor.matrix(bioFinal, method = "pearson")
              incProgress(1/10, detail = "Evaluating...")
              cor_plot_done <- raster.cor.plot(bioFinal)
              incProgress(3/10, detail = "Evaluating...")
              bioFinal2<-as.data.frame(bioFinal)
              incProgress(3/10, detail = "Evaluating...")
              v2 <- vifcor(bioFinal2, th = input$threshold_hm)
              
              ###
              output$cor_output <- renderUI({
                if (!is.null(cor_matrix)) {
                  fluidRow(
                    box( width=NULL, 
                         div(style="overflow-x: auto;", 
                             dataTableOutput("cor_table"))
                    )
                  )
                }
              })
              
              output$v2_output <- renderUI({
                if (!is.null(v2)) {
                  fluidRow(
                    box( width=NULL,
                         div(style="overflow-x: auto;", 
                             verbatimTextOutput("v2_text"))
                    )
                  )
                }
              })
              
              output$cor_table <- renderDataTable({
                if (!is.null(cor_matrix)) {
                  cor_matrix
                }
              })
              
              output$v2_text <- renderPrint({
                if (!is.null(v2)) {
                  v2
                }
              })
              
              ##############
              
              output$cor_plot <- renderPlot({
                if (!is.null(cor_plot_done)) {
                  plot(cor_plot_done$cor.heatmap)
                }
              })
              
              output$download_heatmap_pdf <- downloadHandler(
                filename = function() {
                  "heatmap.pdf"
                },
                content = function(file) {
                  pdf(file)
                  plot(cor_plot_done$cor.heatmap)
                  dev.off()
                }
              )
              
              
              
            }
            incProgress(2/10, detail = "Evaluating...")
            incProgress(total_progressheat, detail = "Finished")
            
          }
        })
        
      }
      
      
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })
  })
  ###########################Correlation

  #Occurrence points and pseudousences generator
  # Shared reactive state for the biomod2 tab (tab7): the loaded presence/pseudo-absence
  # table, the environmental layers, and the model evaluation/variable-importance results
  # produced once biomod2 runs.
  data <- reactiveVal(NULL)
  layers <- reactiveVal(NULL)
  evaluations <- reactiveVal(NULL)
  varImportance <- reactiveVal(NULL)

  # Función para cargar la base de datos
  # Fires when a file is uploaded to fileInput("file", ...) on the biomod2 tab: reads the
  # presence/pseudo-absence CSV into the `data` reactiveVal and previews it as a table.
  observeEvent(input$file, {

    tryCatch({
      file <- input$file
      data_raw <- read.csv(file$datapath)
      data(data_raw)
      output$data_table <- renderTable(data())

    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })
    
  }) #inputfile


  # NOTE: this is a second, separate observeEvent(input$file, ...) reacting to the same
  # upload as the one just above - it re-reads the same CSV (as "points") and overwrites
  # `data()` with it again. Functionally redundant with the previous block (both just end
  # up storing the same data), but harmless since it produces the same result. Left as-is.
  observeEvent(input$file, {

    tryCatch({
      points <- read.csv(input$file$datapath, header = TRUE)
      data(points)
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {

        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })

  }) #input file datapoit

  # NOTE: reacts to input$addColumns, but no widget with id "addColumns" is defined
  # anywhere in the UI above - this observer can never actually fire through normal user
  # interaction (it appears to be leftover/orphaned code from an earlier version of this
  # tab). Left unchanged.
  observeEvent(input$addColumns, {
    
    tryCatch({ 
      if (!is.null(data())) {
        points <- data()
        points <- cbind(points, rep.int(1, nrow(points)))
        colnames(points) <- c("Species", "X", "Y", "Response")
        data(points)
      }
      
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })
    
  }) ###add columns
  
  
  
  # Occurrence points and pseudousences generator
  # ---- "Points and pseudoabsences" tab (tab6) ----
  # Triggered by "Generate data". Reads the presence-only occurrence CSV and a reference
  # raster mask, draws the requested number of random background points within the mask
  # extent (dismo::randomPoints), tags presences as Response=1 and the random points as
  # Response=0, combines them into one table and writes it out as the output CSV that
  # feeds into biomod2. Also renders a static plot and an interactive Leaflet map of both
  # point sets, and wires up the PDF download.
  observeEvent(input$run_script, {

    tryCatch({
      
      withProgress(message = 'Generating the background data and creating the corresponding database...', value = 0, {
        total_iterations_leafps <- 1
        total_progress_leafps <- 1
        for (i in 1:total_iterations_leafps) {
          
          req(input$occurrences, input$mask, input$num_points, input$output_name)
          
          occurrences <- read.csv(input$occurrences$datapath)
          
          incProgress(2/10, detail = "Loading...")
          
          mask <- raster(input$mask$datapath)
          
          pseudoabsences <- randomPoints(mask, n = as.integer(input$num_points), ext = mask, extf = 1)
          
          incProgress(2/10, detail = "Loading...")
          
          pseudo_ab_plot <- ggplot(data = pseudoabsences, aes(x = x, y = y)) +
            geom_point()
          
          incProgress(2/10, detail = "Loading...")
          
          pa <- as.data.frame(pseudoabsences)
          occurrences$Response <- 1
          pa$Response <- 0
          incProgress(2/10, detail = "Loading...")
          
          pa2 <- cbind(Species = "Speciespoints", pa)
          colnames(pa2) <- c("Species", "X", "Y", "Response")
          combined_data <- rbind(occurrences, pa2)
          
          write.csv(combined_data, input$output_name)
          
          incProgress(2/10, detail = "Loading...")
          incProgress(total_progress_leafps, detail = "Finished")
        }
      })
      
      
      output$abs_output <- renderPlot({pseudo_ab_plot})
      
      output$abs_output_inte <- renderLeaflet({
        # Crear capas separadas para los puntos rojos y azules
        red_points <- combined_data[combined_data$Response == 1, ]
        blue_points <- combined_data[combined_data$Response == 0, ]
        
        # Crear el mapa con las capas
        map <- leaflet() %>%
          addTiles() %>%
          addCircleMarkers(data = red_points, ~X, ~Y, popup = ~as.character(Species), color = "#FF007F", group = "Presence points") %>%
          addCircleMarkers(data = blue_points, ~X, ~Y, popup = ~as.character(Species), color = "purple", group = "Pseudoabsences") %>%
          addLayersControl(overlayGroups = c("Presence points", "Pseudoabsences"), options = layersControlOptions(collapsed = FALSE))
        
        # Retornar el mapa
        return(map)
      })
      
      ########### cambio mapa pseudo
      output$download_pdfpseudo <- downloadHandler(
        filename = function() {
          "Pseudoabsences.pdf"
        },
        content = function(file) {
          ggsave(file, plot = pseudo_ab_plot, device = "pdf")
        }
      )
      ##########3 cambio mapa pseudo
      
      showModal(modalDialog(
        title = "Success",
        "The database has been generated and saved in the working directory."
      ))
      
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })
  }) #points and pseudo
  
  
  #####################################
  # Biomod2 and more
  ####################################
  ####################################
  # Biomod2 and more
  # NOTE: the "Load Database" block below duplicates the observeEvent(input$file, ...)
  # pair already defined earlier (search for "Función para cargar la base de datos"
  # above) - same read.csv + data(data_raw)/renderTable logic registered a second time for
  # the same input id. Harmless (same result) but redundant. Left unchanged.
  # Load Database
  observeEvent(input$file, {
    tryCatch({
      file <- input$file
      data_raw <- read.csv(file$datapath)
      data(data_raw)
      output$data_table <- renderTable(data())
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    }) #######trycatch
  })
  
  # NOTE: duplicate of the "points <- read.csv(...); data(points)" observer defined
  # earlier for the same input id (input$file) - same redundancy as noted above.
  observeEvent(input$file, {
    tryCatch({
      points <- read.csv(input$file$datapath, header = TRUE)
      data(points)
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {

        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    }) #######trycatch
  })

  # NOTE: duplicate of the earlier observeEvent(input$addColumns, ...) - and, like that
  # one, "addColumns" is not a widget defined in the UI, so this observer is unreachable
  # through the app's own interface.
  observeEvent(input$addColumns, {
    tryCatch({
      if (!is.null(data())) {
        points <- data()
        points <- cbind(points, rep.int(1, nrow(points)))
        colnames(points) <- c("Species", "X", "Y", "Response")
        data(points)
      }
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    }) #######trycatch
  })
  # Load .asc layers

  # Run Biomod2 models
  # Triggered by "Run biomod2 models" - the main modeling step. Loads the uploaded
  # environmental layers into a raster stack, then: (1) formats the presence/pseudo-
  # absence data for biomod2 (BIOMOD_FormatingData), (2) fits the selected single
  # algorithms with the chosen CV strategy/repetitions (BIOMOD_Modeling), (3) projects
  # those models onto the current environmental layers (BIOMOD_Projection), (4) builds an
  # ensemble model from the single models using the chosen ensemble metrics/thresholds
  # (BIOMOD_EnsembleModeling) and projects it (BIOMOD_EnsembleForecasting). Evaluation
  # scores and variable-importance tables are extracted, saved to CSV, and stored in the
  # `evaluations`/`varImportance` reactiveVals; several renderPlot()/downloadHandler()
  # outputs are then defined for the evaluation, variable-importance and response-curve
  # plots (and their PDF exports).
  observeEvent(input$runBiomod, {
    tryCatch({

      ########################33prueba cargando biomod2
      if (is.null(input$file) || is.null(input$layerFiles)) {
        showModal(modalDialog(
          title = "Error",
          "You need to upload a database to continue."
          
        ))
        
        
      } else {
        
        
        envtList <- input$layerFiles$datapath
        envt.st <- rast(envtList)
        # Asignar los nombres originales a las capas cargadas
        names(envt.st) <- input$layerFiles$name
        layers(envt.st)
        #########################333prueba cargando biomod2
        
        withProgress(message = 'Running selected models...', value = 0, {
          total_iterationsbio <- 1
          total_progressbio <- 1
          # Aquí va el código para realizar el análisis
          # Actualiza el valor de la barra de progreso en porcentaje
          for (i in 1:total_iterationsbio) {
            
            if (!is.null(data()) && !is.null(layers())) {
              points <- data()
              envt.st <- layers()
              
              # Configurar el archivo de datos para Biomod2
              bmData <- BIOMOD_FormatingData(
                resp.var = points$Response,
                resp.xy = points[, c("X", "Y")],
                resp.name = as.character(points[1, "Species"]),
                expl.var = envt.st,
                PA.nb.rep = 1
              )
              incProgress(1/10, detail = "Running selected models...")
              # Crear opciones de modelado por defecto
              
              cv_k <- if (input$strategy_Selection %in% c("kfold", "strat", "env")) {
                  input$cvKbut
                    } else {
                      NULL
                      }
                      
              # Run Biomod2 models con las opciones seleccionadas
              MyBiomodModelOut <- BIOMOD_Modeling(
                bm.format = bmData,
                modeling.id = 'AllModels',
                models = input$modelSelection,
                CV.strategy = input$strategy_Selection,
                CV.nb.rep = input$dataRep,
                CV.perc = 0.8,
                CV.k = cv_k,
              #  bm.options = NULL,
              #  nb.rep = input$dataRep,
              #  data.split.perc = input$dataSplit,
                metric.eval = input$metricSelection,
                var.import = 3,
              #  do.full.models = TRUE,
                scale.models = FALSE,
                seed.val = 42,
                nb.cpu = 10
              )
              incProgress(1/10, detail = "Running selected models...Projection")
              # Project single models
              myBiomodProj <- BIOMOD_Projection(bm.mod = MyBiomodModelOut,
                                                proj.name = 'Current',
                                                new.env = envt.st,
                                                models.chosen = 'all',  
                                                build.clamping.mask = TRUE)
              incProgress(1/10, detail = "Running selected models...Ensemble")
              # Model ensemble models

              thresholds <- sapply(input$ensembleMetrics,
                      function(metric) input[[paste0("threshold_", metric)]]
                                                )

              myBiomodEM <- BIOMOD_EnsembleModeling(bm.mod = MyBiomodModelOut,
                                                    models.chosen = 'all',
                                                    em.by = 'all',
                                                    em.algo = c('EMmean', 'EMca'),
                                                    metric.select = input$ensembleMetrics,
                                                    metric.select.thresh = thresholds,
                                                    metric.eval = input$evalMetrics, 
                                                    var.import = 3,
                                                    seed.val = 42)
              
              incProgress(1/10, detail = "Running selected models...")
              mod_projPresEnsemble <- get_predictions(myBiomodProj);
              
              
              # --------------------------------------------------------------- #
              # Project ensemble models (from single projections)
              myBiomodEMProj <- BIOMOD_EnsembleForecasting(bm.em = myBiomodEM,
                                                           bm.proj = myBiomodProj,
                                                           models.chosen = 'all',
                                                           metric.binary = 'all',
                                                           metric.filter = 'all')
              
              
              incProgress(1/10, detail = "Running selected models...")
              # Obtener puntuaciones de Evaluation e Important Variables
              get_evaluations(MyBiomodModelOut)
              get_variables_importance(MyBiomodModelOut)
              
              # Guardar evaluaciones en un archivo CSV
              evaluations_df <- as.data.frame(get_evaluations(MyBiomodModelOut))
              write.csv(evaluations_df, file = "evaluations.csv", row.names = FALSE)
              incProgress(1/10, detail = "Running selected models...")
              # Guardar Important Variables en un archivo CSV
              varImportance_df <- as.data.frame(get_variables_importance(MyBiomodModelOut))
              write.csv(varImportance_df, file = "var_importance.csv", row.names = FALSE)
              
              # Almacenar los Results en los objetos reactivos
              evaluations(evaluations_df)
              varImportance(varImportance_df)
              incProgress(1/10, detail = "Running selected models...")
              # Obtener puntuaciones de Evaluation e Important Variables
              evaluations_df <- as.data.frame(get_evaluations(myBiomodEM))
              varImportance_df <- as.data.frame(get_variables_importance(myBiomodEM))
              incProgress(1/10, detail = "Running selected models...")
              # Guardar evaluaciones en un archivo CSV
              write.csv(evaluations_df, file = "EvaluationsEnsembleModel.csv", row.names = FALSE)
              
              # Almacenar los Results en los objetos reactivos
              evaluations(evaluations_df)
              varImportance(varImportance_df)
              
              
              output$modelOutput <- renderPrint({
                # Resto del código para mostrar el modelo de salida
                
                # Show evaluations in console
                if (!is.null(evaluations())) {
                  cat("Evaluation Scores:\n")
                  print(evaluations())
                  cat("\n")
                } else {
                  cat("Evaluation Scores: No data available\n")
                }
                incProgress(1/10, detail = "Running selected models...")
                # Show variables importance in console
                if (!is.null(varImportance())) {
                  cat("Variables Importance:\n")
                  print(varImportance())
                } else {
                  cat("Variables Importance: No data available\n")
                }
              })
              # Representar puntuaciones de Evaluation
              ##Aqui va progress biomod
              
              ##3
              
              output$evalScoresPlot <- renderPlot({
                bm_PlotEvalMean(bm.out = MyBiomodModelOut, dataset = 'calibration')
              })
              
              output$evalScoresPlotValidation <- renderPlot({
                bm_PlotEvalMean(bm.out = MyBiomodModelOut, dataset = 'validation')
              })
              
              output$evalScoresBoxplot <- renderPlot({
                bm_PlotEvalBoxplot(bm.out = MyBiomodModelOut, group.by = c('algo', 'run'))
              })
              
              # Representar Important Variables
              output$varImpBoxplot <- renderPlot({
                bm_PlotVarImpBoxplot(bm.out = MyBiomodModelOut, group.by = c('full.name', 'PA', 'algo'))
              })
              
              output$responseCurvesPlot <- renderPlot({
                mods <- get_built_models(MyBiomodModelOut, run = 'RUN1')
                bm_PlotResponseCurves(MyBiomodModelOut, mods, fixed.var = 'median')
              })
              
              output$responseCurvesPlotMin <- renderPlot({
                mods <- get_built_models(MyBiomodModelOut, run = 'RUN1')
                bm_PlotResponseCurves(MyBiomodModelOut, mods, fixed.var = 'min')
              })
              
              output$responseCurvesBivariatePlot <- renderPlot({
                mods <- get_built_models(MyBiomodModelOut, run = 'RUN2')
                bm_PlotResponseCurves(MyBiomodModelOut, mods, fixed.var = 'median', do.bivariate = TRUE)
              })
              
              ######## pdf biomod2
              
              # Agregar renderPlot y renderText para las otras salidas
              
output$downloadEvalScoresPlotPDF <- downloadHandler(
  filename = function() {
    "evalScoresPlot.pdf"
  },

  content = function(file) {

    pdf(file, width = 10, height = 8, onefile = TRUE)

    p1 <- bm_PlotEvalMean(
      bm.out = MyBiomodModelOut,
      dataset = 'calibration'
    )

    print(p1$plot)

    p2 <- bm_PlotEvalMean(
      bm.out = MyBiomodModelOut,
      dataset = 'validation'
    )

    print(p2$plot)

    dev.off()
  }
)
              
              # Descargar PDF para el gráfico de Important Variables
              output$downloadVarImpBoxplotPDF <- downloadHandler(
                filename = function() {
                  "varImpBoxplot.pdf"
                },
                content = function(file) {
                  pdf(file)
                  print(bm_PlotVarImpBoxplot(bm.out = MyBiomodModelOut, group.by = c('full.name', 'PA', 'algo')))
                  dev.off()
                }
              )
              
              # Descargar PDF para el gráfico de Response Curves
              output$downloadResponseCurvesPlotPDF <- downloadHandler(
                filename = function() {
                  "responseCurvesPlot.pdf"
                },
                content = function(file) {
                  pdf(file)
                  mods <- get_built_models(MyBiomodModelOut, run = 'RUN1')
                  bm_PlotResponseCurves(MyBiomodModelOut, mods, fixed.var = 'median')
                  dev.off()
                }
              )
              
              # Descargar PDF para el gráfico de Response Curves Min
              output$downloadResponseCurvesPlotMinPDF <- downloadHandler(
                filename = function() {
                  "responseCurvesPlotMin.pdf"
                },
                content = function(file) {
                  pdf(file)
                  mods <- get_built_models(MyBiomodModelOut, run = 'RUN1')
                  bm_PlotResponseCurves(MyBiomodModelOut, mods, fixed.var = 'min')
                  dev.off()
                }
              )
              
# ===============================
              # Descargar PDF para el gráfico de Response Curves Bivariate
              output$downloadResponseCurvesBivariatePlotPDF <- downloadHandler(
                filename = function() {
                  "responseCurvesBivariatePlot.pdf"
                },
                content = function(file) {
                  pdf(file)
                  mods <- get_built_models(MyBiomodModelOut, run = 'RUN2')
                  bm_PlotResponseCurves(MyBiomodModelOut, mods, fixed.var = 'median', do.bivariate = TRUE)
                  dev.off()
                }
              )
              
              incProgress(1/10, detail = "Running selected models...")
              incProgress(total_progressbio, detail = "Finished")
              
            }
          }
        })
        ########3

        
      } #########añadido aqui este añadido este biomod2
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    }) #######trycatch
  })
  
  
  
  
  
  
  
  ####################################--------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  
  
  
  # ---- second "Load and Plot Maps" tab (tab8) ----
  # Triggered by "Load Leaflet Map" on tab8. Reads the uploaded raster and renders it as
  # an interactive Leaflet map with a satellite/OSM base-layer toggle and a color legend
  # (this tab has no separate static-plot output, unlike tab4).
  observeEvent(input$load_leaflet_button_2, {
    tryCatch({
      if (is.null(input$file_maps2)) {
        showModal(modalDialog(
          title = "Error",
          "You need to upload a database to continue."
        ))
        return()
      }
      
      withProgress(message = 'Loading maps...', value = 0, {
        
        incProgress(0.3, detail = "Reading raster file...")
        
        # Leer el archivo raster
        raster_file <- tryCatch({
          raster(input$file_maps2$datapath)
        }, error = function(e) {
          showModal(modalDialog(
            title = "Error",
            paste("Error loading raster file:", e$message)
          ))
          return(NULL)
        })
        
        if (is.null(raster_file)) {
          return()
        }
        
        # Visualizar en Leaflet con opciones mejoradas
        output$leaflet_map_2 <- renderLeaflet({
          leaflet() %>%
            addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
            addProviderTiles(providers$OpenStreetMap, group = "OSM") %>%
            addRasterImage(raster_file, opacity = 0.8, colors = colorNumeric("viridis", values(raster_file), na.color = "transparent"), group = "Raster") %>%
            addLayersControl(
              baseGroups = c("Satellite", "OSM"),
              overlayGroups = c("Raster"),
              options = layersControlOptions(collapsed = FALSE)
            ) %>%
            addLegend(pal = colorNumeric("viridis", values(raster_file), na.color = "transparent"),
                      values = values(raster_file),
                      title = "Raster Values",
                      position = "bottomright")
        })
        
        incProgress(1, detail = "Map loaded successfully.")
        
      })
      
    }, error = function(e) {
      showModal(
        modalDialog(
          title = "Error",
          paste("Something went wrong:", e$message),
          easyClose = TRUE,
          footer = NULL
        )
      )
    })
  })
  ####################################--------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  ####################################-------------------------------------------------
  
  
  # Remove urbanization
  # ---- "Remove urbanization" tab (tab10) ----
  # Triggered by "Run Analysis". Loads the urbanization raster and the potential-
  # distribution raster, merges them (terra/raster::merge - urbanization values overwrite
  # the modeled distribution where present) to mask out urbanized cells, writes the result
  # to disk as .asc, and renders all three rasters (urbanization, original distribution,
  # merged result) on separate Leaflet maps.
  observeEvent(input$ejecutar, {

    tryCatch({
      
      withProgress(message = 'Loading maps...', value = 0, {
        total_iterationsurb <- 1
        total_progressurb <- 1
        # Aquí va el código para realizar el análisis
        # Actualiza el valor de la barra de progreso en porcentaje
        for (i in 1:total_iterationsurb) {
          
          incProgress(1/10, detail = "Ploting...")
          
          req(input$archivoUrban)
          req(input$archivomodelado)
          req(input$nombreSalida)
          archivoUrban <- input$archivoUrban$datapath
          archivomodelado <- input$archivomodelado$datapath
          nombreSalida <- input$nombreSalida
          incProgress(2/10, detail = "Ploting...")
          
          urbancapa <- raster(archivoUrban)
          modelado <- raster(archivomodelado)
          modeladourbancapa <- merge(urbancapa, modelado)
          incProgress(2/10, detail = "Ploting...")
          
          plot(modeladourbancapa)
          writeRaster(modeladourbancapa, filename = paste0(nombreSalida, ".asc"))
          
          incProgress(2/10, detail = "Ploting...")
          
          ###
          
          output$mapa_urbancapa <- renderLeaflet({
            leaflet() %>%
              addTiles() %>%
              addRasterImage(modeladourbancapa, opacity = 0.8) %>%
              setView(lng = -90, lat = 30, zoom = 3)
          })
          incProgress(1/10, detail = "Ploting...")
          output$mapa_urban <- renderLeaflet({
            leaflet() %>%
              addTiles() %>%
              addRasterImage(urbancapa, opacity = 0.8) %>%
              setView(lng = -90, lat = 30, zoom = 3)
          })
          incProgress(1/10, detail = "Ploting...")
          output$mapa_modelado <- renderLeaflet({
            leaflet() %>%
              addTiles() %>%
              addRasterImage(modelado, opacity = 0.8) %>%
              setView(lng = -90, lat = 30, zoom = 3)
          })
          ###
          incProgress(1/10, detail = "Ploting...")
          incProgress(total_progressurb, detail = "Proceso completado")
          
        }
      })
      
      showModal(modalDialog(
        title = "Success",
        "Database created successfully!"
      )) 
      
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong:", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    })
    
  })
  #############################3 remove urban
  
  
  #################################################
  #################################################
  ################################################# Calculate area
  # ---- "Calculate area" tab (tab11) ----
  # NOTE: these library() calls execute again here, in the middle of server()'s body
  # (they run once per app session start, not once per click) - redundant with the
  # top-of-file library() calls but harmless since library() is idempotent.
  # NOTE: this reassigns `reactiveRaster` as a reactiveValues(data = NULL) object, whereas
  # earlier in server() (see near the top, "Variables reactivas bien definidas")
  # `reactiveRaster` was created as a plain reactiveVal(NULL) - a different reactive type
  # with a different access pattern (reactiveRaster() vs reactiveRaster$data). Because
  # this second assignment runs every time a new session starts (before any button here
  # is clicked) and nothing between the two assignments reads the reactiveVal version,
  # it simply overwrites the name; the earlier reactiveVal(NULL) declaration ends up dead.
  # Kept as-is since not part of this tab's own behavior.

# Load necessary libraries
library(shiny)
library(terra)
library(viridis)

# Define a reactiveValues object to store the raster
reactiveRaster <- reactiveValues(data = NULL)

# Calculate Area and Display on Map using `terra`
# Triggered by "Calculate Area of Suitability": loads the uploaded raster, applies the
# suitability threshold (cells below it become NA), computes the suitable area and the
# total mapped area in km2 (terra::cellSize + global sum), stores the thresholded raster
# in reactiveRaster$data for the map/download outputs below, and shows both the numeric
# result and a natural-language summary (summarize_area_result()).
observeEvent(input$calcularArea, {
  tryCatch({
    req(input$archivoRaster)
    req(input$umbralSuitability)

    withProgress(message = 'Calculating...', value = 0, {
      archivoRaster <- input$archivoRaster$datapath
      umbralSuitability <- as.numeric(input$umbralSuitability)

      incProgress(2/10, detail = "Loading raster data...")
      rasterData <- rast(archivoRaster)[[1]]  # Load only the first band

      incProgress(2/10, detail = "Applying threshold...")
      rasterFiltered <- rasterData
      rasterFiltered[rasterFiltered < umbralSuitability] <- NA  # Apply threshold filter

      incProgress(2/10, detail = "Calculating cell area...")
      cell_area_m2 <- cellSize(rasterFiltered, unit = "m", mask = TRUE)

      incProgress(2/10, detail = "Summing suitable area...")
      areaSuitability <- global(cell_area_m2, fun = "sum", na.rm = TRUE)[1, 1] / 1e6  # km²

      total_cell_area_m2 <- cellSize(rasterData, unit = "m", mask = TRUE)
      areaTotal <- global(total_cell_area_m2, fun = "sum", na.rm = TRUE)[1, 1] / 1e6  # km²

      incProgress(2/10, detail = "Finalizing...")
      reactiveRaster$data <- rasterFiltered  # Store for plotting/export

      # Output numerical result
      output$Result <- renderPrint({
        paste("Area of Suitability above", umbralSuitability, ":", round(areaSuitability, 2), "km²")
      })

      output$area_summary_text <- renderUI({
        div(class = "well", summarize_area_result(areaSuitability, areaTotal, umbralSuitability))
      })

      # Output filtered map
      output$areaMap <- renderPlot({
        req(reactiveRaster$data)
        plot(reactiveRaster$data,
             main = paste("Suitability Area (Threshold:", umbralSuitability, ")"),
             col = viridis(10, option = "D"),
             legend.args = list(text = "Suitability", side = 4, line = 2))
      })

      invalidateLater(1000, session)
    })
  }, error = function(e) {
    showModal(modalDialog(
      title = "Error",
      paste("Something went wrong:", e$message),
      easyClose = TRUE,
      footer = NULL
    ))
  })
})

# Download the thresholded suitability map as .asc
output$downloadAscThreshold <- downloadHandler(
  filename = function() { "suitability_map.asc" },
  content = function(file) {
    req(reactiveRaster$data)
    writeRaster(reactiveRaster$data, file, overwrite = TRUE)
  }
)

# Download the suitability map as PDF
output$downloadPdfThreshold <- downloadHandler(
  filename = function() { "suitability_map.pdf" },
  content = function(file) {
    req(reactiveRaster$data)
    pdf(file, width = 8, height = 6)
    plot(reactiveRaster$data,
         main = paste("Suitability Area (Threshold:", input$umbralSuitability, ")"),
         col = viridis(10, option = "D"),
         legend.args = list(text = "Suitability", side = 4, line = 2))
    dev.off()
  }
)

  #################################
  #############################################3
  #######################################################3
  ######################################### Partial roc
  # ---- "Partial ROC Analysis" tab (tab9) ----
  # Shared implementation for both "Run ROC" buttons: loads the prediction raster and the
  # validation occurrence CSV (auto-detecting the lon/lat column names), runs
  # ntbox::pROC() with the requested bootstrap settings, and renders the summary table,
  # detailed results table, and a plain-language interpretation (interpret_partial_roc()).
  # `rescale_100` divides the raster by 100 first for models whose suitability values are
  # on a 0-100 scale (typical biomod2 output) instead of 0-1.
  run_partial_roc_analysis <- function(rescale_100) {
    tryCatch({
      req(input$sdm_mod, input$occ_proc)

      output$errorMessage <- renderText({ "" })

      mod <- raster::raster(input$sdm_mod$datapath)
      if (raster::nlayers(mod) > 1) mod <- mod[[1]]
      if (rescale_100) mod <- mod / 100

      occ <- read.csv(input$occ_proc$datapath)
      lon_col <- grep("^(lon|longitude|x)$", colnames(occ), ignore.case = TRUE, value = TRUE)[1]
      lat_col <- grep("^(lat|latitude|y)$", colnames(occ), ignore.case = TRUE, value = TRUE)[1]
      if (is.na(lon_col) || is.na(lat_col)) {
        stop("The validation CSV must have longitude/latitude columns (accepted names: lon/longitude/x, lat/latitude/y).")
      }
      test_data <- occ[, c(lon_col, lat_col)]
      colnames(test_data) <- c("longitude", "latitude")

      withProgress(message = 'Running Partial ROC...', value = 0.2, {
        result <- ntbox::pROC(continuous_mod = mod, test_data = test_data,
                               n_iter = input$iter, E_percent = input$omission,
                               boost_percent = input$randper, parallel = FALSE)
        incProgress(0.8)
      })

      output$summaryroc <- renderTable({
        data.frame(Metric = names(result$pROC_summary), Value = round(unname(result$pROC_summary), 4))
      })

      output$resultsroc <- DT::renderDataTable({
        DT::datatable(round(result$pROC_results, 4), options = list(pageLength = 5))
      })

      output$roc_summary_text <- renderUI({
        div(class = "well", interpret_partial_roc(result$pROC_summary))
      })

    }, error = function(e) {
      output$errorMessage <- renderText({ paste("Something went wrong:", e$message) })
      output$roc_summary_text <- renderUI({ NULL })
    })
  }

  # "Run ROC (0-1)" - raster already scaled 0-1.
  observeEvent(input$runButtonEnmEval, {
    run_partial_roc_analysis(rescale_100 = FALSE)
  })

  # "Run ROC (0-100)" - raster scaled 0-100 (e.g. straight from biomod2), gets divided by
  # 100 before the same analysis.
  observeEvent(input$runButtonBiomod2, {
    run_partial_roc_analysis(rescale_100 = TRUE)
  })








################################
  #############################################3
  #######################################################3
  #######################gains and looses
  # ---- "Gains and Losses Plot" tab (tab12) ----
  # Triggered by "Run Analysis". Loads the two rasters (present/future or scenario A/B),
  # aligns them (resample), normalizes to a 0-1 scale if they look like 0-100 biomod2
  # output, binarizes both at a fixed 0.5 threshold, then flags "gain" cells (unsuitable
  # -> suitable) and "loss" cells (suitable -> unsuitable). Computes areas in km2 for gain,
  # loss and each map's suitable area, shows a natural-language summary
  # (summarize_gains_losses()), plots both change maps and wires up their downloads.
observeEvent(input$run_analysis_btn, {

  req(input$mapa_presente_input, input$mapa_futuro_input)

  withProgress(message = "Running gains & losses analysis...", value = 0, {

    message("Gains & Losses analysis started")

    incProgress(0.2, detail = "Loading rasters")

    pres <- terra::rast(input$mapa_presente_input$datapath)
    fut  <- terra::rast(input$mapa_futuro_input$datapath)

    if (terra::nlyr(pres) > 1) pres <- pres[[1]]
    if (terra::nlyr(fut)  > 1) fut  <- fut[[1]]

    fut <- terra::resample(fut, pres, method = "near")

    # Normalizar si es BIOMOD2 (0–100)
    if (terra::global(pres, "max", na.rm = TRUE)[1,1] > 1) pres <- pres / 100
    if (terra::global(fut,  "max", na.rm = TRUE)[1,1] > 1) fut  <- fut  / 100

    incProgress(0.4, detail = "Binarizing maps")

    thr <- 0.5
    pres_bin <- pres > thr
    fut_bin  <- fut  > thr

    incProgress(0.6, detail = "Calculating gains & losses")

    gain <- (fut_bin == 1) & (pres_bin == 0)
    loss <- (fut_bin == 0) & (pres_bin == 1)

    terra::values(gain)[terra::values(gain) == 0] <- NA
    terra::values(loss)[terra::values(loss) == 0] <- NA

    message("Gain cells: ", sum(!is.na(terra::values(gain))))
    message("Loss cells: ", sum(!is.na(terra::values(loss))))

    # Guardar automático para debug
    terra::writeRaster(gain, "gain_debug.tif", overwrite = TRUE)
    terra::writeRaster(loss, "loss_debug.tif", overwrite = TRUE)

    incProgress(0.7, detail = "Calculating areas")

    area_km2 <- function(binary_rast) {
      v <- terra::global(terra::cellSize(binary_rast, unit = "m", mask = TRUE), fun = "sum", na.rm = TRUE)[1, 1]
      if (is.na(v)) 0 else v / 1e6
    }

    gain_km2 <- area_km2(gain)
    loss_km2 <- area_km2(loss)
    pres_suit <- pres_bin
    terra::values(pres_suit)[terra::values(pres_suit) == 0] <- NA
    fut_suit <- fut_bin
    terra::values(fut_suit)[terra::values(fut_suit) == 0] <- NA
    pres_km2 <- area_km2(pres_suit)
    fut_km2 <- area_km2(fut_suit)

    output$gains_losses_summary_text <- renderUI({
      div(class = "well", summarize_gains_losses(gain_km2, loss_km2, pres_km2, fut_km2))
    })

    incProgress(0.8, detail = "Rendering plots")

    output$Gains_plot <- renderPlot({
      plot(gain, col = "darkgreen", main = "Gains (0 → 1)")
    })

    output$Losses_plot <- renderPlot({
      plot(loss, col = "red", main = "Losses (1 → 0)")
    })

    output$download_Gains <- downloadHandler(
      filename = function() "gains_map.tif",
      content = function(file) {
        terra::writeRaster(gain, file, overwrite = TRUE)
      }
    )

    output$download_Losses <- downloadHandler(
      filename = function() "losses_map.tif",
      content = function(file) {
        terra::writeRaster(loss, file, overwrite = TRUE)
      }
    )

    incProgress(1, detail = "Done")
  })
})


##############################
  #############################################3
  #######################################################3
  #######################gains and looses





  
  #################################################################################################################
  #################################################ENMTools########################################################
  #################################################################################################################
  
  
  
  # ---- "ENMTools" tab (tab13) ----
  # Triggered by "Run ENMTools". This is the largest observer in the app: it stacks the
  # uploaded environmental layers, builds an ENMTools `enmtools.species` object for each
  # species (presence points + a background buffer + background/pseudo-absence points
  # taken from each CSV's Response==0 rows), fits the selected model type(s) for each
  # species, then (depending on what's checked in "checkbox_opciones") runs niche
  # identity/equivalency and background/similarity tests between the two species, plus a
  # rangebreak test. Every model/plot/test produces its own output$... assignment further
  # down in this same block (see the per-model conditionalPanels wired up in the UI).
  observeEvent(input$run_enmtools, {

    tryCatch({

      if (is.null(input$sp1_enmtools) || is.null(input$sp2_enmtools) || is.null(input$layerFilesENM) || is.null(input$model_niche) || length(input$model_niche) == 0 || is.null(input$options_rblmodel)) {
        showModal(modalDialog(
          title = "Error",
          "You need to fill out the required fields to continue."
        ))
        
      } else {
        
        withProgress(message = 'Loading maps...', value = 0, {
          total_iterationsurb <- 1
          total_progressurb <- 1
          # Aquí va el código para realizar el análisis
          # Actualiza el valor de la barra de progreso en porcentaje
          for (i in 1:total_iterationsurb) {
            
            incProgress(1/10, detail = "Ploting...")
            
            req(input$layerFilesENM)
            
            # Leer todos los archivos .asc seleccionados
            env <- lapply(input$layerFilesENM$datapath, terra::rast)
            
            # Apilar las capas raster en un objeto 'SpatRaster'
            env <- do.call(c, env)
            
            # Asignar nombres a las capas
            names(env) <- input$layerFilesENM$name
            
            env <- setMinMax(env)
            env <- check.env(env)
            
            incProgress(1/10, detail = "Ploting...")
            
            # Cargar el archivo csv
            datosBP_input <- input$sp1_enmtools
            datosBP <- read.csv(datosBP_input$datapath)
            
            
            # Filtrar las filas donde Response sea 0
            datos_filtradosPP <- subset(datosBP, Response == 1)
            
            # Renombrar las columnas a lon y lat
            names(datos_filtradosPP)[names(datos_filtradosPP) == "X"] <- "lon"
            names(datos_filtradosPP)[names(datos_filtradosPP) == "Y"] <- "lat"
            
            # Crear el objeto species para ENMTools
            sp1 <- enmtools.species(species.name = "sp1", 
                                    presence.points = vect(datos_filtradosPP[, c("lon", "lat")]))
            
            
            
            datos_filtradosBP <- subset(datosBP, Response == 0)
            names(datos_filtradosBP)[names(datos_filtradosBP) == "X"] <- "lon"
            names(datos_filtradosBP)[names(datos_filtradosBP) == "Y"] <- "lat"
            crs(sp1$presence.points) <- crs(env)
            sp1$range <- background.raster.buffer(sp1$presence.points, 50000, mask = env)
            
            
            background_sp <- SpatialPoints(coords = datos_filtradosBP[, c("lon", "lat")])
            
            crs(background_sp) <- crs(env)
            
            bp_spatvector <- as(background_sp, "SpatVector")
            
            sp1$background.points <- bp_spatvector
            sp1 <- check.species(sp1) 
            
            
            incProgress(1/10, detail = "Ploting...")
            
            
            
            ############3ESPECIE 2
            datosBP2_input <- input$sp2_enmtools
            datosBP2 <- read.csv(datosBP2_input$datapath)
            
            # Filtrar las filas donde Response sea 0
            datos_filtradosPP_2 <- subset(datosBP2, Response == 1)
            
            # Renombrar las columnas a lon y lat
            names(datos_filtradosPP_2)[names(datos_filtradosPP_2) == "X"] <- "lon"
            names(datos_filtradosPP_2)[names(datos_filtradosPP_2) == "Y"] <- "lat"
            
            # Crear el objeto species para ENMTools
            sp2 <- enmtools.species(species.name = "sp2", 
                                    presence.points = vect(datos_filtradosPP_2[, c("lon", "lat")]))
            
            
            
            datos_filtradosBP_2 <- subset(datosBP2, Response == 0)
            names(datos_filtradosBP_2)[names(datos_filtradosBP_2) == "X"] <- "lon"
            names(datos_filtradosBP_2)[names(datos_filtradosBP_2) == "Y"] <- "lat"
            crs(sp2$presence.points) <- crs(env)
            sp2$range <- background.raster.buffer(sp2$presence.points, 50000, mask = env)
            
            
            background_sp_2 <- SpatialPoints(coords = datos_filtradosBP_2[, c("lon", "lat")])
            
            crs(background_sp_2) <- crs(env)
            
            bp_spatvector_2 <- as(background_sp_2, "SpatVector")
            
            sp2$background.points <- bp_spatvector_2
            sp2 <- check.species(sp2) 
            
            incProgress(1/10, detail = "Ploting...")
            
            
            ##########
            
            ### sp1
            map <- leaflet() %>%
              # Añadir mapa base
              addProviderTiles("OpenStreetMap.Mapnik") %>%
              # Añadir el rango de la especie
              addRasterImage(sp1$range, colors = "green", opacity = 0.5) %>%
              # Añadir los puntos de presencia
              addCircleMarkers(data = sp1$presence.points, color = "red", radius = 3, group = "Presence Points") %>%
              # Añadir los puntos de fondo
              addCircleMarkers(data = sp1$background.points, color = "blue", radius = 3, group = "Background Points") %>%
              # Añadir capas de control para activar/desactivar las capas
              addLayersControl(overlayGroups = c("Presence Points", "Background Points"),
                               options = layersControlOptions(collapsed = FALSE))
            
            
            output$map_sp1 <- renderLeaflet({    
              map
            })
            
            ###sp2
            map2 <- leaflet() %>%
              # Añadir map2a base
              addProviderTiles("OpenStreetMap.Mapnik") %>%
              # Añadir el rango de la especie
              addRasterImage(sp2$range, colors = "green", opacity = 0.5) %>%
              # Añadir los puntos de presencia
              addCircleMarkers(data = sp2$presence.points, color = "red", radius = 3, group = "Presence Points") %>%
              # Añadir los puntos de fondo
              addCircleMarkers(data = sp2$background.points, color = "blue", radius = 3, group = "Background Points") %>%
              #Añadir capas de control para activar/desactivar las capas
              addLayersControl(overlayGroups = c("Presence Points", "Background Points"),
                               options = layersControlOptions(collapsed = FALSE))
            
            
            output$map_sp2 <- renderLeaflet({    
              map2
            })
            
            ####################################3 modelos
            # NOTE: this section builds the per-model ENMs for species 1 and 2 based on
            # input$options_species_model (radio button "Would you like to build an ENM
            # for both species?", 1 = Yes, 2 = "No, species 2 data is for overlap analysis
            # only"). As written: the `== 1` branch immediately below only builds models
            # for species 1 (into output$modelPlot_glm etc.) - species 2 never gets an ENM
            # in this branch, even though the option is labelled "Yes" (build for both).
            # The `== 2` branch further down duplicates that same species-1 model-building
            # code (labelled "especie 1" in a comment) *and then* also builds species-2
            # models (labelled "especie 2", writing to output$modelPlot_glm2 etc.) - i.e.
            # selecting "No" ends up building ENMs for *both* species, the opposite of
            # what the option's label suggests. This looks like the two branches'
            # intended behavior may be swapped, or the "especie 1" duplicate inside the
            # `== 2` branch was left in by mistake. Separately, inside that `== 2` branch
            # the sp2 downloadHandlers for GLM/DM/BC/Maxent are assigned to
            # output$downloadPdf_glmmodel / _dmmodel / _bcmodel / _mxmodel (no "2" suffix)
            # instead of the "...model2" ids the UI actually defines download buttons for
            # (only the GAM one correctly uses "downloadPdf_gammodel2") - so those three
            # sp2 PDF buttons in the UI are wired to nothing, while the *sp1* PDF buttons
            # end up silently re-pointed at the sp2 plots instead (last assignment to the
            # same output id wins). Left unchanged since fixing this would alter behavior.
            #especie 1
            if (input$options_species_model == 1) {
              
              models_selected <- input$model_niche
              
              if ("glm" %in% models_selected) {
                sp1.glm <- enmtools.glm(species = sp1, env = env, test.prop = 0.2)
                output$modelPlot_glm <- renderPlot({ sp1.glm })
                output$modelSummary_glm <- renderPrint({ sp1.glm })
                output$resp_plot_glm <- renderPlot({sp1.glm$response.plots})
                output$test_data_glm <- renderPlot({
                  visualize.enm(sp1.glm, env, plot.test.data = TRUE)
                })
                
                output$downloadPdf_glmmodel <- downloadHandler(
                  filename = function() {
                    "GLM Model.pdf"
                  },
                  content = function(file) {
                    glm_plot_pdf<-plot(sp1.glm)
                    ggsave(file, plot = glm_plot_pdf, device = "pdf")
                  }
                )
              }
              
              if ("gam" %in% models_selected) {
                sp1.gam <- enmtools.gam(sp1, env, test.prop = 0.2)
                output$modelPlot_gam <- renderPlot({ sp1.gam })
                output$modelSummary_gam <- renderPrint({ sp1.gam })
                output$resp_plot_gam <- renderPlot({sp1.gam$response.plots})
                output$test_data_gam <- renderPlot({
                  visualize.enm(sp1.gam, env, plot.test.data = TRUE)
                })
                output$downloadPdf_gammodel <- downloadHandler(
                  filename = function() {
                    "GAM Model.pdf"
                  },
                  content = function(file) {
                    gam_plot_pdf<-plot(sp1.gam)
                    ggsave(file, plot = gam_plot_pdf, device = "pdf")
                  }
                )
                
              }
              
              if ("dm" %in% models_selected) {
                sp1.dm <- enmtools.dm(sp1, env, test.prop = 0.2)
                output$modelPlot_dm <- renderPlot({ sp1.dm })
                output$modelSummary_dm <- renderPrint({ sp1.dm })
                output$resp_plot_dm <- renderPlot({sp1.dm$response.plots})
                output$test_data_dm <- renderPlot({
                  visualize.enm(sp1.dm, env, plot.test.data = TRUE)
                })
                
                output$downloadPdf_dmmodel <- downloadHandler(
                  filename = function() {
                    "DM Model.pdf"
                  },
                  content = function(file) {
                    dm_plot_pdf<-plot(sp1.dm)
                    ggsave(file, plot = dm_plot_pdf, device = "pdf")
                  }
                )
              }
              
              if ("bc" %in% models_selected) {
                sp1.bc <- enmtools.bc(sp1, env, test.prop = 0.2)
                output$modelPlot_bc <- renderPlot({ sp1.bc })
                output$modelSummary_bc <- renderPrint({ sp1.bc })
                output$resp_plot_bc <- renderPlot({sp1.bc$response.plots})
                output$test_data_bc <- renderPlot({
                  visualize.enm(sp1.bc, env, plot.test.data = TRUE)
                })
                output$downloadPdf_bcmodel <- downloadHandler(
                  filename = function() {
                    "BC Model.pdf"
                  },
                  content = function(file) {
                    bc_plot_pdf<-plot(sp1.bc)
                    ggsave(file, plot = bc_plot_pdf, device = "pdf")
                  }
                )
              }
              
              if ("maxent" %in% models_selected) {
                sp1.mx <- enmtools.maxent(sp1, env, test.prop = 0.2)
                output$modelPlot_mx <- renderPlot({ sp1.mx })
                output$modelSummary_mx <- renderPrint({ sp1.mx })
                output$resp_plot_mx <- renderPlot({sp1.mx$response.plots})
                output$test_data_mx <- renderPlot({
                  visualize.enm(sp1.mx, env, plot.test.data = TRUE)
                })
                output$downloadPdf_mxmodel <- downloadHandler(
                  filename = function() {
                    "Maxent Model.pdf"
                  },
                  content = function(file) {
                    mx_plot_pdf<-plot(sp1.mx)
                    ggsave(file, plot = mx_plot_pdf, device = "pdf")
                  }
                )
              }
              
            } # especie 1
            
            
            #
            #especie 2
            if (input$options_species_model == 2) {
              
              #especie 1
              
              models_selected <- input$model_niche
              
              if ("glm" %in% models_selected) {
                sp1.glm <- enmtools.glm(species = sp1, env = env, test.prop = 0.2)
                output$modelPlot_glm <- renderPlot({ sp1.glm })
                output$modelSummary_glm <- renderPrint({ sp1.glm })
                output$resp_plot_glm <- renderPlot({sp1.glm$response.plots})
                output$test_data_glm <- renderPlot({
                  visualize.enm(sp1.glm, env, plot.test.data = TRUE)
                })
                
                output$downloadPdf_glmmodel <- downloadHandler(
                  filename = function() {
                    "GLM Model.pdf"
                  },
                  content = function(file) {
                    glm_plot_pdf<-plot(sp1.glm)
                    ggsave(file, plot = glm_plot_pdf, device = "pdf")
                  }
                )
              }
              
              if ("gam" %in% models_selected) {
                sp1.gam <- enmtools.gam(sp1, env, test.prop = 0.2)
                output$modelPlot_gam <- renderPlot({ sp1.gam })
                output$modelSummary_gam <- renderPrint({ sp1.gam })
                output$resp_plot_gam <- renderPlot({sp1.gam$response.plots})
                output$test_data_gam <- renderPlot({
                  visualize.enm(sp1.gam, env, plot.test.data = TRUE)
                })
                output$downloadPdf_gammodel <- downloadHandler(
                  filename = function() {
                    "GAM Model.pdf"
                  },
                  content = function(file) {
                    gam_plot_pdf<-plot(sp1.gam)
                    ggsave(file, plot = gam_plot_pdf, device = "pdf")
                  }
                )
                
              }
              
              if ("dm" %in% models_selected) {
                sp1.dm <- enmtools.dm(sp1, env, test.prop = 0.2)
                output$modelPlot_dm <- renderPlot({ sp1.dm })
                output$modelSummary_dm <- renderPrint({ sp1.dm })
                output$resp_plot_dm <- renderPlot({sp1.dm$response.plots})
                output$test_data_dm <- renderPlot({
                  visualize.enm(sp1.dm, env, plot.test.data = TRUE)
                })
                
                output$downloadPdf_dmmodel <- downloadHandler(
                  filename = function() {
                    "DM Model.pdf"
                  },
                  content = function(file) {
                    dm_plot_pdf<-plot(sp1.dm)
                    ggsave(file, plot = dm_plot_pdf, device = "pdf")
                  }
                )
              }
              
              if ("bc" %in% models_selected) {
                sp1.bc <- enmtools.bc(sp1, env, test.prop = 0.2)
                output$modelPlot_bc <- renderPlot({ sp1.bc })
                output$modelSummary_bc <- renderPrint({ sp1.bc })
                output$resp_plot_bc <- renderPlot({sp1.bc$response.plots})
                output$test_data_bc <- renderPlot({
                  visualize.enm(sp1.bc, env, plot.test.data = TRUE)
                })
                output$downloadPdf_bcmodel <- downloadHandler(
                  filename = function() {
                    "BC Model.pdf"
                  },
                  content = function(file) {
                    bc_plot_pdf<-plot(sp1.bc)
                    ggsave(file, plot = bc_plot_pdf, device = "pdf")
                  }
                )
              }
              
              if ("maxent" %in% models_selected) {
                sp1.mx <- enmtools.maxent(sp1, env, test.prop = 0.2)
                output$modelPlot_mx <- renderPlot({ sp1.mx })
                output$modelSummary_mx <- renderPrint({ sp1.mx })
                output$resp_plot_mx <- renderPlot({sp1.mx$response.plots})
                output$test_data_mx <- renderPlot({
                  visualize.enm(sp1.mx, env, plot.test.data = TRUE)
                })
                output$downloadPdf_mxmodel <- downloadHandler(
                  filename = function() {
                    "Maxent Model.pdf"
                  },
                  content = function(file) {
                    mx_plot_pdf<-plot(sp1.mx)
                    ggsave(file, plot = mx_plot_pdf, device = "pdf")
                  }
                )
              }
              
              # especie 2
              
              
              models_selected <- input$model_niche
              
              if ("glm" %in% models_selected) {
                sp2.glm <- enmtools.glm(species = sp2, env = env, test.prop = 0.2)
                output$modelPlot_glm2 <- renderPlot({ sp2.glm })
                output$modelSummary_glm2 <- renderPrint({ sp2.glm })
                output$resp_plot_glm2 <- renderPlot({sp2.glm$response.plots})
                output$test_data_glm2 <- renderPlot({
                  visualize.enm(sp2.glm, env, plot.test.data = TRUE)
                })
                
                output$downloadPdf_glmmodel <- downloadHandler(
                  filename = function() {
                    "GLM Model sp2.pdf"
                  },
                  content = function(file) {
                    glm_plot_pdf2<-plot(sp2.glm)
                    ggsave(file, plot = glm_plot_pdf2, device = "pdf")
                  }
                )
              }
              
              if ("gam" %in% models_selected) {
                sp2.gam <- enmtools.gam(sp2, env, test.prop = 0.2)
                output$modelPlot_gam2 <- renderPlot({ sp2.gam })
                output$modelSummary_gam2 <- renderPrint({ sp2.gam })
                output$resp_plot_gam2 <- renderPlot({sp2.gam$response.plots})
                output$test_data_gam2 <- renderPlot({
                  visualize.enm(sp2.gam, env, plot.test.data = TRUE)
                })
                output$downloadPdf_gammodel2 <- downloadHandler(
                  filename = function() {
                    "GAM Model sp2.pdf"
                  },
                  content = function(file) {
                    gam_plot_pdf2<-plot(sp2.gam)
                    ggsave(file, plot = gam_plot_pdf2, device = "pdf")
                  }
                )
                
              }
              
              if ("dm" %in% models_selected) {
                sp2.dm <- enmtools.dm(sp2, env, test.prop = 0.2)
                output$modelPlot_dm2 <- renderPlot({ sp2.dm })
                output$modelSummary_dm2 <- renderPrint({ sp2.dm })
                output$resp_plot_dm2 <- renderPlot({sp2.dm$response.plots})
                output$test_data_dm2 <- renderPlot({
                  visualize.enm(sp2.dm, env, plot.test.data = TRUE)
                })
                
                output$downloadPdf_dmmodel <- downloadHandler(
                  filename = function() {
                    "DM Model sp2.pdf"
                  },
                  content = function(file) {
                    dm_plot_pdf2<-plot(sp2.dm)
                    ggsave(file, plot = dm_plot_pdf2, device = "pdf")
                  }
                )
              }
              
              if ("bc" %in% models_selected) {
                sp2.bc <- enmtools.bc(sp2, env, test.prop = 0.2)
                output$modelPlot_bc2 <- renderPlot({ sp2.bc })
                output$modelSummary_bc2 <- renderPrint({ sp2.bc })
                output$resp_plot_bc2 <- renderPlot({sp2.bc$response.plots})
                output$test_data_bc2 <- renderPlot({
                  visualize.enm(sp2.bc, env, plot.test.data = TRUE)
                })
                output$downloadPdf_bcmodel <- downloadHandler(
                  filename = function() {
                    "BC Model sp2.pdf"
                  },
                  content = function(file) {
                    bc_plot_pdf2<-plot(sp2.bc)
                    ggsave(file, plot = bc_plot_pdf2, device = "pdf")
                  }
                )
              }
              
              if ("maxent" %in% models_selected) {
                sp2.mx <- enmtools.maxent(sp2, env, test.prop = 0.2)
                output$modelPlot_mx2 <- renderPlot({ sp2.mx })
                output$modelSummary_mx2 <- renderPrint({ sp2.mx })
                output$resp_plot_mx2 <- renderPlot({sp2.mx$response.plots})
                output$test_data_mx2 <- renderPlot({
                  visualize.enm(sp2.mx, env, plot.test.data = TRUE)
                })
                output$downloadPdf_mxmodel <- downloadHandler(
                  filename = function() {
                    "Maxent Model sp2.pdf"
                  },
                  content = function(file) {
                    mx_plot_pdf2<-plot(sp2.mx)
                    ggsave(file, plot = mx_plot_pdf2, device = "pdf")
                  }
                )
              }
              
              # especie 2
            }
            
            
            
            
            #######################3 modelos
            # Hypothesis tests: run independently of the models built above, using the
            # sp1/sp2 enmtools.species objects directly with the model type chosen in
            # "model_niche_s". Each checkbox in "checkbox_opciones" enables one test.
            if (1 %in% input$checkbox_opciones) {
              # Realizar Niche identity or equivalency test
              id.glm <- identity.test(species.1 = sp1, species.2 = sp2, env = env, type = input$model_niche_s, nreps = 4)
              
              output$summary_idtest <- renderPrint({
                id.glm
              })
              # Mostrar los resultados en la UI
              output$plot_idtest <- renderPlot({
                id.glm
              })
            }
            
            if (2 %in% input$checkbox_opciones) {
              # Realizar Background or similarity test (Asymmetric)
              bg.bc.asym <- background.test(species.1 = sp1, species.2 = sp2, env = env, type = input$model_niche_s, nreps = 4, test.type = "asymmetric")
              
              output$summary_bctest <- renderPrint({
                bg.bc.asym
              })
              # # Mostrar los resultados en la UI
              output$plot_bctest <- renderPlot({
                bg.bc.asym
              })
            }
            
            if (3 %in% input$checkbox_opciones) {
              # Realizar Background or similarity test (Symmetric)
              bg.dm.sym <- background.test(species.1 = sp1, species.2 = sp2, env = env, type = input$model_niche_s, nreps = 4, test.type = "symmetric")
              output$summary_sym <- renderPrint({
                bg.dm.sym
              })
              # Mostrar los resultados en la UI
              output$plot_sym <- renderPlot({
                bg.dm.sym
              })
            }
            
            
            # Rangebreak test (Glor & Warren 2011): always run regardless of the
            # checkboxes above, using whichever model type was picked in "options_rblmodel".
            model_type_rbl <- switch(input$options_rblmodel,
                                     "1" = "glm",
                                     "2" = "gam",
                                     "3" = "dm",
                                     "4" = "bc",
                                     "5" = "maxent")

            rbl.glm <- rangebreak.linear(sp1, sp2, env, type = model_type_rbl, nreps = 4)

            # Ecospat-based niche overlap/equivalency test (always run too, independent of
            # the checkboxes), shown in the "Ecospat test" results tab.
            esp.bg.sym <- enmtools.ecospat.bg(sp1, sp2, env, test.type = "symmetric")
            incProgress(1/10, detail = "Ploting...")
            
            output$summary_nicheover <- renderPrint({
              esp.bg.sym
            })
            
            
            # Mostrar los resultados en la UI
            output$plot1 <- renderPlot({
              print(esp.bg.sym)
            })
            
            
            
            
            output$downloadPdf_ecospat <- downloadHandler(
              filename = function() {
                paste("mi_plot_esp_bg_sym", Sys.Date(), ".pdf", sep = "")
              },
              content = function(file) {
                # Abre el dispositivo gráfico PDF
                pdf(file)
                
                # Genera el gráfico
                plot(esp.bg.sym)
                
                # Cierra el dispositivo gráfico PDF
                dev.off()
              }
            )
            
            
            
            output$summary_rbl <- renderPrint({
              rbl.glm
            })
            
            
            # Mostrar los resultados en la UI
            output$plot_rbl <- renderPlot({
              rbl.glm
            })
            
            
            
            
            output$downloadPdf_rbl <- downloadHandler(
              filename = function() {
                paste("Rangebreak tests", Sys.Date(), ".pdf", sep = "")
              },
              content = function(file) {
                # Abre el dispositivo gráfico PDF
                pdf(file)
                
                # Genera el gráfico
                plot(rbl.glm)
                
                # Cierra el dispositivo gráfico PDF
                dev.off()
              }
            )
            
            incProgress(1/10, detail = "Ploting...")
            incProgress(total_progressurb, detail = "Proceso completado")
            
          }
        }) #withprogress
        
        
      } #upload
      
    }, error = function(e) {
      # Error handling for a bad internet connection
      if (inherits(e, "error")) {
        
        showModal(
          modalDialog(
            title = "Error",
            paste("Something went wrong.", e$message),
            easyClose = TRUE,
            footer = NULL
          )
        )
      }
    }) #######trycatch
    
  })
  
  
  
  
  
  
  
  #################################################################################################################
  #################################################ENMTools########################################################
  #################################################################################################################
  
  
  
  
  #################################################################################################################
  ###############################################Connectivity######################################################
  #################################################################################################################
  
  
  
  
  
  # ---- "Ecological connectivity" tab (tab14, circuit theory) ----
  # Triggered by "Run Analysis". Loads the presence points (keeping only Response == 1
  # rows) and the potential-distribution raster, upsamples the raster resolution for a
  # finer-grained circuit-theory analysis, and (further below) builds a conductance
  # surface from the habitat raster and runs a circuit-theory-style connectivity/current
  # flow computation (via gdistance) between the presence points, producing the ecological
  # flow map and its downloads.
  observeEvent(input$run_connectivity, {
    withProgress(message = 'Executing connectivity analysis...', value = 0, {
      tryCatch({
        # Step 1: Cargar y procesar coordenadas
        incProgress(1/5, detail = "Loading coordinates...")
        coords_df <- read.csv(input$points_connectivity$datapath)
        
        if (!all(c("X", "Y", "Response") %in% colnames(coords_df))) {
          stop("The input file must contain 'X', 'Y', and 'Response' columns.")
        }
        
        coords_df <- coords_df %>% filter(Response == 1) %>% na.omit()
        coords_sf <- st_as_sf(coords_df, coords = c("X", "Y"), crs = 4326)
        
        if (nrow(coords_sf) < 2) stop("At least two points are required for connectivity analysis.")
        
        # Step 2: Cargar y procesar el mapa de hábitat
        incProgress(1/5, detail = "Processing habitat map...")
        habitat_raster <- raster(input$pot_map_connectivity$datapath)
        
        if (is.na(crs(habitat_raster))) crs(habitat_raster) <- CRS("+proj=longlat +datum=WGS84")
        
        # **AUMENTAR RESOLUCIÓN** 
        habitat_raster <- disaggregate(habitat_raster, fact = 2)  # Más resolución
        
        # Extraer coordenadas de los puntos
        Pj_sample <- st_coordinates(coords_sf)
        
        # Validar que los puntos estén dentro del área del raster
        values_at_points <- raster::extract(habitat_raster, Pj_sample)
        
        if (any(is.na(values_at_points))) {
          print("Some points fall outside the habitat raster. Removing them...")
          valid_points <- !is.na(values_at_points)
          Pj_sample <- Pj_sample[valid_points, , drop = FALSE]
        }
        
        if (nrow(Pj_sample) < 2) stop("Not enough valid points for connectivity analysis.")
        
        # Step 3: Calcular probabilidades de paso
        # Builds a gdistance transition (conductance) surface from the habitat raster -
        # cells with higher suitability conduct "flow" more easily (1/mean_value, so low
        # suitability = high resistance) - then for every pair of presence points, computes
        # the circuit-theory current/passage probability between them (gdistance::passage).
        incProgress(1/5, detail = "Calculating connectivity...")

        if (nrow(Pj_sample) < 2) stop("Insufficient points for connectivity analysis.")
        Pj_combn <- combn(nrow(Pj_sample), 2, simplify = TRUE) %>% t()

        transition_function <- function(x) {
          mean_value <- mean(x, na.rm = TRUE)
          if (is.na(mean_value) || mean_value == 0) return(1)
          1 / mean_value
        }

        transition_matrix <- transition(habitat_raster, transition_function, directions = 8)
        transition_matrix <- geoCorrection(transition_matrix, type = "c", multpl = FALSE)

        passages <- list()
        for (i in 1:nrow(Pj_combn)) {
          locations <- Pj_sample[Pj_combn[i, ], , drop = FALSE]
          print(paste("Processing pair:", i, "of", nrow(Pj_combn)))
          if (any(is.na(locations))) next
          passages[[i]] <- passage(transition_matrix, origin = locations[1, ],
                                   goal = locations[2, ], theta = 0.00001)
          print(paste((i / nrow(Pj_combn)) * 100, "% complete"))
        }

        # Average all pairwise passage rasters into one overall connectivity/flow surface.
        incProgress(1/5, detail = "Finalizing output...")
        
        # **AUMENTAR RESOLUCIÓN EN EL MAPA DE CONECTIVIDAD**
        passages_stack <- stack(passages)
        passages_overlay <- stackApply(passages_stack, indices = rep(1, nlayers(passages_stack)), fun = mean, na.rm = TRUE)
        passages_overlay <- disaggregate(passages_overlay, fact = 2)  # Más resolución
        
        # Guardar resultado para descarga en .asc
        output$download_asc_connec <- downloadHandler(
          filename = function() { "Connectivity_Analysis.asc" },
          content = function(file) {
            writeRaster(passages_overlay, file, format = "ascii", overwrite = TRUE)
          }
        )
        
        # **Graficar la conectividad sobre el mapa original**
        output$connectivity_output <- renderPlot({
          plot(habitat_raster, main = "Connectivity Analysis Output", col = terrain.colors(10))  
          plot(passages_overlay, add = TRUE, alpha = 0.6)  
          points(Pj_sample, col = "blue", pch = 16)  
        })
        
        # Guardar resultado en PDF
        output$download_pdf_connec <- downloadHandler(
          filename = function() { "Connectivity_Map.pdf" },
          content = function(file) {
            pdf(file)
            plot(habitat_raster, main = "Connectivity Analysis Output", col = terrain.colors(10))
            plot(passages_overlay, add = TRUE, alpha = 0.6)
            points(Pj_sample, col = "blue", pch = 16)
            dev.off()
          }
        )
        
      }, error = function(e) {
        showModal(modalDialog(title = "Error", paste("Something went wrong:", e$message), easyClose = TRUE))
      })
    })
  })
  
  
  ###################################
  ############################################
  ##########################################
  
  # Map Inversion in the Map Inverter Tab
  # ---- "Map Inverter" tab (invert_raster) ----
  # Fires as soon as a raster is uploaded: just previews it (no inversion yet).
  observeEvent(input$invertRasterFile, {
    tryCatch({
      req(input$invertRasterFile)

      # Display loaded raster only in the Map Inverter tab
      raster_map <- rast(input$invertRasterFile$datapath)
      output$loadedRasterPlot <- renderPlot({
        plot(raster_map, main = "Loaded Raster Map")
      })
    }, error = function(e) {
      showNotification("An error occurred during the connectivity analysis.", type = "error")
    }) #trycatch
  })

  # Triggered by "Invert Raster": multiplies every cell by -1 (the simplest possible
  # inversion - e.g. turning "higher = more suitable" into "higher = more resistant"),
  # plots the result and wires up its .asc download.
  observeEvent(input$invertRaster, {
    tryCatch({
      req(input$invertRasterFile)
      
      output$invertProgress <- renderUI({withProgress(message = 'Inverting raster...', value = 0, {
        raster_map <- rast(input$invertRasterFile$datapath)
        inverted_raster <- raster_map * -1
        
        incProgress(1)
        output$invertedRasterPlot <- renderPlot({
          plot(inverted_raster, main = "Inverted Raster Map")
        })
        
        # Download the inverted raster in .asc format
        output$downloadInvertedRaster <- downloadHandler(
          filename = function() { "inverted_raster.asc" },
          content = function(file) {
            writeRaster(inverted_raster, file, overwrite = TRUE)
          }
        )
      })})
      #trycatch
    }, error = function(e) {
      showNotification("An error occurred during the connectivity analysis.", type = "error")
    }) #trycatch
  })
  
  
  ################################3
  # ---- "LCP Corridors" tab (lcp_analysis) ----
  # Triggered by "Run Corridor Analysis". Reads the presence points and the resistance
  # raster, fixes common raster issues (missing CRS, NA cells), builds a gdistance
  # transition matrix from 1/resistance (so low resistance = easy movement), then computes
  # the least-cost path between every pair of points (gdistance::shortestPath +
  # costDistance), keeping the cost/distance/importance of each route. Plots all corridors
  # over the resistance map (colored by relative cost) and rasterizes them into a
  # corridors raster; wires up the CSV/.asc/PDF downloads.
  observeEvent(input$runLCP, {
    req(input$pointsCSV, input$resistanceRasterLCP)

    output$lcpProgress <- renderUI({
      withProgress(message = 'Running LCP corridor analysis...', value = 0, {
        tryCatch({
          
          incProgress(1/5, detail = "Loading coordinates...")
          print("Cargando CSV...") 
          
          coords_df <- read_csv(input$pointsCSV$datapath, show_col_types = FALSE) %>%
            select(X, Y, Response) %>%
            filter(Response == 1) %>%
            select(X, Y) %>%
            drop_na()
          
          if (nrow(coords_df) < 2) stop("Se necesitan al menos dos puntos para el análisis.")
          
          coords_sf <- st_as_sf(coords_df, coords = c("X", "Y"), crs = 4326)
          coords_sp <- as(coords_sf, "Spatial")  
          
          print("Estructura de los puntos después de conversión:")
          print(coords_sp)
          
          incProgress(1/5, detail = "Loading resistance raster...")
          print("Cargando raster de resistencia...") 
          
          raster_path <- input$resistanceRasterLCP$datapath
          raster_ext <- tools::file_ext(raster_path)
          
          if (raster_ext %in% c("asc", "bil", "tif", "tiff")) {
            resistance <- raster(raster_path)
          } else {
            stop("Formato de raster no soportado. Use .tiff, .tif, .asc, o .bil")
          }
          
          if (!inherits(resistance, "RasterLayer")) {
            stop("Error: El archivo cargado no es un RasterLayer válido.")
          }
          
          print("Verificando CRS del raster...")
          if (is.na(crs(resistance))) {
            crs(resistance) <- CRS("+proj=longlat +datum=WGS84")
          }
          
          print("Revisando valores NA en el raster...")
          if (any(is.na(getValues(resistance)))) {
            print("Warning: Raster contiene NA. Se reemplazarán.")
            na_value <- max(getValues(resistance), na.rm = TRUE)
            resistance[is.na(resistance)] <- na_value
          }
          
          print("Aumentando resolución del raster...")
          resistance <- disaggregate(resistance, fact = 2)  
          
          print("Verificando que los puntos estén dentro del raster...")
          Pj_sample <- coordinates(coords_sp)
          
          values_at_points <- raster::extract(resistance, Pj_sample)
          
          if (any(is.na(values_at_points))) {
            print("Algunos puntos están fuera del raster. Eliminándolos...")
            valid_points <- !is.na(values_at_points)
            Pj_sample <- Pj_sample[valid_points, , drop = FALSE]
          }
          
          if (nrow(Pj_sample) < 2) stop("No hay suficientes puntos válidos para el análisis.")
          
          incProgress(1/5, detail = "Creating transition matrix...")
          print("Creando matriz de transición...") 
          
          tr <- transition(1 / resistance, transitionFunction = mean, directions = 8)
          tr <- geoCorrection(tr, type = "c")
          
          incProgress(1/5, detail = "Calculating least-cost paths...")
          
          routes <- list()
          for (i in 1:(nrow(Pj_sample) - 1)) {
            for (j in (i + 1):nrow(Pj_sample)) {
              print(paste("Calculando ruta entre puntos", i, "y", j))
              
              route <- shortestPath(tr, Pj_sample[i, , drop = FALSE], Pj_sample[j, , drop = FALSE], output = "SpatialLines")
              total_cost <- costDistance(tr, Pj_sample[i, , drop = FALSE], Pj_sample[j, , drop = FALSE])
              distance <- sp::SpatialLinesLengths(route, longlat = TRUE)
              importance <- 1 / total_cost
              
              route$cost <- total_cost
              route$distance <- distance
              route$importance <- importance
              routes <- append(routes, list(route))
            }
          }
          
          route_list(routes)  
          
          incProgress(1/5, detail = "Plotting results...")
          
          lcp_raster <- raster(resistance)
          for (route in routes) {
            lcp_raster <- rasterize(route, lcp_raster, field = 1, update = TRUE)
          }
          
          corridors_raster(lcp_raster)  
          
          output$resistancePlot <- renderPlot({
            plot(resistance, main = "Resistance Map with Important Corridors", col = terrain.colors(10))
            colors <- colorRampPalette(c("red", "yellow", "green"))(100)
            thresholds <- quantile(sapply(route_list(), function(route) route$cost), probs = seq(0, 1, length.out = 101))
            for (i in 1:length(route_list())) {
              route <- route_list()[[i]]
              color <- colors[findInterval(route$cost, thresholds)]
              lines(route, col = color, lwd = 2)
            }
            points(Pj_sample, col = "blue", pch = 16)
          })
          
          routes_df <- data.frame(
            corridor = 1:length(routes),
            cost = sapply(routes, function(route) route$cost),
            distance_km2 = sapply(routes, function(route) route$distance),
            importance = sapply(routes, function(route) route$importance)
          )
          
          routes_data(routes_df)
          
          output$downloadRoutesCSV <- downloadHandler(
            filename = function() { "corridors_info.csv" },
            content = function(file) {
              write_csv(routes_data(), file)
            }
          )
          
          output$downloadLCPMapASC <- downloadHandler(
            filename = function() { "lcp_resistance_map.asc" },
            content = function(file) {
              writeRaster(corridors_raster(), file, format = "ascii", overwrite = TRUE)
            }
          )
          
          output$downloadCorridorsPDF <- downloadHandler(
            filename = function() { "resistance_map_with_corridors.pdf" },
            content = function(file) {
              pdf(file, width = 8, height = 6)
              plot(resistance, main = "Resistance Map with Important Corridors", col = terrain.colors(10))
              colors <- colorRampPalette(c("red", "yellow", "green"))(100)
              thresholds <- quantile(sapply(route_list(), function(route) route$cost), probs = seq(0, 1, length.out = 101))
              for (i in 1:length(route_list())) {
                route <- route_list()[[i]]
                color <- colors[findInterval(route$cost, thresholds)]
                lines(route, col = color, lwd = 2)
              }
              points(Pj_sample, col = "red", pch = 16)
              dev.off()
            }
          )
          
        }, error = function(e) {
          showModal(modalDialog(title = "Error", paste("Error:", e$message), easyClose = TRUE))
        })
      })
    })
  })

# NOTE: this "shinyApp(ui, server)" call sits *inside* the server function's body (the
# closing brace for `server <- function(input, output, session) { ... }` is the "}" a few
# lines below, not this line). shinyApp() only builds/returns an app description object -
# it doesn't start a server on its own (that requires runApp() or being returned from an
# app.R) - so in practice this just constructs and immediately discards an unused
# shiny.appobj every time a user's browser session starts, without visibly breaking
# anything. It looks like a stray leftover/duplicate of the real, correctly-placed
# shinyApp(ui = ui, server = server) call below (which is the one that actually launches
# the app once, at script load time, after both `ui` and `server` are fully defined).
# Left unchanged since removing it would modify existing code.
shinyApp(ui, server)
###################



} # end of server <- function(input, output, session) { ... }

# Ejecutar la aplicación
# This is the real entry point: builds the Shiny app object from the `ui` and `server`
# definitions above. When this script is run (e.g. via "Run App"), this actually launches
# the EcoNicheS dashboard in a browser/viewer.
shinyApp(ui = ui, server = server)



