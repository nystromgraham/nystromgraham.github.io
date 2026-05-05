################################################################################
# Datasets for Data Story 4: Sewanee utilities & weather
################################################################################

# ******************************************************************************
# Ensure "sewanee_weather.rds" & "utilities.rds" are in your working directory
# ******************************************************************************

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(dplyr)
library(ggplot2)
library(readr)

rm(list = ls()) # clear environment first
dir() # look at files in your working directory

# utilities  ===================================================================
load('utilities.rds') # loads two datasets

# dataset #1: Utilities data for every campus building (water, electricity, natural gas)
# caution: many rows have missing data
utilities %>% as.data.frame %>% head
utilities %>% as.data.frame %>% tail

# dataset #2: Same data for Fall 2025, but with residence hall occupancy information added
# broken down by gender
# caution again: many rows have missing data
fall2025 %>% as.data.frame %>% head
fall2025 %>% as.data.frame %>% tail

# Data Exploration #############################################################

fall2025$building %>% unique()
fall2025$type %>% unique()

## Filter to only look at residential buildings
ResHalls <- fall2025 %>% filter(type %in% c("Residential - Residence Hall",
                                            "Residential - Theme House"))

ResHalls$building %>% unique()

## A Look at Water use by reshall
ggplot(ResHalls,
       aes(x=building,
           y=gal_per_day))+
  geom_col()+
  coord_flip()

## A Look at residential hall capacity
ggplot(ResHalls,
       aes(x=building,
           y=capacity))+
  geom_col()+
  coord_flip()

# making an efficiency comparison category
## This mutate creates a column with a value for comparing efficiency
efficiencyDS <- ResHalls %>% mutate(gal_per_person =
                                      gal_per_day/capacity)

### Plot it ###
ggplot(efficiencyDS,
       aes(x=building,
           y=gal_per_person))+
  geom_col()+
  coord_flip()

## A look at water usage by month for each building.
# The code filters the dataset and separates it by each res hall.
Ayres <- ResHalls %>% filter(building == "Ayres Hall")

ggplot(Ayres,
       aes(x=month,
           y=gal_per_day))+
  geom_col()

## Total water usage for 2025 by month
Totalusage <- fall2025 %>%
  group_by(month) %>%
  summarise(Consumption = sum(gal_per_day))

ggplot(Totalusage,
       aes(x=month,
           y=Consumption))+
  geom_path()

## Total number of res halls
ResHalls$building %>% unique

## Total number of occupancy from dorms (data duplicated by the 4 months, divide by 4)
ResHalls$capacity %>% sum / 4

## Campus wide average Gal per person (average efficiency)
efficiencyDS <-
  efficiencyDS %>%
  mutate(gal_per_person = ifelse(is.finite(gal_per_person),
                                 gal_per_person,
                                 NA))
## turn zeros into NA
efficiencyDS <-
  efficiencyDS %>%
  mutate(gal_per_person = ifelse(gal_per_person == 0,
                                 NA,
                                 gal_per_person))

## Find the avg
efficiencyDS$gal_per_person %>% mean(na.rm = TRUE)

### Project Idea Outline ### ==================================================
#
## Dashboard opens with an open tab that shows statistics for building water use
# efficiency in general, basically a bunch of summary stats for water use.
# could show some graphs for total campus water use across the four months that we
# have data.
## --- Tabs that show basic summary stats:

## the next tab has a UI with the ability to select between residential halls
#  - show occupancy, sq_ft, general stats about the building
#  - have a graph that shows water useage from each month
#  - have a tab or a section that shows the graph for water use efficiency

## Maybe include one last tab with a similar layout, this time looking at all
# other buildings other than reshalls. Do this to compare where water conservation
# efforts should focus?

#===============================================================================
### Dashboard Construction ### =================================================
#===============================================================================

# Water Use app

# Install ShinyDashboard
# install.packages("shinydashboard")

library(dplyr)
library(ggplot2)
library(readr)
library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(bslib)

###################################################################
###################################################################
# Define UI for application



sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Overview", tabName = "dashboard", icon = icon("dashboard")),
    menuItem("Dormitories", icon = icon("th"), tabName = "widgets")
  )
)

body <- dashboardBody(
  tabItems(
    tabItem(tabName = "dashboard",
            #h2(
            fluidRow(

              box(title =  "Introduction",
              'Water utilities represent a major expense for the University. Effective
    monitoring of water use can help the institution understand where water
    conservation efforts should be focused. Implementation of water conservation
    measures based on insights from this dashboard will not only help the University
    reduce yearly expenses, but also contribute to minimizing its ecological
    impact and drive momentum towards its sustainability goals. The data found in
    this dashboard comes from Sewanee utilites data and contains info for the first
    four months of the school year.',
                  solidHeader = TRUE,
                  height = 315,
                  align = "center"),
              box(
                title = "Total 2025 Water Usage", solidHeader = TRUE,
                plotOutput("total", height = 250)
              )
            ),
            fluidRow(
              column(6,
                     infoBox("Dormitories",
                             20,
                             icon = icon("house"),
                             fill = TRUE,
                             width = '40%'),

                     infoBox("Total capacity",
                             ResHalls$capacity %>% sum / 4,
                             icon = icon("users"),
                             fill = TRUE,
                             width = '60%'),

                     infoBox("Avg Daily Water Use", {
                       paste(round(efficiencyDS$gal_per_person %>%
                                     mean(na.rm = TRUE), 1), "gallons per person")
                     },
                     icon = icon("faucet"),
                     fill = TRUE,
                     width = '80%')
              ),
              column(width = 6,
                     box(
                       div(style = "text-align: center;",
                           img(src = "aerialsewanee.jpg",
                               height = "80%",
                               width = "80%")
                       ),
                       height = 340,
                       width = 700
                     )
              ))


  ),

  tabItem(tabName = "widgets",
          #h2(
          fluidRow(

            box(title = 'Dorm Selector',
                "Select a dorm to see its total water use in gallons
                per day and its water use efficency in gallons per day per person.",
                height = 350,

                selectInput('dorm', ## this is the identifier that is passed to server
                            label = "",
                            choices=c("Ayres Hall","Benedict Hall","Cannon Hall",
                                      "Cleveland Hall", "Elliott Hall",
                                      "Emery Hall", "Gorgas Hall","Hodgson Hall",
                                      "Hoffman Hall","Humphreys Hall","Hunter Hall",
                                      "Johnson Hall","Phillips Hall","Quintard Hall",
                                      "Smith Hall","Trezevant Hall","Tuckaway Hall",
                                      "French House","Richardson House", "Spanish House"),
                            width = 400,
                            ),
                img(src = "water.png",
                    height = 200,
                    width = 400,
                    align = "center"),
                align = "center"

                ## list dorms here
            ),
            box(
              title = "2025 Water Usage by Dorm",
              navset_card_underline(

                nav_panel("Total water consumption", plotOutput("dorm",
                                             height = 250)),

                nav_panel("Water use efficiency", plotOutput("efficiency"))

            )
          ),
          fluidRow(
            column(6,

                   infoBoxOutput("dormcap", width = "100%"),
                   infoBoxOutput("avgWU", width = "100%")
            ),

            column(width=6,
                  box(
                    uiOutput('dormimg',
                             align = "center"),
                    height = 340,
                    width = 700))

            #imageOutput("dormimg",
            #            height="80%",
            #            width="80%"))
          )
))
))


header <- dashboardHeader(title = "Sewanee Water")


# Put them together into a dashboardPage
ui <- dashboardPage(
  header,
  sidebar,
  body
)


server <- function(input, output) {
  output$total <- renderPlot({
    ggplot(Totalusage,
           aes(x=month,
               y=Consumption))+
      geom_path(color = "lightblue",
                size = 3)+
      theme_classic()
  })

  output$dorm <- renderPlot({
    dormdata <- efficiencyDS %>%
      filter(building == input$dorm)

    ggplot(dormdata,
           aes(x=month,
               y=gal_per_day))+
      geom_col(fill = "lightblue")+
      labs(title = input$dorm,
           y = "Gallons per day",
           x = "Month of the year")+
      theme_classic()
  })

  output$efficiency <- renderPlot({
    dormdata <- efficiencyDS %>%
      filter(building == input$dorm)

    ggplot(dormdata,
           aes(x=month,
               y=gal_per_person))+
      geom_path(color = "lightblue",
                size = 3)+
      labs(title = input$dorm,
           y = "Gallons per day per person",
           x = "Month of the year")+
      theme_classic()
  })

  output$dormcap <- renderInfoBox({

    infoBox("Total capacity",
            icon = icon("users"),{

              dormcap <- efficiencyDS %>%
                filter(building == input$dorm, month == 8) %>%
                pull(capacity)

              dormcap
            },
            fill = TRUE,
            width = '60%')

  })

  output$avgWU <- renderInfoBox({

    infoBox("Avg Daily Water Use",
            {
              WU<-efficiencyDS %>%
                filter(building == input$dorm) %>%
                pull(gal_per_person) %>%
                mean(na.rm=TRUE) %>%
                round(1)

              paste(WU, "gallons per person")
            },
            icon = icon("faucet"),
            fill = TRUE,
            width = '80%')
  })

  output$dormimg <- renderUI({
    outfile <- gsub(" Hall", "", input$dorm) %>% paste0(".jpg")
    img(src=outfile,
        height="80%", width="80%",  align = "center")
  })
}

shinyApp(ui, server)




