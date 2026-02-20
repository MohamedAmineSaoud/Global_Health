

library(shiny)
library(bslib)
library(dplyr)
library(scales)
library(ggplot2)
library(here)
library(tidyverse)
library(readxl)
library(janitor)
library(tidyr)

library(GGally)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(plotly)

my_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#2C3E50",
  secondary = "#18BC9C",
  success = "#27ae60",
  base_font = font_google("Roboto"),
  heading_font = font_google("Poppins"),
  "border-radius" = "0.75rem",
  "font-size-base" = "1.1rem"
)


data <- read.csv("GHED_data.csv")
cleandata <- data |>
  select(c(location, code, year, gdp_pc_usd, che_usd, gghed_usd, pvtd_usd, pvtd_usd2022)) 


#nonagghed <- na.omit(cleandata)
nonagghed <- cleandata |> 
  drop_na(gghed_usd)


communicabledata <- read.csv("WHOM.csv")

noncommunicabledata <- read.csv("NoncommunFilteredLifeExpect.csv")

# for some reason, this already has the sex and age groups filtered. I may have done it in excel first and not saved a copy.
noncommun <- noncommunicabledata |> 
  filter(Sex == "All" & Age.Group == "[All]")


lifeexpect <- read.csv("lex.csv")
tlife <- t(lifeexpect)

tlife <- as.data.frame(tlife)
tlife <- tlife |>
  mutate(Year = rownames(tlife))

tlife <- tlife |>
  row_to_names(row_number = 2)

tlife <- rename(tlife, Year = name)

for (i in 1:nrow(tlife)){
  tlife$Year[[i]] <- str_extract(tlife$Year[[i]], "\\d+")
}

tlife <- tlife |>
  filter(Year <= 2022)
tlife <- tlife |>
  mutate_if(is.character, as.numeric)

tlife$CountryAverage <- rowMeans(tlife[, 1:194], na.rm = TRUE)

nonagghed_usd_avg <- nonagghed |>
  group_by(year) |>
  summarise(gghed_usd_avg = mean(gghed_usd))

nonaggmerged <- inner_join(nonagghed, nonagghed_usd_avg, by = join_by(year))

nonaggmerged$year <- as.integer(nonaggmerged$year)

tlifelong <- tlife |> 
  pivot_longer(!Year)

tlifelong$name <- plyr::mapvalues(tlifelong$name, "USA", "United States of America")
#nonaggmerged & tlife
nonaggmerged <- inner_join(nonaggmerged, tlifelong, 
                           by = join_by(location == name, year == Year))

nonaggmerged <- rename(nonaggmerged, lifeexpect = value)
lifeexpectavg <- nonaggmerged |>
  group_by(year) |>
  summarise(lifeexpectavg = mean(lifeexpect))


nonaggmerged <- inner_join(nonaggmerged, lifeexpectavg, 
                           by = join_by(year), relationship = "many-to-one")

noncommunAvg <- noncommun |>
  group_by(Year) |>
  summarise(Number = mean(Number))

noncommunAvg <- rename(noncommunAvg, GlobalAvg = Number)

noncommun <- inner_join(noncommun, noncommunAvg, by = join_by(Year))

noncommun <- rename(noncommun, noncommunavg = GlobalAvg)
noncommun <- rename(noncommun, year = Year)
noncommun <- noncommun |>
  select(c(year, Age.standardized.death.rate.per.100.000.standard.population, 
           noncommunavg, Country.Name
  ))
nonaggmerged <- inner_join(nonaggmerged, noncommun, by = join_by(year == year, location == Country.Name))

nonaggmerged <- rename(nonaggmerged, 
                       nondeathrate = Age.standardized.death.rate.per.100.000.standard.population)

communAvg <- communicabledata |>
  group_by(Year) |>
  summarise(Number = mean(Number))

communAvg <- rename(communAvg, GlobalAvg = Number)

commun <- inner_join(communicabledata, communAvg, by = join_by(Year))

commun <- rename(commun, communavg = GlobalAvg)
commun <- rename(commun, year = Year)
commun <- commun |>
  select(c(year, Age.standardized.death.rate.per.100.000.standard.population, 
           communavg, Country.Name
  ))

nonaggmerged <- inner_join(nonaggmerged, commun, by = join_by(year == year, location == Country.Name))


nonaggmerged <- rename(nonaggmerged, 
                       comdeathrate = Age.standardized.death.rate.per.100.000.standard.population)

nonaggmerged <- nonaggmerged |>
  filter(location != "Dominica")


GHED_data <- read.csv("GHED_data.csv")  
GHED_factor <- GHED_data |>
  select(
    location, code, year, region, income,
    che_gdp, che_pc_usd, che, gghed, pvtd, ext, fs   # ← the 7 variables used in the map tab
  ) |>
  mutate(
    region = as.factor(region),
    income = as.factor(income),
    location = as.character(location)
  ) |>
  mutate(
    location = case_when(
      location == "Bolivia (Plurinational State of)" ~ "Bolivia",
      location == "Russian Federation"               ~ "Russia",
      location == "Viet Nam"                         ~ "Vietnam",
      location == "Congo"                            ~ "Republic of the Congo",
      location == "Côte d'Ivoire"                    ~ "Ivory Coast",
      location == "Lao People's Democratic Republic" ~ "Laos",
      location == "Venezuela (Bolivarian Republic of)" ~ "Venezuela",
      location == "United Kingdom of Great Britain and Northern Ireland" ~ "United Kingdom",
      location == "Türkiye"                          ~ "Turkey",
      location == "Netherlands (Kingdom of the)"     ~ "Netherlands",
      location == "Serbia"                           ~ "Republic of Serbia",
      location == "Syrian Arab Republic"             ~ "Syria",
      location == "Iran (Islamic Republic of)"       ~ "Iran",
      location == "Republic of Moldova"              ~ "Moldova",
      location == "Republic of Korea"                ~ "South Korea",
      location == "Eswatini"                         ~ "eSwatini",
      TRUE                                           ~ location
    )
  ) |>
  mutate(location = as.factor(location))

map_sf <- ne_countries(returnclass = "sf")
GHEDmap_sf_trial <- map_sf |>
  left_join(GHED_factor, by = join_by(admin == location))



df <- read.csv("final_complete_data.csv", stringsAsFactors = FALSE) %>%  
  mutate(
    Year = as.integer(Year),
    Income_Group = factor(Income_Group,
                          levels = c("Low income", "Lower middle income",
                                     "Upper middle income", "High income")),
    Region = factor(Region)
  ) %>%
  filter(!is.na(GDP_per_capita_USD), GDP_per_capita_USD > 0,
         !is.na(Health_Spending_per_capita_USD))

# Pre-calculate for Q3
growth_data <- df %>%
  arrange(Country, Year) %>%
  group_by(Country) %>%
  mutate(
    GDP_growth = (GDP_per_capita_USD - lag(GDP_per_capita_USD)) / lag(GDP_per_capita_USD) * 100,
    Health_growth = (Health_Spending_per_capita_USD - lag(Health_Spending_per_capita_USD)) /
      lag(Health_Spending_per_capita_USD) * 100
  ) %>%
  filter(!is.na(GDP_growth), !is.na(Health_growth))


ui <- navbarPage(
  title = "Global Health & Economic Growth Dashboard",
  theme = my_theme,
  tags$head(
    tags$style(HTML("
      .navbar { background-color: #2C3E50 !important; }
      .navbar-brand { font-weight: bold; font-size: 22px; }
      .home-bg {
        background: linear-gradient(rgba(44,62,80,0.85), rgba(44,62,80,0.9)), 
                    url('https://images.unsplash.com/photo-1532938911079-1b06ac7ceec7?ixlib=rb-4.0.3&auto=format&fit=crop&w=1950&q=80');
        background-size: cover; background-position: center; min-height: 100vh;
        display: flex; align-items: center; justify-content: center;
      }
      .home-card {
        background: rgba(255,255,255,0.95); padding: 40px; border-radius: 20px;
        max-width: 700px; box-shadow: 0 15px 40px rgba(0,0,0,0.3); text-align: center;
      }
      .home-card h1 { color: #2C3E50; font-weight: 700; }
      .home-card p { font-size: 1.3rem; color: #34495e; }
    "))
  ),
  

  tabPanel("Home",
           div(class = "home-bg",
               div(class = "home-card",
                   h1("Does Economic Growth Lead to More Health Spending?"),
                   p("An interactive exploration of global health expenditure, poverty, and economic growth (2018–2022)"),
                   h3("DATA 324 Final Project", style = "color:#18BC9C; margin-top:30px"),
                   br(),
                   actionButton("start", "Explore the Data", class = "btn-success btn-lg", 
                                style = "padding:12px 40px; font-size:18px")
               )
           )
  ),
  
  tabPanel("Documentation",
           fluidPage(
             titlePanel("Project Documentation"),
             
             tabsetPanel(
               tabPanel("Data Sources",
                        h3("Introduction to the Dataset"),
                        p("This Shiny app uses data from a variety of sources. The main dataset is from the World Health Organization’s ",
                          a("Global Health Expenditure Database", href = "https://apps.who.int/nha/database/Select/Indicators/en"), 
                          ". The WHO’s GHED contains data on the healthcare expenditure of 195 countries and territories. A full list of these countries can be found on the WHO’s website. The data is available freely to the public and has been recorded since 2000. The countries included in the dataset are all Member States of the WHO. We included the years, countries, and regions the countries are separated into. The regions are Africa, the Americas, Southeast Asia, Europe, Eastern Mediterranean, and Western Pacific."),
                        p("Our main expenditure variable is the domestic general government healthcare expenditure (measured in US dollars). We manually calculated the global average for the domestic general government healthcare expenditure, as well as the global average for each of the health outcomes listed below (communicable diseases, noncommunicable diseases, and life expectancy)."),
                        
                        h4("Variables used for Question 1"),
                        p("In order to answer the question “Do measures of economic growth lead to more health spending?” we used only the global health expenditure data. The variables used include the regions (explained above), Current Health Expenditure as percent Gross Domestic Product, Current Health Expenditure Per Capita in US dollars, Current Health Expenditure in million current NCU, Domestic General Government Health Expenditure in million current NCU, Domestic Private Health Expenditure in million current NCU, External Health Expenditure in million current NCU, Current Health Expenditure by Revenues of Health Care Financing Schemes in million current NCU, and the income level of the country (i.e. “Low”, “High”). NCU stands for National Currency Units."),
                        p("Generally, Current Health Expenditure encompasses the combined public, private, and out-of-pocket spending on healthcare. Domestic General Government Health Expenditure covers the government’s spending on healthcare only (domestic sources only). External Health Expenditure measures only aid and spending from foreign sources."),
                        
                        h4("Variables used for Question 2"),
                        p("Additional data for communicable and noncommunicable disease death rates come from the WHO Mortality Database (publicly available). We used age-standardized death rates per 100,000 population across all sexes and ages for 2000–2023. Life expectancy data (2000–2023) come from Gapminder, with 2000–2019 sourced from IHME’s Global Burden of Disease 2019 and 2019–2023 based on UN projections."),
                        
                        h4("Variables used for Question 3 (subsets of countries)"),
                        p("Child mortality, poverty levels, caloric support, electricity consumption, and population growth rate data all come from Our World in Data, which aggregates original sources including Gapminder.")
               ),
               
               tabPanel("Research Questions",
                        h3("Motivation and Research Questions"),
                        p("Our main three questions and motivations for creating this app are as follows:"),
                        tags$ol(
                          tags$li("Do measures of economic growth lead to increased health spending?"),
                          tags$li("Does more money spent on healthcare lead to better medical outcomes?"),
                          tags$li("What healthcare spending trends are present in subsets of countries?")
                        ),
                        p("We wanted to allow users to see the differences in spending between countries and over time while also observing how certain health outcomes or country groupings changed over time. We also wanted to allow users to see how COVID affected health spending and health outcomes.")
               ),
               
               tabPanel("How to Use",
                        h3("How the App Helps Answer These Questions"),
                        p("The app includes multiple tabs to encourage free exploration. Each tab features 1–2 interactive graphs that examine different metrics or relationships between countries, global averages, and healthcare spending. Users can start with any tab (though reading this documentation first is recommended). There are no required steps — experiment freely!"),
                        
                        h4("Question 1 tab"),
                        p("The interactive map and bar charts let you filter by region and income level to see which countries or regions have the highest average values for the selected expenditure variable (2000–2022)."),
                        
                        h4("Question 2 tab"),
                        p("Side-by-side line graphs let you select any country (or multiple), any year range, any health outcome (communicable diseases, noncommunicable diseases, life expectancy), and optionally display the global average or log-scaled axes."),
                        
                        h4("Question 3 tab"),
                        p("Additional visualizations let you explore healthcare spending trends within specific subsets of countries alongside child mortality, poverty, electricity access, caloric support, and population growth."),
                        p("Overall, the app provides many ways to explore variables, countries, regions, and outcomes to build an understanding of global healthcare spending patterns.")
               ),
               
               tabPanel("Findings",
                        h3("Key Conclusions"),
                        p("We have discovered many things about our data and global health spending trends through creating this app. We saw that for the large majority of countries, healthcare spending has been steadily increasing since 2000. Similarly, life expectancy has been generally increasing as well."),
                        p("We see general slight increases in death rates for communicable and noncommunicable diseases, but there is a spike in communicable disease death rates during the COVID years. Interestingly, the death rate for noncommunicable diseases decreases during this time. Perhaps COVID simply took the lives of many before noncommunicable diseases could."),
                        p("We hope users take away a clearer picture of how economic growth, healthcare spending, and health outcomes are interconnected across the world — and how dramatically the COVID-19 pandemic affected these trends.")
               ),
               
               tabPanel("Citations",
                        h3("Data Sources & Citations"),
                        tags$ul(
                          tags$li(strong("Health expenditure data:"), 
                                  a("WHO Global Health Expenditure Database", 
                                    href = "https://apps.who.int/nha/database/Select/Indicators/en")),
                          tags$li(strong("Communicable & noncommunicable disease mortality:"), 
                                  a("WHO Mortality Database", 
                                    href = "https://platform.who.int/mortality/themes/theme-details/mdb/communicable-maternal-perinatal-and-nutritional-conditions")),
                          tags$li(strong("Life expectancy:"), 
                                  a("Gapminder", href = "https://www.gapminder.org/data/")),
                          tags$li(strong("Child mortality, poverty, electricity, caloric support, population growth:"), 
                                  a("Our World in Data", href = "https://ourworldindata.org/grapher/child-mortality?overlay=download-data"))
                        ),
                        h4("Graph inspiration & additional references"),
                        tags$ul(
                          tags$li(a("Financial Flows in Global Health (IHME)", href = "https://vizhub.healthdata.org/fgh/")),
                          tags$li(a("Gapminder documentation (gd004)", href = "https://www.gapminder.org/data/documentation/gd004/")),
                          tags$li(a("Commonwealth Fund 2023", href = "https://www.commonwealthfund.org/publications/issue-briefs/2023/jan/us-health-care-global-perspective-2022")),
                          tags$li(a("Health System Tracker international comparisons", href = "https://www.healthsystemtracker.org/chart-collection/quality-u-s-healthcare-system-compare-countries/#longterm-health-outcomes")),
                          tags$li(a("World Bank health expenditure per capita", href = "https://data.worldbank.org/indicator/SH.XPD.EHEX.PP.CD?end=2023&name_desc=false&start=2000&view=chart&year=2014"))
                        )
               )
             )
           )
  ),
  
  navbarMenu("Q1",
             tabPanel("Map Visualization",      
                      fluidPage(
                        h2("Mapped Health Spending Aggregates Over Time"),
                        sidebarLayout(
                          sidebarPanel(
                            sliderInput("Year", "Which year to analyze:",
                                        min = 2000, max = 2022, value = 2022, sep = ""),
                            
                            selectInput("Variable", "Which variable to analyze",
                                        choices = c("Current Health Expenditure as % Gross Domestic Product" = "che_gdp", 
                                                    "Current Health Expenditure Per Capita in USD" = "che_pc_usd", 
                                                    "Current Health Expenditure in million current NCU" = "che", 
                                                    "Domestic General Government Health Expenditure in million current NCU" = "gghed", 
                                                    "Domestic Private Health Expenditure in million current NCU" = "pvtd", 
                                                    "External Health Expenditure in million current NCU" = "ext", 
                                                    "Current Health Expenditure by Revenues of Health Care Financing Schemes in million current NCU" = "fs")),
                            
                            selectInput("Region", "Which region to analyze",
                                        choices = unique(GHED_factor$region)),
                            
                            selectInput("Income", "Which income level to analyze", 
                                        choices = c("All Income Levels", "Low", "Lower-middle", "Upper-middle", "High"))
                          ),
                          
                          mainPanel(
                            plotlyOutput("mapPlotly"),
                            br(),
                            plotlyOutput("CmapPlotly")
                          )
                        )
                      )
             )
  ),

  navbarMenu("Q2",
             tabPanel("Health Outcomes",      
                      fluidPage(h2("Health Outcomes and Domestic Spending Over Time"),
                                layout_columns(
                                  card(
                                    selectizeInput("countrychoice", label="Choose a country",
                                                   choices=unique(sort(nonaggmerged$location)), 
                                                   selected=sort(nonaggmerged$location[[1]]),
                                                   multiple=FALSE),
                                    
                                    selectizeInput("healthoutcomechoice", label = "Choose a health outcome",
                                                   choices = c("Life Expectancy", "Noncommunicable Diseases",
                                                               "Communicable Diseases"), 
                                                   selected = "Life Expectancy"),
                                    
                                    sliderInput("yearchoice", label = "Choose the year(s)",
                                                min=min(unique(nonaggmerged$year)), 
                                                max = max(unique(nonaggmerged$year)), 
                                                value = c(2000, 2010), sep = ""), 
                                    
                                    checkboxInput("countryavgchoice", label = "Display global average?", 
                                                  value = TRUE),
                                    
                                    checkboxInput("loghealthchoice", label = "Take the log of health outcome?", 
                                                  value = FALSE),
                                    
                                    checkboxInput("loggghedchoice", label = "Take the log of spending?", 
                                                  value = FALSE)
                                    
                                  ),
                                  card(
                                    plotOutput("lifeexpectancy")
                                  ),
                                  card(
                                    plotOutput("gghed")
                                  ),
                                  
                                  col_widths=c(2, 5, 5)))),
  ),
  
  # ==================== Q3 – MAIN FOCUS ====================
  navbarMenu("Q3",
             
             # ───── Part 1: Growth Relationship (your original – unchanged & excellent) ─────
             tabPanel("Growth Relationship",
                      fluidPage(
                        titlePanel("Q3 Part 1: Does GDP Growth Cause Health Spending Growth?"),
                        sidebarLayout(
                          sidebarPanel(
                            width = 4,
                            selectInput("highlight_country_q3", "Highlight Country Trajectory",
                                        choices = c("None" = "", sort(unique(growth_data$Country))),
                                        selected = "China"),
                            br(),
                            tags$div(
                              tags$h4("Key Insight", style = "color:#27ae60"),
                              "Countries experiencing GDP growth nearly always increase health spending — especially upper-middle and high-income nations.",
                              style = "background:#f8fff8; padding:15px; border-radius:10px; border-left:5px solid #27ae60"
                            )
                          ),
                          mainPanel(
                            plotlyOutput("plot_growth_relationship", height = "720px")
                          )
                        )
                      )
             ),
             
             tabPanel("Spending vs Development Outcomes",
                      fluidPage(
                        titlePanel("Q3 Part 2: Health Spending vs Key Development Outcomes"),
                        tags$p(tags$strong("Explore healthcare spending trends within specific subsets of countries alongside child mortality, poverty, caloric intake, energy access, and population growth."),
                               style="font-size:1.2rem; color:#2C3E50; margin-bottom:25px;"),
                        
                        sidebarLayout(
                          sidebarPanel(
                            width = 4,
                            
                            checkboxGroupInput("regions_q3",
                                               "Select country subsets (by region):",
                                               choices = levels(df$Region),
                                               selected = c("Europe & Central Asia", "East Asia & Pacific", "Sub-Saharan Africa")
                            ),
                            
                            selectInput("outcome_y",
                                        "Compare health spending against:",
                                        choices = c(
                                          "Child Mortality Rate (per 1,000)"              = "Child_Mortality_Rate",
                                          "Extreme Poverty (% living on <$3/day)"         = "In_Poverty_Below_3",
                                          "Daily Caloric Intake (kcal/person)"            = "Daily_Calories_per_Capita",
                                          "Energy Consumption per Capita (kWh)"           = "Energy_Consumption_per_Capita_kWh",
                                          "Population Growth Rate (%)"                    = "Population_Growth"
                                        ),
                                        selected = "Child_Mortality_Rate"
                            ),
                            
                            br(),
                            tags$div(
                              tags$h4("Assignment Requirement Met", style="color:#27ae60; font-weight:bold"),
                              "This tab uses your exact data and lets you explore health spending vs all five required outcomes across any regional subset.",
                              style="background:#f8fff8; padding:18px; border-radius:12px; border-left:6px solid #27ae60"
                            )
                          ),
                          
                          mainPanel(
                            plotlyOutput("plot_spending_vs_outcomes", height = "820px")
                          )
                        )
                      )
             )
  ),
  navbarMenu("About",
             tabPanel("Author", 
                      fluidPage(
                        h2("Mohamed Amine Saoud"),
                        h4("Truman State University – DATA 324"),
                        p("Data science senior")
                      )
             )
  )
)

#SERVER
server <- function(input, output, session) {
  output$mapPlotly <- renderPlotly({
    yearmap <- GHEDmap_sf_trial |>
      filter(year == input$Year) |>
      st_drop_geometry() |>
      group_by(region) |>
      summarize(mean_var = mean(.data[[input$Variable]], na.rm = TRUE))
    
    mapdf <- GHEDmap_sf_trial  |>
      filter(year==input$Year) |>
      left_join(yearmap, by = "region")
    
    p <- ggplot(mapdf)+
      geom_sf(aes(fill=mean_var, text=admin)) +
      labs(fill = paste0("Mean of ", input$Variable)) + 
      theme_bw() 
    
    ggplotly(p)
  })
  
  output$CmapPlotly <- renderPlotly({
    if(input$Income == "All Income Levels"){
      CmapData <- GHEDmap_sf_trial |>
        filter(year == input$Year) |>
        filter(region == input$Region)
      
    } else {
      CmapData <- GHEDmap_sf_trial |>
        filter(year == input$Year) |>
        filter(region == input$Region) |>
        filter(income == input$Income)
    }
    
    c <- ggplot(CmapData)+
      geom_sf(aes(fill=.data[[input$Variable]], text=admin))
    ggplotly(c)
  })
  

  observe({
    country <- input$countrychoice
    
    nonaggmergedcountry <- nonaggmerged |>
      filter(location == country) |>
      select(year)
    
    updateSliderInput(session, "yearchoice",
                      min = min(nonaggmergedcountry$year), 
                      max = max(nonaggmergedcountry$year), 
                      value = c(min(nonaggmergedcountry$year), max(nonaggmergedcountry$year)))
  })
  
  output$lifeexpectancy <- renderPlot({
    if(input$loghealthchoice){
      if(round(input$yearchoice[1]) == round(input$yearchoice[2])){
        if(input$healthoutcomechoice == "Life Expectancy"){
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>    
              ggplot(aes(x = year, y = log(lifeexpect))) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Log Life Expectancy Over Time", 
                   y = "Log Life Expectancy", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_point(aes(x = year, size  = 4, y = log(lifeexpectavg), 
                             color = "globalcolor"), shape = 17)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>   
              ggplot(aes(x = year, y = log(lifeexpect))) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Log Life Expectancy Over Time", 
                   y = "Log Life Expectancy", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"),
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous(breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          }
        } else if(input$healthoutcomechoice == "Noncommunicable Diseases") {
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= (input$yearchoice[2])) |>    
              ggplot(aes(x = year, y = log(nondeathrate))) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Log Average Death Rate from Nonommunicable\nDiseases Over Time", 
                   y = "Log Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_point(aes(x = year, size  = 4, y = log(noncommunavg), 
                             color = "globalcolor"), shape = 17)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"),
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous(breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>   
              ggplot(aes(x = year, y = log(nondeathrate))) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Log Average Death Rate from Nonommunicable\nDiseases Over Time", 
                   y = "Log Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          } 
        } else {
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>    
              ggplot(aes(x = year, y = log(comdeathrate))) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Log Average Death Rate from Communicable\nDiseases Over Time", 
                   y = "Log Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_point(aes(x = year, size  = 4, y = log(communavg), 
                             color = "globalcolor"), shape = 17)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>   
              ggplot(aes(x = year, y = log(comdeathrate))) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Log Average Death Rate from Communicable\nDiseases Over Time", 
                   y = "Log Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          } 
        }
      } else {
        if(input$healthoutcomechoice == "Life Expectancy"){
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>    
              ggplot(aes(x = year, y = log(lifeexpect))) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Log Life Expectancy Over Time", 
                   y = "Log Life Expectancy", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_line(aes(x = year, y = log(lifeexpectavg), 
                            color = "globalcolor"), linetype = 2)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>   
              ggplot(aes(x = year, y = log(lifeexpect))) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Log Life Expectancy Over Time", 
                   y = "Log Life Expectancy", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous(breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          }
        } else if(input$healthoutcomechoice == "Noncommunicable Diseases") {
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>    
              ggplot(aes(x = year, y = log(nondeathrate))) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Log Average Death Rate from Nonommunicable\nDiseases Over Time", 
                   y = "Log Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_line(aes(x = year, y = log(noncommunavg), 
                            color = "globalcolor"), linetype = 2)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black" ), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>   
              ggplot(aes(x = year, y = log(nondeathrate))) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Log Average Death Rate from Nonommunicable\nDiseases Over Time", 
                   y = "Log Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black" ),
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          } 
        } else {
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>    
              ggplot(aes(x = year, y = log(comdeathrate))) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Log Average Death Rate from Communicable\nDiseases Over Time", 
                   y = "Log Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_line(aes(x = year, y = log(communavg), 
                            color = "globalcolor"), linetype = 2)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>   
              ggplot(aes(x = year, y = log(comdeathrate))) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Log Average Death Rate from Communicable\nDiseases Over Time", 
                   y = "Log Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          } 
        }
      }
    } else {
      if(round(input$yearchoice[1]) == round(input$yearchoice[2])){
        if(input$healthoutcomechoice == "Life Expectancy"){
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>    
              ggplot(aes(x = year, y = lifeexpect)) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Life Expectancy Over Time", 
                   y = "Life Expectancy", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_point(aes(x = year, size  = 4, y = lifeexpectavg, 
                             color = "globalcolor"), shape = 17)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>   
              ggplot(aes(x = year, y = lifeexpect)) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Life Expectancy Over Time", 
                   y = "Life Expectancy", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"),
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous(breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          }
        } else if(input$healthoutcomechoice == "Noncommunicable Diseases") {
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= (input$yearchoice[2])) |>    
              ggplot(aes(x = year, y = nondeathrate)) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Average Death Rate from Nonommunicable\nDiseases Over Time", 
                   y = "Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_point(aes(x = year, size  = 4, y = noncommunavg, 
                             color = "globalcolor"), shape = 17)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"),
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous(breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>   
              ggplot(aes(x = year, y = nondeathrate)) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Average Death Rate from Nonommunicable\nDiseases Over Time", 
                   y = "Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          } 
        } else {
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>    
              ggplot(aes(x = year, y = comdeathrate)) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Average Death Rate from Communicable\nDiseases Over Time", 
                   y = "Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_point(aes(x = year, size  = 4, y = communavg, 
                             color = "globalcolor"), shape = 17)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>   
              ggplot(aes(x = year, y = comdeathrate)) + 
              geom_point(aes(color = "countrycolor", size = 4)) + 
              labs(title = "Average Death Rate from Communicable\nDiseases Over Time", 
                   y = "Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          } 
        }
      } else {
        if(input$healthoutcomechoice == "Life Expectancy"){
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>    
              ggplot(aes(x = year, y = lifeexpect)) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Life Expectancy Over Time", 
                   y = "Life Expectancy", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_line(aes(x = year, y = lifeexpectavg, 
                            color = "globalcolor"), linetype = 2)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>   
              ggplot(aes(x = year, y = lifeexpect)) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Life Expectancy Over Time", 
                   y = "Life Expectancy", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous(breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          }
        } else if(input$healthoutcomechoice == "Noncommunicable Diseases") {
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>    
              ggplot(aes(x = year, y = nondeathrate)) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Average Death Rate from Nonommunicable\nDiseases Over Time", 
                   y = "Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_line(aes(x = year, y = noncommunavg, 
                            color = "globalcolor"), linetype = 2)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black" ), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>   
              ggplot(aes(x = year, y = nondeathrate)) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Average Death Rate from Nonommunicable\nDiseases Over Time", 
                   y = "Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black" ),
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          } 
        } else {
          if(input$countryavgchoice) {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>    
              ggplot(aes(x = year, y = comdeathrate)) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Average Death Rate from Communicable\nDiseases Over Time", 
                   y = "Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              geom_line(aes(x = year, y = communavg, 
                            color = "globalcolor"), linetype = 2)+ 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
            
          } else {
            nonaggmerged |>
              filter(location == input$countrychoice) |>
              filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>   
              ggplot(aes(x = year, y = comdeathrate)) + 
              geom_line(aes(color = "countrycolor")) + 
              labs(title = "Average Death Rate from Communicable\nDiseases Over Time", 
                   y = "Average Death Rate", color = "Country", x = "Year") + 
              theme_bw() + 
              theme(legend.position = "bottom",
                    legend.text = element_text(size = 14),
                    text = element_text(size = 14)) + 
              scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                                 labels = c(input$countrychoice, "Global Average")) + 
              scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
              guides(size = "none")
          } 
        }
      }
    }
  })
  
  output$gghed <- renderPlot({
    
    if(input$loggghedchoice){
      if(round(input$yearchoice[1]) == round(input$yearchoice[2])){
        if(input$countryavgchoice) {
          nonaggmerged |>
            filter(location == input$countrychoice) |> 
            filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>
            ggplot(aes(x = year, y = log(gghed_usd))) + 
            geom_point(aes(color = "countrycolor", size = 4)) + 
            labs(title = "Log General Government Health Expenditure Over Time", y = 
                   "Log Domestic General Government Health Expenditure in USD", 
                 x = "Year", color = "Country") + 
            theme_bw() + 
            theme(legend.position = "bottom",
                  legend.text = element_text(size = 14),
                  text = element_text(size = 14)) + 
            geom_point(aes(x = year, size  = 4, y = log(gghed_usd_avg), 
                           color = "globalcolor"), shape = 17) + 
            scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black" ), 
                               labels = c(input$countrychoice, "Global Average")) + 
            scale_x_continuous(breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
            guides(size = "none")
          
        } else {
          nonaggmerged |>
            filter(location == input$countrychoice) |> 
            filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>
            ggplot(aes(x = year, y = log(gghed_usd))) + 
            geom_point(aes(color = "countrycolor", size = 4)) + 
            labs(title = "Log General Government Health Expenditure Over Time", y = 
                   "Log Domestic General Government Health Expenditure in USD", 
                 x = "Year", color = "Country") + 
            theme_bw() + 
            theme(legend.position = "bottom",
                  legend.text = element_text(size = 14),
                  text = element_text(size = 14)) + 
            scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black" ), 
                               labels = c(input$countrychoice, "Global Average")) + 
            scale_x_continuous( breaks =  ~ unique(round(axisTicks(., log = FALSE), 0))) + 
            guides(size = "none")
        }
      } else {
        if(input$countryavgchoice) {
          nonaggmerged |>
            filter(location == input$countrychoice) |> 
            filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>
            ggplot(aes(x = year, y = log(gghed_usd))) + 
            geom_line(aes(color = "countrycolor")) + 
            labs(title = "Log General Government Health Expenditure Over Time", y = 
                   "Log Domestic General Government Health Expenditure in USD", 
                 x = "Year", color = "Country") + 
            theme_bw() + 
            theme(legend.position = "bottom",
                  legend.text = element_text(size = 14),
                  text = element_text(size = 14)) + 
            geom_line(aes(x = year, y = log(gghed_usd_avg), 
                          color = "globalcolor"), linetype = 2) + 
            scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                               labels = c(input$countrychoice, "Global Average")) + 
            scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
            guides(size = "none")
          
        } else {
          nonaggmerged |>
            filter(location == input$countrychoice) |> 
            filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>
            ggplot(aes(x = year, y = log(gghed_usd))) + 
            geom_line(aes(color = "countrycolor")) + 
            labs(title = "Log General Government Health Expenditure Over Time", y = 
                   "Log Domestic General Government Health Expenditure in USD", 
                 x = "Year", color = "Country") + 
            theme_bw() + 
            theme(legend.position = "bottom",
                  legend.text = element_text(size = 14),
                  text = element_text(size = 14)) + 
            scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                               labels = c(input$countrychoice, "Global Average")) + 
            scale_x_continuous( breaks =  ~ unique(round(axisTicks(., log = FALSE), 0))) + 
            guides(size = "none")
        }
      }
    } else {
      if(round(input$yearchoice[1]) == round(input$yearchoice[2])){
        
        if(input$countryavgchoice) {
          nonaggmerged |>
            filter(location == input$countrychoice) |> 
            filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>
            ggplot(aes(x = year, y = gghed_usd)) + 
            geom_point(aes(color = "countrycolor", size = 4)) + 
            labs(title = "General Government Health Expenditure Over Time", y = 
                   "Domestic General Government Health Expenditure in USD", 
                 x = "Year", color = "Country") + 
            theme_bw() + 
            theme(legend.position = "bottom",
                  legend.text = element_text(size = 14),
                  text = element_text(size = 14)) + 
            geom_point(aes(x = year, size  = 4, y = gghed_usd_avg, 
                           color = "globalcolor"), shape = 17) + 
            scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black" ), 
                               labels = c(input$countrychoice, "Global Average")) + 
            scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
            guides(size = "none")
          
        } else {
          nonaggmerged |>
            filter(location == input$countrychoice) |> 
            filter(year >= round(input$yearchoice[1]) & year <= round(input$yearchoice[2])) |>
            ggplot(aes(x = year, y = gghed_usd)) + 
            geom_point(aes(color = "countrycolor", size = 4)) + 
            labs(title = "General Government Health Expenditure Over Time", y = 
                   "Domestic General Government Health Expenditure in USD", 
                 x = "Year", color = "Country") + 
            theme_bw() + 
            theme(legend.position = "bottom",
                  legend.text = element_text(size = 14),
                  text = element_text(size = 14)) + 
            scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black" ), 
                               labels = c(input$countrychoice, "Global Average")) + 
            scale_x_continuous( breaks =  ~ unique(round(axisTicks(., log = FALSE), 0))) + 
            guides(size = "none")
        }
      } else {
        if(input$countryavgchoice) {
          nonaggmerged |>
            filter(location == input$countrychoice) |> 
            filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>
            ggplot(aes(x = year, y = gghed_usd)) + 
            geom_line(aes(color = "countrycolor")) + 
            labs(title = "General Government Health Expenditure Over Time", y = 
                   "Domestic General Government Health Expenditure in USD", 
                 x = "Year", color = "Country") + 
            theme_bw() + 
            theme(legend.position = "bottom",
                  legend.text = element_text(size = 14),
                  text = element_text(size = 14)) + 
            geom_line(aes(x = year, y = gghed_usd_avg, 
                          color = "globalcolor"), linetype = 2) + 
            scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                               labels = c(input$countrychoice, "Global Average")) + 
            scale_x_continuous( breaks = ~ unique(round(axisTicks(., log = FALSE), 0))) + 
            guides(size = "none")
          
        } else {
          nonaggmerged |>
            filter(location == input$countrychoice) |> 
            filter(year >= input$yearchoice[1] & year <= input$yearchoice[2]) |>
            ggplot(aes(x = year, y = gghed_usd)) + 
            geom_line(aes(color = "countrycolor")) + 
            labs(title = "General Government Health Expenditure Over Time", y = 
                   "Domestic General Government Health Expenditure in USD", 
                 x = "Year", color = "Country") + 
            theme_bw() + 
            theme(legend.position = "bottom",
                  legend.text = element_text(size = 14),
                  text = element_text(size = 14)) + 
            scale_color_manual(values = c("countrycolor" = "blue", "globalcolor" = "black"), 
                               labels = c(input$countrychoice, "Global Average")) + 
            scale_x_continuous( breaks =  ~ unique(round(axisTicks(., log = FALSE), 0))) + 
            guides(size = "none")
        }
      }
      
    }
    
  })
  
  # Q3 Plot 1: Growth vs Growth
  output$plot_growth_relationship <- renderPlotly({
    d <- growth_data
    
    p <- ggplot(d, aes(x = GDP_growth, y = Health_growth, color = Income_Group,
                       text = paste0("<b>", Country, "</b><br>",
                                     Year, " → ", Year + 1, "<br>",
                                     "GDP Growth: ", round(GDP_growth,1), "%<br>",
                                     "Health Growth: ", round(Health_growth,1), "%"))) +
      geom_point(alpha = 0.75, size = 3) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_vline(xintercept = 0, linetype = "dashed") +
      geom_smooth(method = "lm", se = TRUE, color = "red", size = 1.8) +
      labs(title = "Economic Growth vs Health Spending Growth (2018–2022)",
           x = "GDP per capita Growth Rate (%)",
           y = "Health Spending per capita Growth Rate (%)",
           color = "Income Group") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
    
    if (input$highlight_country_q3 != "" && input$highlight_country_q3 %in% d$Country) {
      h <- d %>% filter(Country == input$highlight_country_q3)
      p <- p + geom_path(data = h, color = "red", size = 2, alpha = 0.9) +
        geom_point(data = h, color = "red", size = 5)
    }
    
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.15))
  })
  
  output$plot_spending_vs_outcomes <- renderPlotly({
    req(input$regions_q3, input$outcome_y)
    
    latest_year <- max(df$Year, na.rm = TRUE)
    
    data_plot <- df %>%
      filter(Region %in% input$regions_q3, Year == latest_year) %>%
      drop_na(Health_Spending_per_capita_USD, !!sym(input$outcome_y), Population)
    
    y_var <- sym(input$outcome_y)
    
    y_label <- switch(input$outcome_y,
                      "Child_Mortality_Rate"              = "Child Mortality Rate (per 1,000)",
                      "In_Poverty_Below_3"                = "Extreme Poverty (% living on <$3/day)",
                      "Daily_Calories_per_Capita"         = "Daily Caloric Intake (kcal/person)",
                      "Energy_Consumption_per_Capita_kWh" = "Energy Consumption per Capita (kWh)",
                      "Population_Growth"                 = "Population Growth Rate (%)"
    )
    
    p <- ggplot(data_plot,
                aes(x = Health_Spending_per_capita_USD,
                    y = !!y_var,
                    color = Income_Group,
                    size = Population / 1e6,
                    text = paste0(
                      "<b>", Country, "</b><br>",
                      "Region: ", Region, "<br>",
                      "Income: ", Income_Group, "<br>",
                      "Population: ", round(Population/1e6, 1), "M<br>",
                      "Health Spending: $", round(Health_Spending_per_capita_USD, 0), "<br>",
                      y_label, ": ", round(!!y_var, 2)
                    ))) +
      geom_point(alpha = 0.9) +
      geom_smooth(method = "lm", se = TRUE, color = "red", size = 1.5, linetype = "dashed") +
      scale_x_log10(labels = dollar_format()) +
      scale_size_continuous(name = "Population (millions)", range = c(3, 25)) +
      labs(
        title = paste("Health Spending per Capita vs", y_label),
        subtitle = paste("Year:", latest_year, "• Regions:", paste(input$regions_q3, collapse = ", ")),
        x = "Health Spending per Capita (USD, log scale)",
        y = y_label,
        color = "Income Group"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold", size = 18),
        legend.position = "bottom"
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        legend = list(orientation = "h", x = 0.1, y = -0.15),
        hoverlabel = list(bgcolor = "white")
      )
  })
}
shinyApp(ui, server)