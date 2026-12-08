

#To begin, the proper packages must first be installed and loaded. 
#install.packages("shiny")
#install.packages("tidyverse")
#install.packages("ggplot2")
#install.packages("pastecs")
library(shiny)
library(tidyverse)
library(ggplot2)
library(pastecs)


#To allow the Shiny App to create interactive visualizations, the ncd.csv dataset
#is imported and properly reshaped. Since many of the variables in the original
#dataset are redundant, the clean_ncd dataset was created for ease of navigating. 
disease <- read.csv("ncd.csv", header=TRUE)

clean_ncd <- disease %>% select(ParentLocation, SpatialDimValueCode, Location, 
                                Period, Dim1, FactValueNumeric,
                                FactValueNumericLow, FactValueNumericHigh, Value) %>%
  rename( "Region"="ParentLocation", "Country"="Location", "Year"="Period",
          "Sex"="Dim1", "Mean"="FactValueNumeric", 
          "Abbreviation"="SpatialDimValueCode") %>%arrange(desc(Year), Country)


#To ensure the Year variable does not display as a continuous variable, it is 
#converted into an integer
clean_ncd$Year <- as.integer(clean_ncd$Year)



# Define UI for application that explores the relationship between countries and 
#genders as it pertains to dying from a noncommunicable disease between 30-70 
#years old.
ui <- fluidPage(
  
#Formatting & Setup:
  
    # The theme is set to "minty" using the bslib package
    theme = bslib::bs_theme(bootswatch = "minty"),
  
    # The styles.css file is linked to the Shiny App to change things such as
    # the background color and the font of any writing.
    tags$head(tags$link(rel = "stylesheet", type="text/css", href="styles.css")),

    # Application title
    tags$br(),
  titlePanel(
    h1("Probability % of Dying Between 30-70 from Noncommunicable
               Disease")),

        # Ensures a break is included between the title and the Panels
        tags$br(),
   
  # TABS: All the inputs and outputs for the App will reside in one of four tabs.
    tabsetPanel(
      
#FIRST TAB: COMPARING A SINGLE COUNTRY
    tabPanel("Single Country Overview", 
     
    # Inputs: Four Interactive Options.                   
    sidebarLayout(
        sidebarPanel(
          
            # Country
            selectInput("country1", "Select a Country:", 
                        choices = unique(clean_ncd$Country),
                        selected="Afghanistan"),
          
            # Gender
            selectInput("gender1","Select a Gender:", 
                        choices = unique(clean_ncd$Sex), 
                        selected="Male"),
          
            # Color
            selectInput("color1","Select Graph Color:", 
                        choices=c(
                          "Red" = "indianred1",
                          "Orange" = "tan1",
                          "Yellow" = "gold",
                          "Green"= "darkseagreen2",
                          "Blue" = "royalblue1",
                          "Purple" = "mediumpurple1",
                          "Pink" = "pink",
                          "Grey" = "snow3",
                          "Black" = "black"),
                          selected="Red"),
          
            # Years selected
            sliderInput("year1","Select Year Range:", 
                        min = min(clean_ncd$Year), 
                        max = max(clean_ncd$Year),
                        value=c(2005, 2015),
                        step=1,
                        sep=""),
          
            tags$br(),
           
    h3("Did You Know?"),
    p("According to the World Health Organization (WHO), noncommunicable
            diseases killed at least 43 million people in 2021. That's more than 
            the entire population of the state of California!"),
    p("This observational study looks at the risk of dying from cardiovascular
     diseases, cancer, diabetes, or chronic respiratory diseases."),
    p("Although these diseases can affect anyone, low- and middle-income countries
     are most at risk. Unhealthy diet, low physical activity, and exposure to
     tobacco and alcohol are among the leading risk factors."),
    p("Environmental risk factors also exist. Around 5.6 million deaths globally 
    can be attributed to indoor and outdoor air pollution. Although this data 
    only accounts for broader causes of death, pollution-realted deaths mainly 
    consist of ischaemic heart disease, chronic obstructive pulmonary disease, 
    and lung cancer.")

           #textOutput("funFact")
                   ),
        

    # Outputs: One plot, one table, and one box of summary statistics.
    mainPanel(
           plotOutput("ncdPlot1"),
           verbatimTextOutput("ncdSummary1"),
          dataTableOutput("ncdTable1")
                 )
             )
             
         ),
    
#SECOND TAB: COMPARE TWO COUNTRIES    
    tabPanel("Comparison of Two Countries",
             
    # Inputs: Four Interactive Options.              
    sidebarLayout(
        sidebarPanel(
                 
            # Country 1
            selectInput("firstCountry2", "Select First Country:", 
                        choices = unique(clean_ncd$Country),
                        selected="Afghanistan"),
            
            # Country 2
            selectInput("secondCountry2", "Select Second Country:", 
                        choices = unique(clean_ncd$Country),
                        selected="Albania"),
                 
            # Gender
            selectInput("gender2","Select a Gender:", 
                        choices = unique(clean_ncd$Sex), 
                        selected="Male"),
                 
            # Years selected
            sliderInput("year2","Select Year Range:", 
                        min = min(clean_ncd$Year), 
                        max = max(clean_ncd$Year),
                        value=c(2000, 2023),
                        step=1,
                        sep=""),
                 
                 tags$br(),
                 
            h3("Did You Know?"),
            p("In 2021, about 18 million people died from a noncommunicable disease
              before the age of 70. Around 82% of these early deaths happened in
              low- and middle-income countries."),
            p("Comparing two countries can show how much where you live affects
              your health. Differences in income, healthcare access, diet, and
              tobacco use can make the risk very different from one country to
              the next."),
            p("Try comparing a high-income country with a low-income country and
              see how far apart their lines are!")
        ),
               
               
    # Outputs: One plot, one table for the first country, one table for the second.
    mainPanel(
        plotOutput("ncdPlot2", height="600px"),
        #verbatimTextOutput("ncdSummary1"),
               )
    
            ),
    tags$br(),
    
          fluidRow(
            column(6, textOutput("firstCountry2")),
            column(6, textOutput("secondCountry2"))
          ),
    
          fluidRow(
            column(6, dataTableOutput("ncdTable2a")),
            column(6, dataTableOutput("ncdTable2b"))
          )  
 
    ),


#THIRD TAB: COMPARING COUNTRY GENDERS 
tabPanel("Compare by Region",
         
    # Inputs: Four Interactive Options.
    sidebarLayout(
        sidebarPanel(
          
            # Region
            selectInput("region3", "Select a Region:", 
                        choices = unique(clean_ncd$Region),
                        selected="Eastern Mediterranean"),
             
            # Year
            selectInput("year3", "Select a Year:", 
                        choices = unique(clean_ncd$Year),
                        selected="2004"),
             
            # Gender
            selectInput("gender3", "Select a Gender:", 
                        choices = unique(clean_ncd$Sex),
                        selected = "Male"),
             
            # Button to Create/Update the Graph and Tables
            actionButton("create", "Create!"),
            
            tags$br(),
            
            tags$br(),
            
            h3("Did You Know?"),
            p("The World Health Organization groups countries into six regions:
              Africa, the Americas, South-East Asia, Europe, the Eastern
              Mediterranean, and the Western Pacific."),
            p("Even within one region, the risk of dying early from a
              noncommunicable disease can vary a lot between countries. Access to
              healthcare, screening, and treatment plays a big role."),
            p("Cardiovascular diseases, such as heart attacks and strokes, cause
              the most noncommunicable disease deaths worldwide, followed by
              cancers, chronic respiratory diseases, and diabetes.")
            
        ),
           
    #Outputs: One plot.
    mainPanel(
      plotOutput("ncdPlot3", width="100%", height="800px")
             )
           
         )
    
    ),

#FOURTH TAB: COMPARING REGION BY YEAR 
tabPanel("Compare by Gender",
         
    # Inputs: ___ Interactive Options.
  sidebarLayout(
        sidebarPanel(
          
            # Country
            selectInput("country4", "Select a Country:", 
                        choices = unique(clean_ncd$Country),
                        selected="Afghanistan"),
            
            tags$br(),
            
            h3("Did You Know?"),
            p("In most countries, men have a higher risk than women of dying early
              from a noncommunicable disease."),
            p("Part of this gap is linked to risk factors that are more common
              among men in many countries, such as tobacco use and heavy alcohol
              use."),
            p("Reducing early deaths from noncommunicable diseases by one third by
              2030 is one of the United Nations' Sustainable Development Goals
              (Target 3.4).")
              ),
  
    #Outputs: ____
    mainPanel(
              

                  )
    
  
            )
        )

    )
)



# Define Server logic for application that explores the relationship between 
#countries and genders as it pertains to dying from a noncommunicable disease 
#between 30-70 years old.
server <- function(input, output) {

#FIRST TAB:  
  
    # Filter Data by Inputs
    filteredData1 = reactive(clean_ncd %>% filter(Country == input$country1, 
                                               Sex == input$gender1,
                                               Year >= min(input$year1),
                                               Year <= max(input$year1)))
                                               
    # Output Bar Graph
    output$ncdPlot1 <- renderPlot({
       filteredData1()%>%ggplot(aes(Year, Mean))+ geom_col(fill=input$color1)+
        labs(title= paste("Percent Chance of Premature Death:", 
                          input$country1, "(", input$gender1, ")"),
             x="Years", y="Percent Chance of Dying")
      })
    
    # Output Summary Statistics for Filtered Data
    output$ncdSummary1 <- renderPrint({stat.desc(filteredData1()$Mean)%>%
          round(2)
      })
      
    # Output Table for a Yearly Breakdown of Values (by selected gender)
    output$ncdTable1 <- renderDataTable(filteredData1() %>% 
                                         select(Year, FactValueNumericLow,
                                                FactValueNumericHigh, Mean)%>%
      rename("Lower 95% Confidence Interval" = "FactValueNumericLow",
             "Upper 95% Confidence Interval" = "FactValueNumericHigh"))
    
    #output$funFact <- paste(intput$country

    
#SECOND TAB:

    # Filter Data by Inputs
    filteredData2 = reactive(clean_ncd %>% filter(Sex == input$gender2,
                                                Country == input$firstCountry2 |
                                                Country == input$secondCountry2,
                                                Year >= min(input$year2),
                                                Year <= max(input$year2)))
      
 
    # Output Line Graph
    output$ncdPlot2 <- renderPlot({
      filteredData2() %>% ggplot(aes(Year, Mean, colour=Country))+ 
      geom_line(size=2)+
      #scale_color_manual(values = c(input$color2a, input$color2b))+
      labs(title= paste("Comparing the Percent Chance of Premature Death:", 
                        input$firstCountry2,"and", input$secondCountry2,
                        "(", input$gender2, ")"),
           x="Years", y="Percent Chance of Dying")
    })
    
    # Output Table of First Country Selected
    output$ncdTable2a <- renderDataTable(filteredData2() %>% 
                            filter(Country == input$firstCountry2)%>%
                                        select(Year, Mean, FactValueNumericLow,
                                        FactValueNumericHigh)%>%
            rename("Lower 95% CI" = "FactValueNumericLow",
                   "Upper 95% CI" = "FactValueNumericHigh"))

    # Output Table of Second Country Selected
    output$ncdTable2b <- renderDataTable(filteredData2() %>% 
                             filter(Country == input$secondCountry2)%>%
                                           select(Year, Mean, FactValueNumericLow,
                                                  FactValueNumericHigh)%>% 
            rename("Lower 95% CI" = "FactValueNumericLow",
                   "Upper 95% CI" = "FactValueNumericHigh"))
    
    
    #Outputs for Table Titles
    output$firstCountry2 <- renderText({input$firstCountry2})
    output$secondCountry2 <- renderText({input$secondCountry2})
    
    
#THIRD TAB:
    
    # Filter Data by Inputs
    filteredData3 = eventReactive(input$create, {
            clean_ncd %>% filter(Region == input$region3, 
                                                  Sex == input$gender3,
                                                  Year == input$year3)
    })
    
    # Output Bar Graph of all Countries within Selected Region
    output$ncdPlot3 <- renderPlot({
      filteredData3() %>% ggplot(aes(fct_reorder(Country, Mean), Mean, fill=Mean))+ 
        geom_col()+ coord_flip()+
        labs(title= paste("Comparing the Percent Chance of Premature Death:",
                        input$region3,"in", input$year3,
                        "(", input$gender3, ")"),
                        x="Country", y="Percent Chance of Dying")
    })

    
#FOURTH TAB: 
    
    # Filter Data by Inputs

    
}



# Run the application 
shinyApp(ui = ui, server = server)



