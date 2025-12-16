library(shiny)
library(dplyr)
library(plotly)

songs <- read.csv('/Users/mimansadahal/Desktop/dida 380J/shiny/love_songs/Pudding_Love_songs.csv')

ui <- fluidPage(
  tags$style("body {background-color: #E5E6DC ;}"),
  titlePanel(HTML("<h1 style='font-family:Georgia; font-weight:bold; font-size:30px; color:#00000;'>
       Is The Love Song Dying?</h1>")),
  fluidRow(
    column(4,
           wellPanel(
             style = "background-color:#F1F2EB; border:none; box-shadow:none;",
             h4("Filter", style = "font-family:'Georgia'; font-weight:bold; color:#00000; font-size:18px;"),
             sliderInput("weeks", "Weeks In Top 10", 0, 50, 0),
             sliderInput("year", "Debut Year",
                         min = 1955, max = 2024, value = c(1955,2024), sep = ""),
             selectInput("category", "Song Category",
                         c("All", "Heartache", "Good Riddance", "Pursuit",
                           "Serenade", "Sexual Confidence", "It's Complicated",
                           "Love Song for the Self")),
             textInput("artist","Artist name"),
             textInput("title", "Title contains")
           )
    ),
    column(8,
           plotlyOutput("plot", height = '500px'))
  ),
  HTML("
<div style='max-width:1550px; margin:auto; padding:25px;'>

  <p style='font-family:Georgia; font-size:16px; color:#393d42;'>
    Love has always ruled the charts, but what qualifies as a “love song” has changed dramatically over time. 
    From the 1960s through the 1980s, the air was filled with grand <i>Serenades</i> and bittersweet 
    <i>Heartache</i> songs that stayed in the top ten for weeks. These types of songs captured the emotional 
    style of the era’s popular music, resonating with listeners and helping define how love showed up on the charts.
  </p>

  <p style='font-family:Georgia; font-size:16px; color:#393d42;'>
    By the 1990s and 2000s, the tone began to shift. <i>Pursuit</i> and <i>Good Riddance</i> songs rose to the top of 
    the charts, showing that love wasn’t always about holding on – it was just as much about letting go. To reflect 
    this sentiment, artists began to write from a place of independence and resilience; they captured a generation 
    that was more self-aware and less willing to romanticize pain.
  </p>

  <p style='font-family:Georgia; font-size:16px; color:#393d42;'>
    In the 2010s and beyond, <i>It’s Complicated</i> and <i>Love Song for the Self</i> took center stage. These newer 
    expressions of love displayed a broader cultural turn toward self-reflection and individuality. Love was no longer 
    defined solely by another person but rather became tied to identity and self-discovery.
  </p>

  <p style='font-family:Georgia; font-size:16px; color:#393d42;'>
    One category, however, stayed strong no matter the decade – <i>Sexual Confidence</i>. Unlike the emotional swings 
    that come from songs about <i>Heartache</i> or the self-doubt of <i>It’s Complicated</i>, these songs celebrate 
    boldness and control. From the coy melodies of the 1960s to the assertive anthems of 2020, the message remains 
    the same: love can be powerful, playful, and unapologetically physical. It’s no surprise that listeners 
    continuously gravitate toward songs that radiate confidence and desire.
  </p>

  <p style='font-family:Georgia; font-size:16px; color:#393d42;'>
    Across these decades, one truth remains: the love song isn’t fading – it’s evolving. From heartbreak to letting go, 
    and from devotion to self-reflection, each era adds a new perspective to the narrative of what love means. The 
    feeling of love endures, even as the melodies and meanings that reflect it keep changing.
  </p>

</div>
")
)

server <- function(input, output) {
  
  filtered_data <- reactive({
    songs %>%
      filter(weeks >= input$weeks[1]) %>%
      filter(between(year, input$year[1], input$year[2])) %>%
      filter(if (input$category == "All") TRUE else category == input$category) %>%
      filter(if (input$artist == "") TRUE else grepl(input$artist, artist, ignore.case = TRUE)) %>%
      filter(if (input$title == "") TRUE else grepl(input$title, title, ignore.case = TRUE))
  })
  
  song_palette <- c(
    "Heartache"= "lightblue",
    "Good Riddance"= "lightgreen",
    "Pursuit"= "orange",
    "Serenade"= "plum",
    "Sexual Confidence"= "red",
    "It's Complicated"= "#FFD54F",
    "Love Song for the Self" = "#E9658D"
  )
  
  output$plot <- renderPlotly({
    data <- filtered_data()
    
    if (input$category == "All") {
      p <- ggplot(data, aes(x = year, y = weeks,
                            text = paste(title, "<br>", artist, "</br>", year))) +
        geom_point(color = "gray", size = 3) +
        labs(title = "Decades of Hits", x = "Debut Year", y = "Weeks in Top 10")+
        theme(
          panel.background = element_rect(fill = "#F1F2EB"),
          plot.background = element_rect(fill = "#F1F2EB"),
          legend.background = element_rect(fill = "#F1F2EB"),
          plot.title = element_text(family = "Georgia", face = "bold", size = 18, color = "#393d42"),
          axis.title = element_text(family = "Georgia",face = "bold", size = 12, color = "#393d42"),
          axis.text  = element_text(family = "Georgia",face = "bold", size = 12, color = "#393d42")
        )

    } else {
      p <- ggplot(data, aes(x = year, y = weeks, color = category,
                            text = paste(title, "<br>", artist, "</br>", year))) +
        geom_point(aes(color = category, size = weeks)) +
        scale_color_manual(values = song_palette) +
        labs(title = "Decades of Hits", x = "Debut Year", y = "Weeks in Top 10")+
        theme(
          panel.background = element_rect(fill = "#F1F2EB"),
          plot.background = element_rect(fill = "#F1F2EB"),
          legend.background = element_rect(fill = "#F1F2EB"),
          plot.title = element_text(family = "Georgia", face = "bold", size = 18, color = "#393d42"),
          axis.title = element_text(family = "Georgia",face = "bold", size = 12, color = "#393d42"),
          axis.text  = element_text(family = "Georgia",face = "bold", size = 12, color = "#393d42")
        )
    }
    
    ggplotly(p, tooltip = "text")
  })
}

shinyApp(ui = ui, server = server)

