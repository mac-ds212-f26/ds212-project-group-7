
# Install packages if needed:
# install.packages(c("shiny", "plotly"))

library(shiny)
library(plotly)

# --------------------------------
# DATA: SUCCESSFUL BANDS
# --------------------------------

bands <- data.frame(
  band = c(
    "A Great Big World",
    "Sam Smith",
    "Bastille",
    "Lake Street Dive",
    "Sylvan Esso",
    "London Grammar",
    "Chet Faker",
    "Chance the Rapper",
    "X Ambassadors",
    "Mayer Hawthorne"
  ),

  date = as.Date(c(
    "2014-07-23",
    "2014-09-18",
    "2014-10-09",
    "2014-11-14",
    "2015-01-23",
    "2015-01-27",
    "2015-04-04",
    "2015-10-23",
    "2016-05-13",
    "2016-06-24"
  )),

  venue = c(
    "Manhattan Center",
    "United Palace Theatre",
    "Radio City Music Hall",
    "Terminal 5",
    "Terminal 5",
    "Terminal 5",
    "Terminal 5",
    "Terminal 5",
    "Terminal 5",
    "Terminal 5"
  ),

  capacity = 3000
)

# --------------------------------
# DATA: SUCCESS FUNNEL
# --------------------------------

success_data <- data.frame(
  stage = c(
    "Small venue headliners",
    "Medium venue headliners",
    "Big venue headliners"
  ),

  bands = c(7000, 400, 21),

  description = c(
    "Started with a small venue",
    "Headlined venues over 700 capacity",
    "Headlined venues over 3,000 capacity"
  )
)

# --------------------------------
# USER INTERFACE
# --------------------------------

ui <- fluidPage(

  titlePanel("The Unlikely Odds of Making It Big"),

  p("Exploring the chances of musical success using
    concert data from New York, 2013–2016."),

  sidebarLayout(

    sidebarPanel(

      h4("Explore the data"),

      selectInput(
        "graph",
        "Choose a visualization:",
        choices = c(
          "Success Funnel",
          "Successful Bands Timeline"
        )
      ),

      hr(),

      h4("Key findings"),

      p("7,000 bands started with small venue performances."),

      p("400 reached medium-sized venues."),

      p("Only 21 reached venues with over 3,000 capacity."),

      p(strong("Making it big is rare!"))
    ),

    mainPanel(

      plotlyOutput("main_graph", height = "550px"),

      hr(),

      h4("About this visualization"),

      textOutput("graph_description"),

      p("Source: The Pudding - The Unlikely Odds of Making It Big (2017)"),

      a(
        "Visit the original article",
        href = "https://pudding.cool/2017/01/making-it-big/",
        target = "_blank"
      )
    )
  )
)

# --------------------------------
# SERVER
# --------------------------------

server <- function(input, output, session) {

  output$main_graph <- renderPlotly({

    # GRAPH 1: SUCCESS FUNNEL

    if (input$graph == "Success Funnel") {

      plot_ly(
        data = success_data,
        x = ~bands,
        y = ~stage,
        type = "bar",
        orientation = "h",
        text = ~paste0(format(bands, big.mark = ","), " bands"),
        textposition = "outside",
        textfont = list(size = 11),
        hovertemplate = paste(
          "<b>%{y}</b><br>",
          "Number of bands: %{x:,}<br>",
          "<extra></extra>"
        ),
        marker = list(
          color = c("#E8A838", "#E47755", "#C94C70")
        )
      ) %>%

        layout(
          title = "How Many Bands Made It Big?",
          xaxis = list(
            title = "Number of bands",
            rangemode = "tozero",
            showgrid = FALSE
          ),
          yaxis = list(
            title = "",
            showgrid = FALSE
          ),
          showlegend = FALSE,
          plot_bgcolor = "white",
          paper_bgcolor = "white",
          margin = list(l = 160, r = 80)
        )

    } else {

      # GRAPH 2: SUCCESSFUL BANDS TIMELINE

      plot_ly(
        data = bands,
        x = ~date,
        y = ~band,
        type = "scatter",
        mode = "markers",
        text = ~paste(
          "<b>", band, "</b><br>",
          "Date: ", format(date, "%B %d, %Y"), "<br>",
          "Venue: ", venue, "<br>",
          "Capacity: Over 3,000"
        ),
        hoverinfo = "text",
        marker = list(
          size = 14,
          color = "#D95F76",
          line = list(color = "white", width = 1)
        ),
        showlegend = FALSE
      ) %>%

        layout(
          title = "When Did These Bands Make It Big?",

          xaxis = list(
            title = "",
            type = "date",
            range = c("2014-07-01", "2016-07-01"),
            tick0 = "2014-07-01",
            dtick = "M3",
            tickformat = "%b %Y",
            showgrid = FALSE,
            zeroline = FALSE,
            showline = TRUE
          ),

          yaxis = list(
            title = "",
            showgrid = TRUE,
            gridcolor = "rgba(120, 120, 120, 0.30)",
            gridwidth = 1,
            zeroline = FALSE,
            automargin = TRUE,
            categoryorder = "array",
            categoryarray = rev(bands$band)
          ),

          showlegend = FALSE,
          plot_bgcolor = "white",
          paper_bgcolor = "white",
          margin = list(l = 160, r = 40, t = 70, b = 60)
        )
    }
  })

  # --------------------------------
  # GRAPH DESCRIPTIONS
  # --------------------------------

  output$graph_description <- renderText({

    if (input$graph == "Success Funnel") {

      paste(
        "This graph shows the decrease in bands as they",
        "progressed toward larger venues. The 400 and 21",
        "represent bands that reached the respective venue",
        "capacity thresholds."
      )

    } else {

      paste(
        "This timeline highlights ten of the 21 bands",
        "identified by The Pudding as reaching major venues.",
        "Each grey horizontal line represents an artist.",
        "Hover over each pink dot to see the date and venue."
      )

    }
  })
}

# --------------------------------
# RUN APPLICATION
# --------------------------------

shinyApp(ui = ui, server = server)
