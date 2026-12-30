library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(leaflet)
library(DT)
library(plotly)
library(shinyjs)

# ---------------- DATA ----------------
data <- data.frame(
  area = c("Whitefield","Indiranagar","BTM","Yelahanka","Electronic City",
           "Marathahalli","Koramangala","Jayanagar","HSR Layout","Hebbal",
           "Malleshwaram","Rajajinagar","Banashankari","Kengeri","KR Puram",
           "MG Road","Shivajinagar","Basavanagudi","Bellandur","Sarjapur",
           "Nagawara","Hoskote"),
  
  AQI = c(120,90,150,80,110,130,95,100,105,115,85,92,108,70,125,140,135,88,145,132,98,75),
  traffic = c(60,40,80,30,70,65,50,45,55,68,35,42,58,25,75,85,78,38,82,77,52,28),
  water = c(200,180,220,150,210,230,190,175,205,215,160,170,195,140,225,240,235,165,245,232,198,155),
  energy = c(300,280,320,250,310,330,290,275,305,315,260,270,295,240,325,340,335,265,345,332,298,255)
)

# ---------------- LOGIN ----------------
ui_login <- fluidPage(
  div(style="text-align:center;margin-top:120px;",
      
      h2("🌆 Smart City Login"),
      
      textInput("user", "Username"),
      passwordInput("pass", "Password"),
      
      actionButton("login", "Login", class="btn btn-primary")
  )
)

# ---------------- UI ----------------
ui_dashboard <- dashboardPage(
  
  dashboardHeader(
    title = "🌆 Smart City Dashboard",
    titleWidth = 250
  ),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("AQI", tabName = "aqi", icon = icon("smog")),
      menuItem("Traffic", tabName = "traffic", icon = icon("car")),
      menuItem("Water", tabName = "water", icon = icon("tint")),
      menuItem("Energy", tabName = "energy", icon = icon("bolt")),
      menuItem("Map", tabName = "map", icon = icon("map"))
    ),
    
    br(),
    
    selectInput("area", "Select Area:", choices = data$area),
    
    hr(),
    
    # 🌙 DARK MODE TOGGLE
    actionButton("dark", "🌙 Toggle Dark Mode"),
    
    hr(),
    
    # 📥 DOWNLOAD BUTTONS
    downloadButton("download_csv", "Download CSV"),
    downloadButton("download_pdf", "Download PDF")
  ),
  
  dashboardBody(
    useShinyjs(),
    
    tags$style(HTML("
      .content-wrapper { transition: all 0.5s ease; }
      body.dark-mode {
        background-color: #1e1e2f;
        color: white;
      }
      .dark-mode .box { background-color: #2c2c3e; color: white; }
    ")),
    
    tabItems(
      
      # HOME
      tabItem(tabName = "home",
              fluidRow(
                valueBoxOutput("aqiBox"),
                valueBoxOutput("trafficBox"),
                valueBoxOutput("waterBox"),
                valueBoxOutput("energyBox")
              )
      ),
      
      # AQI
      tabItem(tabName = "aqi",
              box(width = 12, plotlyOutput("aqiPlot"))
      ),
      
      # TRAFFIC
      tabItem(tabName = "traffic",
              box(width = 12, plotlyOutput("trafficPlot"))
      ),
      
      # WATER
      tabItem(tabName = "water",
              box(width = 12, plotlyOutput("waterPlot"))
      ),
      
      # ENERGY
      tabItem(tabName = "energy",
              box(width = 12, plotlyOutput("energyPlot"))
      ),
      
      # MAP
      tabItem(tabName = "map",
              fluidRow(
                box(width = 6, leafletOutput("map")),
                box(width = 6, DTOutput("table"))
              )
      )
    )
  )
)

# ---------------- SERVER ----------------
server <- function(input, output, session) {
  
  # ---------------- LOGIN LOGIC ----------------
  logged_in <- reactiveVal(FALSE)
  
  observeEvent(input$login, {
    if(input$user == "admin" && input$pass == "1234"){
      logged_in(TRUE)
      showNotification("Login Successful", type = "success")
    } else {
      showNotification("Wrong Credentials", type = "error")
    }
  })
  
  if_render <- function(expr){
    renderUI({
      if(logged_in()) expr
      else ui_login
    })
  }
  
  output$ui <- if_render(NULL)
  
  # ---------------- FILTER ----------------
  filtered_data <- reactive({
    data[data$area == input$area, ]
  })
  
  # ---------------- VALUE BOXES ----------------
  output$aqiBox <- renderValueBox({
    df <- filtered_data()
    valueBox(df$AQI, "AQI", color="red", icon=icon("smog"))
  })
  
  output$trafficBox <- renderValueBox({
    df <- filtered_data()
    valueBox(df$traffic, "Traffic", color="yellow", icon=icon("car"))
  })
  
  output$waterBox <- renderValueBox({
    df <- filtered_data()
    valueBox(df$water, "Water", color="blue", icon=icon("tint"))
  })
  
  output$energyBox <- renderValueBox({
    df <- filtered_data()
    valueBox(df$energy, "Energy", color="green", icon=icon("bolt"))
  })
  
  # ---------------- PLOTS ----------------
  create_plot <- function(metric){
    ggplot(data, aes(x=reorder(area, .data[[metric]]),
                     y=.data[[metric]],
                     fill = area == input$area)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_fill_manual(values=c("TRUE"="#FF99C8","FALSE"="#D0F4DE")) +
      theme_minimal()
  }
  
  output$aqiPlot <- renderPlotly({ ggplotly(create_plot("AQI")) })
  output$trafficPlot <- renderPlotly({ ggplotly(create_plot("traffic")) })
  output$waterPlot <- renderPlotly({ ggplotly(create_plot("water")) })
  output$energyPlot <- renderPlotly({ ggplotly(create_plot("energy")) })
  
  # ---------------- MAP ----------------
  output$map <- renderLeaflet({
    leaflet(data) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = 77.5946 + runif(nrow(data), -0.1, 0.1),
        lat = 12.9716 + runif(nrow(data), -0.1, 0.1),
        popup = ~area
      )
  })
  
  output$table <- renderDT({
    filtered_data()
  })
  
  # ---------------- DARK MODE ----------------
  observeEvent(input$dark, {
    runjs("
      document.body.classList.toggle('dark-mode');
    ")
  })
  
  # ---------------- DOWNLOAD CSV ----------------
  output$download_csv <- downloadHandler(
    filename = function() {
      paste("smart_city_data.csv")
    },
    content = function(file) {
      write.csv(data, file, row.names = FALSE)
    }
  )
  
  # ---------------- DOWNLOAD PDF ----------------
  output$download_pdf <- downloadHandler(
    filename = "report.pdf",
    content = function(file) {
      pdf(file)
      print(summary(data))
      dev.off()
    }
  )
}

shinyApp(ui_dashboard, server)