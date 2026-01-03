library(shiny)
library(dplyr)
library(stringr)
library(selectr)
library(DT)
library(bslib)
library(tidyr)

# --- 1. THE FULL SCHEDULE ---
# --- COMPLETE SEASON FIXTURES (MW 20 - 38) ---
# Copy and replace your current 'future_schedule' with this block
future_schedule <- data.frame(
  Week = c(
    rep(20, 10), rep(21, 10), rep(22, 10), rep(23, 10), rep(24, 10),
    rep(25, 10), rep(26, 10), rep(27, 10), rep(28, 10), rep(29, 10),
    rep(30, 10), rep(31, 10), rep(32, 10), rep(33, 10), rep(34, 10),
    rep(35, 10), rep(36, 10), rep(37, 10), rep(38, 10)
  ),
  Home = c(
    # MW 20
    "Aston Villa", "Brighton & Hove Albion", "Wolverhampton Wanderers", "Bournemouth", "Leeds United", 
    "Fulham", "Tottenham Hotspur", "Everton", "Newcastle United", "Manchester City",
    # MW 21
    "West Ham United", "Crystal Palace", "Fulham", "Brentford", "Bournemouth", 
    "Manchester City", "Everton", "Burnley", "Newcastle United", "Arsenal",
    # MW 22
    "Manchester United", "Sunderland", "Chelsea", "Liverpool", "Tottenham Hotspur", 
    "Leeds United", "Nottingham Forest", "Wolverhampton Wanderers", "Aston Villa", "Brighton & Hove Albion",
    # MW 23
    "West Ham United", "Fulham", "Burnley", "Manchester City", "Bournemouth", 
    "Crystal Palace", "Arsenal", "Brentford", "Newcastle United", "Everton",
    # MW 24
    "Brighton & Hove Albion", "Leeds United", "Wolverhampton Wanderers", "Chelsea", "Liverpool", 
    "Aston Villa", "Manchester United", "Nottingham Forest", "Tottenham Hotspur", "Sunderland",
    # MW 25
    "Leeds United", "Manchester United", "Arsenal", "Bournemouth", "Burnley", 
    "Fulham", "Wolverhampton Wanderers", "Newcastle United", "Brighton & Hove Albion", "Liverpool",
    # MW 26
    "Chelsea", "Everton", "Tottenham Hotspur", "West Ham United", "Aston Villa", 
    "Crystal Palace", "Manchester City", "Nottingham Forest", "Sunderland", "Brentford",
    # MW 27
    "Manchester City", "Arsenal", "Aston Villa", "Brentford", "Everton", 
    "Newcastle United", "Wolverhampton Wanderers", "Chelsea", "Liverpool", "Manchester United",
    # MW 28
    "Brentford", "Brighton & Hove Albion", "Chelsea", "Crystal Palace", "Liverpool", 
    "Manchester United", "Nottingham Forest", "Tottenham Hotspur", "West Ham United", "Wolverhampton Wanderers",
    # MW 29
    "Bournemouth", "Arsenal", "Aston Villa", "Everton", "Fulham", 
    "Sunderland", "Leeds United", "Manchester City", "Newcastle United", "Brighton & Hove Albion",
    # MW 30
    "Arsenal", "Aston Villa", "Bournemouth", "Everton", "Fulham", 
    "Sunderland", "Manchester City", "Manchester United", "Tottenham Hotspur", "West Ham United",
    # MW 31
    "Brentford", "Brighton & Hove Albion", "Chelsea", "Crystal Palace", "Liverpool", 
    "Manchester City", "Newcastle United", "Nottingham Forest", "Wolverhampton Wanderers", "Sunderland",
    # MW 32
    "Arsenal", "Aston Villa", "Bournemouth", "Everton", "Fulham", 
    "Leeds United", "Manchester City", "Manchester United", "Tottenham Hotspur", "West Ham United",
    # MW 33
    "Brentford", "Brighton & Hove Albion", "Chelsea", "Crystal Palace", "Liverpool", 
    "Manchester City", "Newcastle United", "Nottingham Forest", "Wolverhampton Wanderers", "Burnley",
    # MW 34
    "Arsenal", "Aston Villa", "Bournemouth", "Everton", "Fulham", 
    "Leeds United", "Manchester United", "Tottenham Hotspur", "West Ham United", "Liverpool",
    # MW 35
    "Brentford", "Brighton & Hove Albion", "Chelsea", "Crystal Palace", "Liverpool", 
    "Manchester City", "Newcastle United", "Nottingham Forest", "Wolverhampton Wanderers", "Sunderland",
    # MW 36
    "Arsenal", "Aston Villa", "Bournemouth", "Everton", "Fulham", 
    "Leeds United", "Manchester United", "Tottenham Hotspur", "West Ham United", "Burnley",
    # MW 37
    "Brentford", "Brighton & Hove Albion", "Chelsea", "Crystal Palace", "Liverpool", 
    "Manchester City", "Newcastle United", "Nottingham Forest", "Wolverhampton Wanderers", "Sunderland",
    # MW 38 (Final Day)
    "Arsenal", "Aston Villa", "Bournemouth", "Everton", "Fulham", 
    "Leeds United", "Manchester City", "Manchester United", "Tottenham Hotspur", "West Ham United"
  ),
  Away = c(
    # MW 20
    "Nottingham Forest", "Burnley", "West Ham United", "Arsenal", "Manchester United", 
    "Liverpool", "Sunderland", "Brentford", "Crystal Palace", "Chelsea",
    # MW 21
    "Nottingham Forest", "Aston Villa", "Chelsea", "Sunderland", "Tottenham Hotspur", 
    "Brighton & Hove Albion", "Wolverhampton Wanderers", "Manchester United", "Leeds United", "Liverpool",
    # MW 22
    "Manchester City", "Crystal Palace", "Brentford", "Burnley", "West Ham United", 
    "Fulham", "Arsenal", "Newcastle United", "Everton", "Bournemouth",
    # MW 23
    "Sunderland", "Brighton & Hove Albion", "Tottenham Hotspur", "Wolverhampton Wanderers", "Liverpool", 
    "Chelsea", "Manchester United", "Nottingham Forest", "Aston Villa", "Leeds United",
    # MW 24
    "Everton", "Arsenal", "Bournemouth", "West Ham United", "Newcastle United", 
    "Brentford", "Fulham", "Crystal Palace", "Manchester City", "Burnley",
    # MW 25
    "Nottingham Forest", "Tottenham Hotspur", "Sunderland", "Aston Villa", "West Ham United", 
    "Everton", "Chelsea", "Brentford", "Crystal Palace", "Manchester City",
    # MW 26
    "Leeds United", "Bournemouth", "Newcastle United", "Manchester United", "Brighton & Hove Albion", 
    "Burnley", "Fulham", "Wolverhampton Wanderers", "Liverpool", "Arsenal",
    # MW 27
    "Tottenham Hotspur", "Nottingham Forest", "Bournemouth", "Leeds United", "Sunderland", 
    "Liverpool", "Fulham", "Brighton & Hove Albion", "Newcastle United", "Burnley",
    # MW 28
    "Aston Villa", "Fulham", "Leeds United", "Sunderland", "Manchester City", 
    "Arsenal", "Everton", "Bournemouth", "Newcastle United", "Burnley",
    # MW 29
    "Brentford", "Chelsea", "Liverpool", "West Ham United", "Tottenham Hotspur", 
    "Nottingham Forest", "Newcastle United", "Wolverhampton Wanderers", "Everton", "Manchester United",
    # MW 30
    "Everton", "Brighton & Hove Albion", "Wolverhampton Wanderers", "Newcastle United", "Chelsea", 
    "Bournemouth", "Arsenal", "Sunderland", "Liverpool", "Leeds United",
    # MW 31
    "Manchester United", "Leeds United", "Fulham", "Aston Villa", "Sunderland", 
    "Newcastle United", "Everton", "West Ham United", "Arsenal", "Tottenham Hotspur",
    # MW 32
    "Sunderland", "Leeds United", "Manchester City", "Liverpool", "Brighton & Hove Albion", 
    "Wolverhampton Wanderers", "Chelsea", "Newcastle United", "Arsenal", "Nottingham Forest",
    # MW 33
    "Everton", "Aston Villa", "Arsenal", "Fulham", "Bournemouth", 
    "Tottenham Hotspur", "Leeds United", "Sunderland", "Manchester City", "West Ham United",
    # MW 34
    "Brighton & Hove Albion", "Everton", "Tottenham Hotspur", "Fulham", "Aston Villa", 
    "Manchester City", "Burnley", "Newcastle United", "Sunderland", "Liverpool",
    # MW 35
    "Arsenal", "Manchester United", "Newcastle United", "Tottenham Hotspur", "Leeds United", 
    "Everton", "Sunderland", "Brighton & Hove Albion", "Bournemouth", "Fulham",
    # MW 36
    "Newcastle United", "Tottenham Hotspur", "Sunderland", "Chelsea", "Manchester City", 
    "Brighton & Hove Albion", "Aston Villa", "Leeds United", "Burnley", "Everton",
    # MW 37
    "Leeds United", "Arsenal", "Tottenham Hotspur", "Bournemouth", "Aston Villa", 
    "Manchester City", "Newcastle United", "Everton", "Fulham", "Sunderland",
    # MW 38
    "Newcastle United", "Everton", "Manchester City", "Liverpool", "Chelsea", 
    "Sunderland", "Aston Villa", "Brighton & Hove Albion", "Wolverhampton Wanderers", "Leeds United"
  ), stringsAsFactors = FALSE
)

# --- 2. UI ---
ui <- fluidPage(
  theme = bs_theme(bootswatch = "flatly"),
  titlePanel("LMS Predictor: Dynamic Matchweeks"),
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "1. Upload Kaggle CSV", accept = ".csv"),
      selectInput("week", "2. Select Matchweek", choices = 20:23, selected = 20),
      selectizeInput("used", "3. Teams Already Used", choices = NULL, multiple = TRUE),
      checkboxInput("safe_mode", "Safe Mode (Home Only)", value = FALSE)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Picks", DTOutput("res_table")),
        tabPanel("Upcoming Fixtures", tableOutput("week_summary"))
      )
    )
  )
)

# --- 3. SERVER ---
server <- function(input, output, session) {
  
  # Standardize Function
  stnd <- function(x) {
    x %>% str_replace_all("AFC Bournemouth", "Bournemouth") %>%
      str_replace_all("Man City", "Manchester City") %>%
      str_replace_all("Man Utd", "Manchester United") %>%
      str_replace_all("Spurs", "Tottenham Hotspur") %>%
      str_replace_all("Wolves", "Wolverhampton Wanderers") %>% str_trim()
  }
  
  csv_data <- reactive({
    req(input$file)
    df <- read.csv(input$file$datapath, stringsAsFactors = FALSE)
    colnames(df) <- gsub("\\.", "_", colnames(df))
    df %>% mutate(Team = stnd(Team), Str = Points + (replace_na(as.numeric(Goal_Difference), 0) * 0.5))
  })
  
  observe({
    req(csv_data())
    updateSelectizeInput(session, "used", choices = sort(unique(csv_data()$Team)), server = TRUE)
  })
  
  output$res_table <- renderDT({
    req(csv_data())
    
    # Filter schedule by the selected week
    sched <- future_schedule %>% 
      filter(Week == as.numeric(input$week)) %>%
      mutate(Home = stnd(Home), Away = stnd(Away))
    
    lookup <- csv_data()$Str
    names(lookup) <- csv_data()$Team
    
    sched$H_Str <- lookup[sched$Home]
    sched$A_Str <- lookup[sched$Away]
    
    final <- sched %>%
      filter(!is.na(H_Str) & !is.na(A_Str)) %>%
      mutate(
        H_Win = plogis((H_Str + 3 - A_Str) / 10),
        A_Win = plogis((A_Str - (H_Str + 3)) / 10),
        Best_Pick = ifelse(H_Win > A_Win, Home, Away),
        Win_Prob = round(pmax(H_Win, A_Win) * 100, 1),
        Venue = ifelse(Best_Pick == Home, "Home", "Away")
      ) %>%
      filter(!Best_Pick %in% input$used)
    
    if(input$safe_mode) final <- final %>% filter(Venue == "Home")
    
    final %>% select(Best_Pick, Venue,
                     # Opponent = ifelse(Venue == "Home", Away, Home),
                     Win_Prob) %>%
      arrange(desc(Win_Prob))
  }, options = list(dom = 't', pageLength = 10))
  
  output$week_summary <- renderTable({
    future_schedule %>% filter(Week == as.numeric(input$week))
  })
}

shinyApp(ui, server)