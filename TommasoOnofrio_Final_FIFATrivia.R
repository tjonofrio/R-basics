#Final Project :FIFA 22 trivia game Tommaso Onofrio

#Goal: Build a Shiny trivia game whose questions are written
# automatically from real FIFA 22 player data. 

# Installing packagaes 

install.packages(c("shiny", "dplyr", "ggplot2", "plotly", "stringr", "bslib"))

#Library 

library(shiny)     # the game app (used in class)
library(dplyr)     # data cleaning
library(ggplot2)   # charts
library(plotly)    # NEW: interactive charts with hover info
library(stringr)   # NEW: cleaning text (positions, names)
library(bslib)     # NEW: modern theme and layout for the Shiny app

#Loading My Data
data_path <- "~/Desktop/R basics/FIFA22 PLayers.csv"

fifa_raw <- read.csv(data_path, encoding = "UTF-8") #learned the hard way ethnic players have odd spellings in their name. This fixes it

dim(fifa_raw)   # rows and columns

# Make sure every column we need is in the file
needed_cols <- c("short_name", "long_name", "age", "overall", "potential",
                 "value_eur", "wage_eur", "club_name", "nationality_name",
                 "player_positions", "preferred_foot", "pace", "shooting",
                 "passing", "dribbling", "defending", "physic")

missing_cols <- setdiff(needed_cols, names(fifa_raw))
if (length(missing_cols) > 0) {
  stop("These columns are missing: ", paste(missing_cols, collapse = ", "))
}

#cleaning the Data 

fifa <- fifa_raw %>%
  select(all_of(needed_cols)) %>%
  mutate(
    short_name    = str_squish(short_name),                     # NEW: stringr
    long_name     = str_squish(long_name),
    club_name     = str_squish(club_name),
    main_position = str_extract(player_positions, "^[A-Z]+"),  # first listed position
    position_group = case_when(
      main_position == "GK" ~ "Goalkeeper",
      main_position %in% c("CB", "LB", "RB", "LWB", "RWB") ~ "Defender",
      main_position %in% c("CDM", "CM", "CAM", "LM", "RM") ~ "Midfielder",
      TRUE ~ "Forward"
    ),
    value_m = value_eur / 1e6                                   # value in millions of euros
  ) %>%
  filter(!is.na(value_eur), value_eur > 0,                      # drop players with no value
         !is.na(club_name), club_name != "")                    # drop free agents

dim(fifa)
str(fifa)

#Grouping players by playstyle

skill_cols <- c("pace", "shooting", "passing", "dribbling", "defending", "physic")

# Outfield players rated 72+ (goalkeepers have no outfield stats)
cluster_data <- fifa %>%
  filter(position_group != "Goalkeeper", overall >= 72) %>%
  filter(if_all(all_of(skill_cols), ~ !is.na(.x)))

nrow(cluster_data)

# Scale so every skill counts equally
skills_scaled <- scale(cluster_data[, skill_cols])

# Elbow plot to choose the number of clusters
set.seed(445)
wss <- sapply(1:8, function(k) kmeans(skills_scaled, centers = k, nstart = 25)$tot.withinss)
plot(1:8, wss, 
     type = "b", pch = 19,
     xlab = "Number of clusters (k)", 
     ylab = "Total within-cluster sum of squares",
     main = "Elbow Plot for Choosing k")

set.seed(445)
km <- kmeans(skills_scaled, centers = 4, nstart = 25)
km$size

name_clusters <- function(centers, style_names) {
  labels <- character(nrow(centers))
  used <- character(0)
  pick_order <- order(apply(centers, 1, max), decreasing = TRUE)
  for (i in pick_order) {
    ranked <- names(sort(centers[i, ], decreasing = TRUE))
    pick <- ranked[!ranked %in% used][1]
    labels[i] <- unname(style_names[pick])
    used <- c(used, pick)
  }
  labels
}

style_names <- c(pace = "Speedy", shooting = "Finisher", passing = "Playmaker",
                 dribbling = "Dribbler", defending = "Defensive", physic = "Powerhouse")

cluster_labels <- name_clusters(km$centers, style_names)
cluster_data$playstyle <- cluster_labels[km$cluster]

cluster_data %>%
  group_by(playstyle) %>%
  summarise(players = n(), across(all_of(skill_cols), ~ round(mean(.x), 1)))

#Building the shiny app (trivia game) 

#Goal: Harder levels use bigger player pools, so less famous players show up
get_pool <- function(data, difficulty) {
  min_rating <- switch(difficulty, Easy = 82, Medium = 78, Hard = 72)
  filter(data, overall >= min_rating)
}

# Correct answer + 3 random wrong answers, shuffled
make_choices <- function(correct, options) {
  wrong <- sample(setdiff(unique(options), correct), 3)
  sample(c(correct, wrong))
}

# Pick 4 players who all have different values for a stat (no ties)
pick_four <- function(pool, stat) {
  pool <- pool[!is.na(pool[[stat]]), ]
  repeat {
    p <- pool[sample(nrow(pool), 4), ]
    if (n_distinct(p[[stat]]) == 4 && n_distinct(p$short_name) == 4) return(p)
  }
}

format_stat <- function(x, stat) {
  if (stat == "value_eur") paste0("€", round(x / 1e6, 1), "M") else as.character(x)
}

# Question type 1: club
q_club <- function(pool) {
  p <- pool[sample(nrow(pool), 1), ]
  list(text    = paste0("Which club did ", p$short_name, " play for in FIFA 22?"),
       choices = make_choices(p$club_name, pool$club_name),
       answer  = p$club_name,
       fact    = paste0(p$short_name, " was rated ", p$overall, " overall."))
}

# Question type 2: country
q_nation <- function(pool) {
  p <- pool[sample(nrow(pool), 1), ]
  list(text    = paste0("Which country does ", p$short_name, " represent?"),
       choices = make_choices(p$nationality_name, pool$nationality_name),
       answer  = p$nationality_name,
       fact    = paste0(p$short_name, " played for ", p$club_name, "."))
}

# Question types 3-6: "Who had the highest ___?"
q_top_stat <- function(pool, stat, question_text, stat_label) {
  p <- pick_four(pool, stat)
  best <- p[which.max(p[[stat]]), ]
  list(text    = question_text,
       choices = sample(p$short_name),
       answer  = best$short_name,
       fact    = paste0(best$short_name, " had ", stat_label, " of ",
                        format_stat(best[[stat]], stat), "."))
}

# Question type 7: position
q_position <- function(pool) {
  p <- pool[sample(nrow(pool), 1), ]
  list(text    = paste0("What position does ", p$short_name, " mainly play?"),
       choices = sample(c("Goalkeeper", "Defender", "Midfielder", "Forward")),
       answer  = p$position_group,
       fact    = paste0(p$short_name, "'s listed positions: ", p$player_positions, "."))
}

# Question type 8: playstyle (uses the k-means results)
q_style <- function(pool, clustered) {
  options <- filter(clustered, long_name %in% pool$long_name)
  if (nrow(options) == 0) return(q_club(pool))
  p <- options[sample(nrow(options), 1), ]
  list(text    = paste0("k-means model sorted players into playstyles. ",
                        "Which playstyle is ", p$short_name, "?"),
       choices = sample(unique(clustered$playstyle)),
       answer  = p$playstyle,
       fact    = paste0(p$short_name, ": pace ", p$pace, ", shooting ", p$shooting,
                        ", passing ", p$passing, ", defending ", p$defending, "."))
}

# Pick a random question type and build the question
make_question <- function(pool, clustered) {
  type <- sample(c("club", "nation", "rating", "value", "pace",
                   "shooting", "position", "style"), 1)
  switch(type,
         club     = q_club(pool),
         nation   = q_nation(pool),
         rating   = q_top_stat(pool, "overall",   "Who had the HIGHEST overall rating in FIFA 22?", "an overall rating"),
         value    = q_top_stat(pool, "value_eur", "Who had the HIGHEST market value in FIFA 22?",   "a value"),
         pace     = q_top_stat(pool, "pace",      "Who was the FASTEST player (highest pace)?",     "a pace rating"),
         shooting = q_top_stat(pool, "shooting",  "Who was the best SHOOTER (highest shooting)?",   "a shooting rating"),
         position = q_position(pool),
         style    = q_style(pool, clustered)
  )
}

# Test the generator in the console before building the app
print_question <- function(q) {
  cat("\nQ:", q$text, "\n")
  for (i in seq_along(q$choices)) cat("  ", LETTERS[i], ") ", q$choices[i], "\n", sep = "")
  cat("  Answer:", q$answer, "\n")
}

set.seed(10)
for (i in 1:3) print_question(make_question(get_pool(fifa, "Easy"), cluster_data))



# 7. Leaderboard 

leaderboard_file <- "fifa_trivia_leaderboard.csv"

load_leaderboard <- function(path) {
  if (file.exists(path)) {
    read.csv(path, stringsAsFactors = FALSE)
  } else {
    data.frame(Player = character(), Score = numeric(),
               Difficulty = character(), Date = character())
  }
}


# 8. The Shiny app

n_questions <- 10
time_limit  <- 15   # seconds per question

ui <- page_navbar(
  title = "FIFA 22 Trivia Challenge",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "royalblue"),
  
  nav_panel("Play",
            layout_sidebar(
              sidebar = sidebar(
                textInput("player_name", "Your name"),
                selectInput("difficulty", "Difficulty", choices = c("Easy", "Medium", "Hard")),
                actionButton("start", "Start new game", class = "btn-primary"),
                p("10 questions, 15 seconds each.")
              ),
              layout_columns(
                value_box(title = "Score",     value = textOutput("score_text")),
                value_box(title = "Time left", value = textOutput("timer_text"))
              ),
              card(
                card_header(textOutput("progress_text")),
                uiOutput("question_ui"),
                actionButton("submit", "Lock in answer", class = "btn-success"),
                h5(textOutput("feedback_text"))
              )
            )
  ),
  
  nav_panel("Leaderboard",
            card(card_header("Top 10 Scores"), tableOutput("leaderboard_table"))
  ),
  
  nav_panel("Explore the Data",
            layout_sidebar(
              sidebar = sidebar(
                selectInput("x_stat", "Compare market value against:",
                            choices = c("overall", "potential", "age", "pace", "shooting",
                                        "passing", "dribbling", "defending", "physic"))
              ),
              card(plotlyOutput("explore_plot", height = "550px"))
            )
  )
)

server <- function(input, output, session) {
  
  # Everything the game needs to remember
  state <- reactiveValues(running = FALSE, q_num = 0, score = 0,
                          time_left = time_limit, question = NULL, feedback = "")
  
  leaderboard <- reactiveVal(load_leaderboard(leaderboard_file))
  
  # Go to the next question, or end the game and save the score
  next_question <- function() {
    if (state$q_num == n_questions) {
      state$running <- FALSE
      name <- ifelse(str_squish(input$player_name) == "", "Anonymous", input$player_name)
      new_row <- data.frame(Player = name, Score = state$score,
                            Difficulty = input$difficulty, Date = as.character(Sys.Date()))
      updated <- rbind(leaderboard(), new_row)
      leaderboard(updated)
      write.csv(updated, leaderboard_file, row.names = FALSE)
    } else {
      state$q_num <- state$q_num + 1
      state$question <- make_question(get_pool(fifa, input$difficulty), cluster_data)
      state$time_left <- time_limit
    }
  }
  
  # Start button: reset and show question 1
  observeEvent(input$start, {
    state$running <- TRUE
    state$q_num <- 0
    state$score <- 0
    state$feedback <- ""
    next_question()
  })
  
  # Answer button: check the answer, then move on
  observeEvent(input$submit, {
    req(state$running, input$answer %in% state$question$choices)
    if (input$answer == state$question$answer) {
      state$score <- state$score + 1
      state$feedback <- paste("Correct!", state$question$fact)
    } else {
      state$feedback <- paste0("Wrong. The answer was ", state$question$answer, ".")
    }
    next_question()
  })
  
  # NEW: countdown timer - this code reruns every second
  observe({
    invalidateLater(1000)
    isolate({
      if (state$running) {
        state$time_left <- state$time_left - 1
        if (state$time_left == 0) {
          state$feedback <- paste0("Time's up! The answer was ", state$question$answer, ".")
          next_question()
        }
      }
    })
  })
  
  # What shows on screen
  output$score_text    <- renderText(state$score)
  output$timer_text    <- renderText(state$time_left)
  output$progress_text <- renderText(paste("Question", state$q_num, "of", n_questions))
  output$feedback_text <- renderText(state$feedback)
  
  output$question_ui <- renderUI({
    if (!state$running && state$q_num == n_questions) {
      return(h4(paste0("Game over! You got ", state$score, "/", n_questions, ".")))
    }
    if (!state$running) {
      return(h4("Enter your name, pick a difficulty and press Start."))
    }
    tagList(
      h4(state$question$text),
      radioButtons("answer", NULL, choices = state$question$choices, selected = character(0))
    )
  })
  
  output$leaderboard_table <- renderTable({
    leaderboard() %>% arrange(desc(Score)) %>% head(10)
  })
  
  output$explore_plot <- renderPlotly({
    p <- ggplot(filter(fifa, overall >= 70),
                aes(x = .data[[input$x_stat]], 
                    y = value_m, 
                    color = position_group,
                    text = paste0(short_name, "<br>", club_name))) +
      geom_point(alpha = 0.6) +
      labs(x = input$x_stat, 
           y = "Value (millions of €)",
           color = "Position") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
}

runApp(shinyApp(ui, server))