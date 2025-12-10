library(shiny)

# UI
ui <- fluidPage(
  titlePanel("🎮 Chameleon Game 🦎"),
  sidebarLayout(
    sidebarPanel(
      h3("🎯 Player Setup"),
      textInput("player_name", "Enter Player Name:"),
      actionButton("add_player", "➕ Add Player", class = "btn-success"),
      actionButton("remove_player", "➖ Remove Last Player", class = "btn-danger"),
      br(), br(),
      h4("📋 Current Players"),
      verbatimTextOutput("players_list"),
      hr(),
      h3("📁 Game Setup"),
      fileInput("csv_file", "📂 Upload CSV File", accept = ".csv"),
      verbatimTextOutput("csv_info"),
      verbatimTextOutput("words_list"),
      br(),
      actionButton("start_game", "🚀 Start Game", class = "btn-warning")
    ),
    mainPanel(
      h3("🎮 Game Information"),
      uiOutput("game_ui")
    )
  )
)

# Server
server <- function(input, output, session) {
  # Reactive values
  players <- reactiveVal(character(0))
  words <- reactiveVal(character(0))
  secret_word <- reactiveVal(NULL)
  chameleon_index <- reactiveVal(NULL)
  current_player_index <- reactiveVal(1)
  
  # Display current players
  output$players_list <- renderText({
    pl <- players()
    if (length(pl) == 0) {
      "No players added yet."
    } else {
      paste(seq_along(pl), pl, sep = ": ", collapse = "\n")
    }
  })
  
  # Handle CSV upload
  observeEvent(input$csv_file, {
    req(input$csv_file)
    df <- tryCatch(read.csv(input$csv_file$datapath, header = FALSE, stringsAsFactors = FALSE),
                   error = function(e) NULL)
    if (is.null(df)) {
      showModal(modalDialog(title = "Error", "Failed to read CSV file!"))
      return()
    }
    loaded_words <- unlist(df)
    loaded_words <- trimws(loaded_words)
    loaded_words <- loaded_words[loaded_words != ""]
    if (length(loaded_words) < 2) {
      showModal(modalDialog(title = "Error", "CSV must contain at least 2 words."))
      return()
    }
    words(loaded_words)
  })
  
  # CSV info display
  output$csv_info <- renderText({
    if (length(words()) == 0) {
      "❌ No CSV file loaded"
    } else {
      paste0("✅ Loaded CSV with ", length(words()), " words")
    }
  })
  
  output$words_list <- renderText({
    ws <- words()
    if (length(ws) == 0) {
      "No words loaded."
    } else {
      display <- head(ws, 15)
      paste(paste0("• ", display), collapse = "\n")
    }
  })
  
  # Add player
  observeEvent(input$add_player, {
    name <- trimws(input$player_name)
    if (name == "") {
      showModal(modalDialog(title = "Error", "Please enter a player name."))
      return()
    }
    pl <- players()
    if (name %in% pl) {
      showModal(modalDialog(title = "Error", paste("Player", name, "already exists.")))
      return()
    }
    players(c(pl, name))
    updateTextInput(session, "player_name", value = "")
  })
  
  # Remove last player
  observeEvent(input$remove_player, {
    pl <- players()
    if (length(pl) == 0) return()
    removed <- tail(pl, 1)
    players(head(pl, -1))
    showModal(modalDialog(title = "Removed", paste("Player", removed, "removed!")))
  })
  
  # Start game
  observeEvent(input$start_game, {
    pl <- players()
    ws <- words()
    if (length(pl) < 3) {
      showModal(modalDialog(title = "Error", "At least 3 players required."))
      return()
    }
    if (length(ws) < 2) {
      showModal(modalDialog(title = "Error", "No words loaded."))
      return()
    }
    
    secret_word(sample(ws, 1))
    chameleon_index(sample(seq_along(pl), 1))
    current_player_index(1)
    
    show_player_role()
  })
  
  # Function to show role modal for each player
  show_player_role <- function() {
    idx <- current_player_index()
    pl <- players()
    if (idx > length(pl)) return() # All players done
    
    player <- pl[idx]
    
    showModal(modalDialog(
      title = paste("Player:", player),
      "Click the button below to reveal your role",
      footer = tagList(
        actionButton("reveal_role", "🎭 Reveal My Role"),
        actionButton("next_player", "Next Player →", class = "btn-primary", disabled = TRUE)
      ),
      easyClose = FALSE
    ))
  }
  
  # Handle role reveal
  observeEvent(input$reveal_role, {
    removeModal()
    idx <- current_player_index()
    pl <- players()
    is_chameleon <- idx == chameleon_index()
    player <- pl[idx]
    
    msg <- if (is_chameleon) {
      paste0("🦎 You are the CHAMELEON!\nTry to blend in without knowing the secret word!")
    } else {
      paste0("✅ You are NOT the chameleon!\nSecret word: '", secret_word(), "'")
    }
    
    showModal(modalDialog(
      title = paste("Player:", player),
      msg,
      footer = tagList(
        actionButton("next_player2", "Next Player →", class = "btn-success")
      ),
      easyClose = FALSE
    ))
  })
  
  # Move to next player
  observeEvent(input$next_player2, {
    removeModal()
    current_player_index(current_player_index() + 1)
    show_player_role()
  })
  
  # Render game UI
  output$game_ui <- renderUI({
    req(secret_word())
    
    # After all players have seen roles, show words
    if (current_player_index() > length(players())) {
      ws <- words()
      tagList(
        h4("📜 All Possible Words"),
        verbatimTextOutput("all_words")
      )
    } else {
      tagList(
        h4("Roles will be revealed to each player individually.")
      )
    }
  })
  
  output$all_words <- renderText({
    ws <- words()
    paste(paste0("• ", ws), collapse = "\n")
  })
}

# Run app
shinyApp(ui = ui, server = server)
