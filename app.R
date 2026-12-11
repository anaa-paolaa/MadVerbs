## Version 2.0 - Rshiny app to practice malagasy!

# Load packages ----------------------------------------------------------------

library(shiny)
library(dplyr)
library(bslib)
library(shinyWidgets)
library(shinyjs) 

# Load data --------------------------------------------------------------------

verbs  <- read.csv("data/Verbes_Malagasy_300_final.csv")
all_verbs <- sort(unique(verbs$Verbe))
l_theme <- bs_theme( version = 5,
                     bootswatch = "brite",
                     bg = "#FFFFFF",
                     fg = "#111827",
                     primary = "#00E676",
                     secondary = "#FFCC00",
                     success = "#00C853",
                     danger = "#D50000",
                     base_font = font_google("Rubik"),
                     )

# Function to calculate score
calc_score <- function(user_ans, correct_ans) {
    u <- trimws(tolower(as.character(user_ans)))
    c <- trimws(tolower(as.character(correct_ans)))
    
    if (is.na(u) || u == "") return(0)
    if (u == c) return(100)
    
    dist <- adist(u, c)[1, 1]
    max_len <- max(nchar(u), nchar(c))
    score <- round(max(0, (1 - dist / max_len) * 100))
    return(score)
}


# Dictionary of texts : for lang ---------------------------------------------------------
i18n <- list(
  title        = c(Français = "MadVerbs : Défi des verbes", English = "MadVerbs: Verb Challenge"),
  language     = c(Français = "Langue :", English = "Language:"),
  game_mode    = c(Français = "Mode de jeu :", English = "Game mode:"),
  mode_write   = c(Français = "Écrire", English = "Write"),
  mode_mc      = c(Français = "Choix multiple", English = "Multiple choice"),
  mode_trans   = c(Français = "Traduire", English = "Translate"),
  to_learn     = c(Français = "Pour apprendre :", English = "To learn:"),
  how_many     = c(Français = "Combien de verbes ?", English = "How many verbs?"),
  start        = c(Français = "Commencer", English = "Start"),
  configure    = c(Français = "Configure ta partie et clique sur Commencer !",
                   English  = "Configure your game and press Start!"),
  oops_mode    = c(Français = "OOPS ! Choisis un mode de jeu", English = "OOPS! Select a game mode"),
  oops_form    = c(Français = "OOPS ! Choisis une forme grammaticale", English = "OOPS! Select a verb form"),
  no_verbs     = c(Français = "Aucun verbe n'a ces formes", English = "No verbs have these forms"),
  game_over    = c(Français = "🏆 Partie terminée !", English = "🏆 Game Over!"),
  avg_score    = c(Français = "Score moyen :", English = "Average score:"),
  verb         = c(Français = "Verbe", English = "Verb"),
  write_verb   = c(Français = "Écris le verbe en malgache", English = "Write the verb in Malagasy"),
  write_form   = c(Français = "Écris la forme :", English = "Write the form:"),
  placeholder  = c(Français = "Ta réponse ici", English = "Your answer here"),
  check        = c(Français = "✅ Vérifier", English = "✅ Check"),
  your_answer  = c(Français = "Ta réponse :", English = "Your answer:"),
  right_answer = c(Français = "Réponse correcte :", English = "Correct answer:"),
  accuracy     = c(Français = "Précision", English = "Accuracy"),
  next_q       = c(Français = "➡️ Suivant", English = "➡️ Next"),
  see_final    = c(Français = "🏁 Voir le résultat final", English = "🏁 See final score"),
  correct      = c(Français = "✅ Correct !", English = "✅ Correct!"),
  incorrect    = c(Français = "❌ Incorrect !", English = "❌ Incorrect!"),
  base_verb    = c(Français = "Verbe de base :", English = "Base verb:"),
  q_translate = c(
    Français = "Ce verbe est à la forme (%s). Quel est le sens du verbe de base ?",
    English = "This verb is in the (%s) form. What is the meaning of the base verb?"
  ),
  q_choose_verb = c(Français = "Choisis le verbe malgache", English = "Choose the Malagasy verb"),
  q_choose_form = c(Français = "Choisis la bonne forme :", English = "Choose the correct form:"),
  intro_title = c(Français = "Bienvenue sur MadVerbs !", English = "Welcome to MadVerbs!"),
  intro_text  = c(
    Français = "Les verbes malgaches sont célèbres pour donner mal à la tête : racine, actif, passif, relatif, impératif… 🤯 Ce jeu est né d'une liste de <b>300 verbes malgaches</b> pour que tu t'entraînes sans souffrir, en t'amusant !",
    English  = "Malagasy verbs are famous for giving people headaches: root, active, passive, relative, imperative… 🤯 This game was built from a list of <b>300 Malagasy verbs</b> so you can practice without the pain, and have fun!"
  ),
  intro_howto = c(Français = "Comment jouer ?", English = "How to play?"),
  intro_step1 = c(Français = "Choisis un ou plusieurs modes de jeu.", English = "Pick one or more game modes."),
  intro_step2 = c(Français = "Choisis les formes que tu veux travailler.", English = "Choose the forms you want to practice."),
  intro_step3 = c(Français = "Règle le nombre de verbes et appuie sur Commencer !", English = "Set the number of verbs and press Start!"),
  footer       = c(
    Français = "Créé par Ana Valladares · Commentaires : <a href='mailto:anapaodares@gmail.com'>anapaodares@gmail.com</a><br>Liste de verbes réalisée et aimablement fournie par Sergio Castro, et révisée par la professeure de malgache Nina Alexia Rabeson.<br>MadVerbs © 2026",
    English  = "Created by Ana Valladares · Feedback: <a href='mailto:anapaodares@gmail.com'>anapaodares@gmail.com</a><br>Verb list kindly provided by Sergio Castro and reviewed by Malagasy teacher Nina Alexia Rabeson.<br>MadVerbs © 2026"
  )
)

form_labels <- list(
  Français = c(
    "Verbe" = "Actif", "Impératif.actif" = "Impératif", "Racine" = "Racine",
    "Passif" = "Passif", "Impératif.passif" = "Impératif passif",
    "Passif.en.conjugaison...moi.." = "Passif (moi)", "Relatif" = "Relatif",
    "La.personne" = "Personne", "Substantif.relatif" = "Substantif relatif"
  ),
  English = c(
    "Verbe" = "Active", "Impératif.actif" = "Imperative", "Racine" = "Root",
    "Passif" = "Passive", "Impératif.passif" = "Passive imperative",
    "Passif.en.conjugaison...moi.." = "Passive (me)", "Relatif" = "Relative",
    "La.personne" = "Person", "Substantif.relatif" = "Relative noun"
  )
)

# Function to avoid the verbs with -
is_valid <- function(x) {
  x <- trimws(as.character(x))
  !is.na(x) & !grepl("^[-–—]*$", x)
}

# Define UI --------------------------------------------------------------------
ui <- fluidPage(
    theme= l_theme,
    useShinyjs(),     
    tags$head(
        tags$style(HTML("
      .game-card {
        border: 3px solid #111827;
        border-radius: 15px;
        padding: 25px;
        box-shadow: 5px 5px 0px #111827;
        background-color: #FFFDF7;
      }
      .btn { border: 2px solid #111827 !important; font-weight: bold; }
      .mc-btn { 
        margin-bottom: 10px; 
        font-size: 1.1em; 
        text-align: left;
        padding: 12px 20px;
      }
      .app-footer {
        margin-top: 40px;
        padding: 15px;
        text-align: center;
        font-size: 0.9em;
        color: #4B5563;
        border-top: 2px solid #E5E7EB;
      }
    "))
    ),
    
    # Application title
    div(class = "text-center mt-3", uiOutput("app_title")),
    br(),
  
    # Sidebar with a multiple choice buttons
    fluidRow(
      # Juego / bienvenida: primero en celular, a la derecha en computador
      div(class = "col-12 col-md-8 order-1 order-md-2",
          uiOutput("game_area")),
      
      # Opciones: segundo en celular, a la izquierda en computador
      div(id = "sidebar_wrap", class = "col-12 col-md-4 order-2 order-md-1",
          wellPanel(
            selectInput(
              "lang", "Langue / Language:",
              choices  = c("Français slvp" = "Français", "English pls" = "English"),
              selected = "Français"
            ),
            uiOutput("sidebar_ui")
          ))
    ),
    
    uiOutput("app_footer")
)

# Define server ----------------------------------------------------------------
server <- function(input, output, session) {
  
  tr <- function(key) i18n[[key]][[input$lang]]
  
  # Etiqueta de la forma en el idioma actual
  form_label_of <- function(col) form_labels[[input$lang]][[col]]
  
  # --- UI dinámica ------------------------------------------------------------
  output$app_title <- renderUI(h2(paste("🇲🇬", tr("title"))))
  
  output$app_footer <- renderUI(
    tags$footer(class = "app-footer", HTML(tr("footer")))
  )
  
  output$sidebar_ui <- renderUI({
    lbl <- form_labels[[input$lang]]
    tagList(
      checkboxGroupInput(
        "game_mode", tr("game_mode"),
        choices = setNames(c("write", "mc", "translate"),
                           c(tr("mode_write"), tr("mode_mc"), tr("mode_trans"))),
        selected = isolate(input$game_mode),
        inline = TRUE
      ),
      checkboxGroupInput(
        "practice", tr("to_learn"),
        choices = setNames(names(lbl), unname(lbl)),
        selected = isolate(input$practice)
      ),
      sliderInput("n_verbs", tr("how_many"),
                  min = 2, max = 30,
                  value = isolate(input$n_verbs) %||% 5),
      actionButton("start_btn", tr("start"), class = "btn-primary w-100 btn-lg")
    )
  })
  
  # --- Estado del juego -------------------------------------------------------
  game <- reactiveValues(
    active = FALSE, finished = FALSE, questions = NULL,
    current_idx = 1, scores = numeric(0), answered = FALSE,
    last_score = 0, last_user_ans = "", last_correct = "",
    mc_options = character(0)
  )
  
  # Bloquear el selector de idioma durante la partida
  observe({
    if (game$active) shinyjs::disable("lang") else shinyjs::enable("lang")
  })
  
  # --- Lógica -----------------------------------------------------------------
  generate_mc_options <- function(col_name, correct_val) {
    pool <- unique(verbs[[col_name]])
    pool <- pool[is_valid(pool) & pool != correct_val]
    distractors <- sample(pool, min(3, length(pool)))
    sample(c(correct_val, distractors))
  }
  
  start_new_game <- function() {
    req(input$game_mode, input$practice)
    lang <- input$lang
    
    valid_forms <- lapply(seq_len(nrow(verbs)), function(r) {
      input$practice[sapply(input$practice, function(f) is_valid(verbs[[f]][r]))]
    })
    
    has_tr <- is_valid(verbs[[lang]])
    keep <- which(lengths(valid_forms) > 0 & has_tr)
    
    if (length(keep) == 0) {
      showNotification(tr("no_verbs"), type = "warning")
      return()
    }
    
    pick <- sample(keep, min(input$n_verbs, length(keep)))
    sampled_verbs <- verbs[pick, ]
    
    chosen_forms <- vapply(pick, function(r) {
      f <- valid_forms[[r]]
      f[sample.int(length(f), 1)]
    }, character(1))
    chosen_modes <- sample(input$game_mode, length(pick), replace = TRUE)
    
    conjugated_words <- mapply(
      function(r, c) as.character(sampled_verbs[r, c]),
      seq_len(nrow(sampled_verbs)), chosen_forms, USE.NAMES = FALSE
    )
    translation <- as.character(sampled_verbs[[lang]])
    
    is_base <- chosen_forms == "Verbe" & chosen_modes != "translate"
    
    prompt_words <- ifelse(
      chosen_modes == "translate", conjugated_words,
      ifelse(is_base, translation, sampled_verbs$Verbe)
    )
    target_cols <- ifelse(chosen_modes == "translate", lang, chosen_forms)
    
    correct_answers <- mapply(
      function(r, c) as.character(sampled_verbs[r, c]),
      seq_len(nrow(sampled_verbs)), target_cols, USE.NAMES = FALSE
    )
    
    q_list <- data.frame(
      Prompt_Word    = prompt_words,
      Base_Verbe     = sampled_verbs$Verbe,
      Traduction     = translation,
      Form_Col       = chosen_forms,
      Target_Col     = target_cols,
      Mode           = chosen_modes,
      Is_Base        = is_base,
      Correct_Answer = correct_answers,
      stringsAsFactors = FALSE
    )
    
    game$questions   <- q_list
    game$current_idx <- 1
    game$scores      <- numeric(0)
    game$answered    <- FALSE
    game$finished    <- FALSE
    game$active      <- TRUE
    
    if (q_list$Mode[1] %in% c("mc", "translate")) {
      game$mc_options <- generate_mc_options(q_list$Target_Col[1], q_list$Correct_Answer[1])
    }
  }
  
  observeEvent(input$start_btn, {
    if (length(input$game_mode) == 0) {
      showNotification(tr("oops_mode"), type = "warning"); return()
    }
    if (length(input$practice) == 0) {
      showNotification(tr("oops_form"), type = "warning"); return()
    }
    start_new_game()
  })
  
  # Evaluación: modo escribir
  observeEvent(input$check_write_btn, {
    req(game$active, !game$answered)
    q  <- game$questions[game$current_idx, ]
    sc <- calc_score(input$user_answer, q$Correct_Answer)
    game$last_score    <- sc
    game$last_user_ans <- input$user_answer
    game$last_correct  <- q$Correct_Answer
    game$scores        <- c(game$scores, sc)
    game$answered      <- TRUE
  })
  
  # Evaluación: mc y translate (sin observe() envolvente, no hace falta)
  lapply(1:4, function(i) {
    observeEvent(input[[paste0("mc_btn_", i)]], {
      req(game$active, !game$answered)
      q      <- game$questions[game$current_idx, ]
      picked <- game$mc_options[i]
      sc     <- if (trimws(picked) == trimws(q$Correct_Answer)) 100 else 0
      game$last_score    <- sc
      game$last_user_ans <- picked
      game$last_correct  <- q$Correct_Answer
      game$scores        <- c(game$scores, sc)
      game$answered      <- TRUE
    }, ignoreInit = TRUE)
  })
  
  # Siguiente pregunta
  observeEvent(input$next_btn, {
    if (game$current_idx < nrow(game$questions)) {
      next_idx <- game$current_idx + 1
      game$current_idx <- next_idx
      game$answered <- FALSE
      q_next <- game$questions[next_idx, ]
      if (q_next$Mode %in% c("mc", "translate")) {
        game$mc_options <- generate_mc_options(q_next$Target_Col, q_next$Correct_Answer)
      }
    } else {
      game$finished <- TRUE
      game$active   <- FALSE
    }
  })
  
  # --- Renderizado ------------------------------------------------------------
  output$game_area <- renderUI({
    
    if (!game$active && !game$finished) {
      return(div(
        class = "game-card",
        h3(tr("intro_title")),
        p(HTML(tr("intro_text"))),
        h5(tr("intro_howto")),
        tags$ol(
          tags$li(tr("intro_step1")),
          tags$li(tr("intro_step2")),
          tags$li(tr("intro_step3"))
        ),
        p(strong("Mazotoa! 🎉"), style = "font-size: 1.4em; text-align: center; margin-top: 20px;")
      ))
    }
    
    if (game$finished) {
      avg_score  <- round(mean(game$scores), 1)
      bar_status <- if (avg_score >= 80) "success" else if (avg_score >= 50) "warning" else "danger"
      return(div(
        class = "game-card text-center",
        h2(tr("game_over")),
        h4(paste(tr("avg_score"), paste0(avg_score, "%"))),
        br(),
        progressBar(id = "final_bar", value = avg_score, total = 100,
                    status = bar_status, display_pct = TRUE, striped = TRUE),
        br()
      ))
    }
    
    q       <- game$questions[game$current_idx, ]
    total_q <- nrow(game$questions)
    form_label <- form_label_of(q$Form_Col)
    is_last <- game$current_idx >= total_q
    
    mode_badge <- switch(q$Mode,
                         write = tr("mode_write"), mc = tr("mode_mc"), translate = tr("mode_trans"))
    
    next_label <- if (is_last) tr("see_final") else tr("next_q")
    
    div(
      class = "game-card",
      div(
        style = "display: flex; justify-content: space-between; align-items: center;",
        span(class = "badge bg-dark", paste(tr("verb"), game$current_idx, "/", total_q)),
        span(class = "badge bg-info text-dark", mode_badge),
        span(class = "badge bg-warning text-dark", form_label)
      ),
      hr(),
      
      h2(q$Prompt_Word, style = "font-weight: bold; color: #111827;"),
      
      if (q$Mode != "translate" && !q$Is_Base) {
        p(em(paste0("(", q$Traduction, ")")), style = "color: #555; font-size: 1.1em;")
      },
      
      br(),
      if (!game$answered) {
        if (q$Mode == "write") {
          tagList(
            textInput(
              "user_answer",
              label = if (q$Is_Base) tr("write_verb") else paste(tr("write_form"), form_label),
              placeholder = tr("placeholder"),
              width = "100%"
            ),
            actionButton("check_write_btn", tr("check"), class = "btn-primary btn-lg")
          )
        } else {
          prompt_text <- if (q$Mode == "translate") {
            sprintf(tr("q_translate"), form_label)
          } else if (q$Is_Base) {
            tr("q_choose_verb")
          } else {
            paste(tr("q_choose_form"), form_label)
          }
          tagList(
            p(strong(prompt_text)),
            lapply(seq_along(game$mc_options), function(i) {
              actionButton(
                inputId = paste0("mc_btn_", i),
                label   = paste0(LETTERS[i], ".  ", game$mc_options[i]),
                class   = "btn-outline-dark w-100 mc-btn"
              )
            })
          )
        }
      } else {
        if (q$Mode == "write") {
          bar_col <- if (game$last_score >= 80) "success" else if (game$last_score >= 50) "warning" else "danger"
          tagList(
            p(strong(tr("your_answer")), game$last_user_ans),
            p(strong(tr("right_answer")),
              span(game$last_correct, style = "color: #00C853; font-weight: bold; font-size: 1.2em;")),
            progressBar(id = "round_bar", value = game$last_score, total = 100,
                        status = bar_col, display_pct = TRUE, title = tr("accuracy")),
            br(),
            actionButton("next_btn", next_label, class = "btn-secondary btn-lg")
          )
        } else {
          is_right  <- game$last_score == 100
          box_bg    <- if (is_right) "#D4EDDA" else "#F8D7DA"
          title_msg <- if (is_right) tr("correct") else tr("incorrect")
          tagList(
            div(
              class = "feedback-box",
              style = paste0("background-color:", box_bg, ";"),
              h4(title_msg, style = "margin-top: 0; font-weight: bold;"),
              p(strong(tr("your_answer")), game$last_user_ans, style = "margin-bottom: 5px;"),
              if (!is_right) {
                p(strong(tr("right_answer")),
                  span(game$last_correct, style = "font-weight: bold;"),
                  style = "margin-bottom: 5px;")
              },
              if (q$Mode == "translate" && q$Form_Col != "Verbe") {
                p(em(paste(tr("base_verb"), q$Base_Verbe)),
                  style = "margin-bottom: 0; color: #333;")
              }
            ),
            actionButton("next_btn", next_label, class = "btn-secondary btn-lg")
          )
        }
      }
    )
  })
}

# Create the Shiny app object --------------------------------------------------
shinyApp(ui = ui, server = server)
