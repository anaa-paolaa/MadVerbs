## Version 2.0 - Rshiny app to practice malagasy!

# Load packages ----------------------------------------------------------------

library(shiny)
library(dplyr)
library(bslib)
library(shinyWidgets)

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

# Define UI --------------------------------------------------------------------
ui <- fluidPage(
    theme= l_theme,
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
    div(class = "text-center mt-3",
        titlePanel("🇲🇬MadVerbs: Défi des verbes / Verb Challenge")),
    br(),
    # Sidebar with a multiple choice buttons
    sidebarLayout(
        sidebarPanel(
            selectInput(
                inputId = "lang",
                label = "Language:",
                choices = c(
                    "English, please" = "English",
                    "Français, slvp" = "Français"
                ),
                selected = "Français"
            ),
            
            checkboxGroupInput(
                inputId = "game_mode",
                label = "Mode de jeu / Game mode :",
                choices = c(
                    "Écrire / Write" = "write",
                    "Choix multiple / Multiple option" = "mc",
                    "Traduire / Translate" = "translate"
                ),
                inline = TRUE,
            ),
            
            checkboxGroupInput(
                inputId = "practice",
                label = "Pour apprendre / To learn :",
                choices = c(
                    "Actif / Active" = "Verbe",
                    "Impératif / Imperatif" = "Impératif.actif",
                    "Racine / Root" = "Racine",
                    "Passif / Passive" = "Passif",
                    "Impérative passif / Imperatif passive" = "Impératif.passif",
                    "Passif sur moi / Passive for I" = "Passif.en.conjugaison...moi..",
                    "Relatif / Relative" = "Relatif",
                    "Personne / Person" = "La.personne",
                    "Susbtantif relatif" = "Substantif.relatif"
                )
            ),
            
            sliderInput(
                inputId = "n_verbs",
                label = "Combien des verbes? / How many verbs? :",
                min = 2, max = 30,
                value = 5
            ),
            
            actionButton(
                inputId = "start_btn",
                label = "Commencer / Start",
                class = "btn-primary w-100 btn-lg"
            )
        ),

        # Show table
        mainPanel(
            uiOutput("game_area")
        )
    ),
    tags$footer(
        class = "app-footer",
        HTML(
            "Créé par Ana Valladares · Commentaires : <a href='mailto:anapaodares@gmail.com'>anapaodares@gmail.com</a><br>
        Liste de verbes réalisée et aimablement fournie par Sergio Castro, et révisée par la professeure de malgache Nina Alexia Rabeson.<br>
        MadVerbs © 2026")
    )
)





# Define server ----------------------------------------------------------------
server <- function(input, output, session) {
    
    game <- reactiveValues(
        active = FALSE,
        finished = FALSE,
        questions = NULL,
        current_idx = 1,
        scores = numeric(0),
        answered = FALSE,
        last_score = 0,
        last_user_ans = "",
        last_correct = "",
        mc_options = character(0)
    )
    
    col_labels <- c(
        "Verbe" =  "Actif / Active",
        "Impératif.actif" = "Impératif / Imperatif",
        "Racine" = "Racine / Root",
        "Passif" = "Passif / Passive",
        "Impératif.passif" = "Impérative passif / Imperatif passive",
        "Passif.en.conjugaison...moi.." = "Passif sur moi / Passive for I",
        "Relatif" = "Relatif / Relative",
        "La.personne" = "Personne / Person",
        "Substantif.relatif" = "Substantif relatif"
    )
    
    # Multiple option
    generate_mc_options <- function(col_name, correct_val) {
        pool <- unique(verbs[[col_name]])
        pool <- pool[is_valid(pool) & pool != correct_val]
        distractors <- sample(pool, min(3, length(pool)))
        sample(c(correct_val, distractors))
    }
    
    start_new_game <- function() {
        req(input$game_mode, input$practice)
        
        valid_forms <- lapply(seq_len(nrow(verbs)), function(r) {
            input$practice[sapply(input$practice, function(f) is_valid(verbs[[f]][r]))]
        })
        
        has_tr <- is_valid(verbs[[input$lang]])
        keep <- which(lengths(valid_forms) > 0 & has_tr)
        
        if (length(keep) == 0) {
            showNotification("Aucun verbe n'a ces formes / No verbs have these forms", type = "warning")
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
            seq_len(nrow(sampled_verbs)),
            chosen_forms,
            USE.NAMES = FALSE
        )
        translation <- as.character(sampled_verbs[[input$lang]])
        
        # Mode write/mc: pregunta = traducción, respuesta = verbo
        is_base <- chosen_forms == "Verbe" & chosen_modes != "translate"
        
        prompt_words <- ifelse(
            chosen_modes == "translate", conjugated_words,
            ifelse(is_base, translation, sampled_verbs$Verbe)
        )
        target_cols <- ifelse(chosen_modes == "translate", input$lang, chosen_forms)
        
        correct_answers <- mapply(
            function(r, c) as.character(sampled_verbs[r, c]),
            seq_len(nrow(sampled_verbs)),
            target_cols,
            USE.NAMES = FALSE
        )
        
        q_list <- data.frame(
            Prompt_Word = prompt_words,
            Base_Verbe = sampled_verbs$Verbe,
            Traduction = translation,
            Form_Col = chosen_forms,
            Form_Label = unname(col_labels[chosen_forms]),
            Target_Col = target_cols,
            Mode = chosen_modes,
            Is_Base = is_base,
            Correct_Answer = correct_answers,
            stringsAsFactors = FALSE
        )
        
        game$questions <- q_list
        game$current_idx <- 1
        game$scores <- numeric(0)
        game$answered <- FALSE
        game$finished <- FALSE
        game$active <- TRUE
        
        if (q_list$Mode[1] %in% c("mc", "translate")) {
            game$mc_options <- generate_mc_options(q_list$Target_Col[1], q_list$Correct_Answer[1])
        }
    }
    
    observeEvent(input$start_btn, {
        if (is.null(input$game_mode) || length(input$game_mode) == 0) {
            showNotification("OOPS! Choisis  un mode de jeu / Select a game mode", type = "warning")
            return()
        }
        if (is.null(input$practice) || length(input$practice) == 0) {
            showNotification("OOPS! Choisis une forme grammaticale / Select a verb form", type = "warning")
            return()
        }
        start_new_game()
    })
    
    # Evaluation - Mode Writing
    observeEvent(input$check_write_btn, {
        req(game$active, !game$answered)
        q <- game$questions[game$current_idx, ]
        
        sc <- calc_score(input$user_answer, q$Correct_Answer)
        game$last_score <- sc
        game$last_user_ans <- input$user_answer
        game$last_correct <- q$Correct_Answer
        game$scores <- c(game$scores, sc)
        game$answered <- TRUE
    })
    
    # To avoid the verbs with -
    is_valid <- function(x) {
        x <- trimws(as.character(x))
        !is.na(x) & !grepl("^[-–—]*$", x)
    }
    
    # Evaluation - The other 2 game modes
    observe({
        lapply(1:4, function(i) {
            observeEvent(input[[paste0("mc_btn_", i)]], {
                req(game$active, !game$answered)
                q <- game$questions[game$current_idx, ]
                picked <- game$mc_options[i]
                
                sc <- if (trimws(picked) == trimws(q$Correct_Answer)) 100 else 0
                game$last_score <- sc
                game$last_user_ans <- picked
                game$last_correct <- q$Correct_Answer
                game$scores <- c(game$scores, sc)
                game$answered <- TRUE
            }, ignoreInit = TRUE)
        })
    })
    
    # Next question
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
            game$active <- FALSE
        }
    })
    
    
    # Rendering
    output$game_area <- renderUI({
        
        if (!game$active && !game$finished) {
            return(div(
                class = "game-card text-center",
                h3("Configure ta partie et click Commencer! / Configure your game and push Start!")
            ))
        }
        
        if (game$finished) {
            avg_score <- round(mean(game$scores), 1)
            bar_status <- if (avg_score >= 80) "success" else if (avg_score >= 50) "warning" else "danger"
            
            return(div(
                class = "game-card text-center",
                h2("🏆 Partie terminée ! / Game Over!"),
                h4(paste0("Score moyen / Average score : ", avg_score, "%")),
                br(),
                progressBar(
                    id = "final_bar",
                    value = avg_score,
                    total = 100,
                    status = bar_status,
                    display_pct = TRUE,
                    striped = TRUE
                ),
                br()
            ))
        }
        
        q <- game$questions[game$current_idx, ]
        total_q <- nrow(game$questions)
        
        mode_badge <- switch(
            q$Mode,
            "write" = "Écrire",
            "mc" = "Choix multiple",
            "translate" = "Traduire"
        )
        
        div(
            class = "game-card",
            div(
                style = "display: flex; justify-content: space-between; align-items: center;",
                span(class = "badge bg-dark", paste("Verbe", game$current_idx, "/", total_q)),
                span(class = "badge bg-info text-dark", mode_badge),
                span(class = "badge bg-warning text-dark", q$Form_Label)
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
                        textInput("user_answer", label = if (q$Is_Base) {
                            "Écris le verbe en malgache / Write the verb in Malagasy"
                        } else {
                            paste("Écris la forme / Write in the conjugation :", q$Form_Label)
                        },
                        placeholder = "Ta réponse ici / Here your answer ",
                        width = "100%"),
                        actionButton("check_write_btn", "✅ Vérifier / Check", class = "btn-primary btn-lg")
                    )
                } else {
                    prompt_text <- if (q$Mode == "translate") {
                        paste0("Que signifie cette forme / What does it means this conjugation in (", q$Form_Label, ") en ", input$lang, " ?")
                    } else if (q$Is_Base) {
                        "Choisis le verbe malgache / Choose the Malagasy verb"
                    } else {
                        paste("Choisis la bonne forme / Choose the good conjugation :", q$Form_Label)
                    }
                    tagList(
                        p(strong(prompt_text)),
                        lapply(seq_along(game$mc_options), function(i) {
                            actionButton(
                                inputId = paste0("mc_btn_", i),
                                label = paste0(LETTERS[i], ".  ", game$mc_options[i]),
                                class = "btn-outline-dark w-100 mc-btn"
                            )
                        })
                    )
                }
            } else {
                if (q$Mode == "write") {
                    bar_col <- if (game$last_score >= 80) "success" else if (game$last_score >= 50) "warning" else "danger"
                    tagList(
                        p(strong("Ta réponse : "), game$last_user_ans),
                        p(strong("Réponse correcte : "), span(game$last_correct, style = "color: #00C853; font-weight: bold; font-size: 1.2em;")),
                        progressBar(
                            id = "round_bar",
                            value = game$last_score,
                            total = 100,
                            status = bar_col,
                            display_pct = TRUE,
                            title = "Précision / Accuracy"
                        ),
                        br(),
                        actionButton(
                            "next_btn",
                            label = if (game$current_idx < total_q) "➡️ Suivant / Next" else "🏁 Voir le résultat final",
                            class = "btn-secondary btn-lg"
                        )
                    )
                } else {
                    is_right <- game$last_score == 100
                    box_bg <- if (is_right) "#D4EDDA" else "#F8D7DA"
                    title_msg <- if (is_right) "✅ Correct ! / Correct!" else "❌ Incorrect !"
                    tagList(
                        div(
                            class = "feedback-box",
                            style = paste0("background-color:", box_bg, ";"),
                            h4(title_msg, style = "margin-top: 0; font-weight: bold;"),
                            p(strong("Ta réponse / Your answer: "), game$last_user_ans, style = "margin-bottom: 5px;"),
                            if (!is_right) {
                                p(strong("Réponse correcte / Right answer : "), span(game$last_correct, style = "font-weight: bold;"), style = "margin-bottom: 5px;")
                            },
                            # Si era modo traducir de una forma derivada, mostrar también cuál era el verbo base
                            if (q$Mode == "translate" && q$Form_Col != "Verbe") {
                                p(em(paste0("Verbe de base / Base verb : ", q$Base_Verbe)), style = "margin-bottom: 0; color: #333;")
                            }
                        ),
                        actionButton(
                            "next_btn",
                            label = if (game$current_idx < total_q) "Suivant / Next" else "🏁 Voir le résultat final / See final score",
                            class = "btn-secondary btn-lg"
                        )
                    )
                }
            }
        )
    })
}


# Create the Shiny app object --------------------------------------------------
shinyApp(ui = ui, server = server)
