# =============================================================================
# R/mod_selecteur_variables.R
# Module de sélection de variables universel et intelligent
# Utilisable dans tous les modules d'analyse
# =============================================================================

#' UI du sélecteur de variables universel
#' 
#' @param id Namespace Shiny
#' @param label Label du champ
#' @param multiple Permettre la sélection multiple
#' @param types_autorises Types de variables autorisés ("tous", "numerique", "categoriel", "date", "binaire", "identifiant")
#' @param min_select Nombre minimum de sélections requises
#' @param max_select Nombre maximum de sélections autorisées (Inf pour illimité)
#' @param placeholder Texte placeholder
#' @export
mod_selecteur_variables_ui <- function(id, 
                                        label = "Sélectionner des variables",
                                        multiple = TRUE,
                                        types_autorises = c("tous"),
                                        min_select = 0,
                                        max_select = Inf,
                                        placeholder = "Cliquez pour sélectionner...") {
  ns <- shiny::NS(id)
  
  # Construire le texte d'aide
  texte_aide <- construire_texte_aide(types_autorises, min_select, max_select)
  
  shiny::tagList(
    shinyWidgets::pickerInput(
      ns("selection"),
      label = label,
      choices = list("Aucune donnée" = ""),  # Sera mis à jour par le serveur
      multiple = multiple,
      options = shinyWidgets::pickerOptions(
        liveSearch = TRUE,
        actionsBox = multiple,
        title = placeholder,
        header = texte_aide,
        selectedTextFormat = if (multiple) "count > 3" else "values",
        countSelectedText = "{0} variables sélectionnées",
        noneSelectedText = placeholder
      )
    ),
    
    # Indicateur de validation
    shiny::uiOutput(ns("indicateur_validation")),
    
    # Info sur les variables sélectionnées
    shiny::uiOutput(ns("info_selection"))
  )
}

#' Construit le texte d'aide pour le sélecteur
construire_texte_aide <- function(types_autorises, min_select, max_select) {
  parties <- c()
  
  if (!"tous" %in% types_autorises) {
    types_txt <- paste(types_autorises, collapse = ", ")
    parties <- c(parties, paste("Types:", types_txt))
  }
  
  if (min_select > 0) {
    parties <- c(parties, paste("Min:", min_select))
  }
  
  if (is.finite(max_select)) {
    parties <- c(parties, paste("Max:", max_select))
  }
  
  if (length(parties) == 0) {
    return("Sélectionnez une ou plusieurs variables")
  }
  
  paste(parties, collapse = " | ")
}

#' Server du sélecteur de variables universel
#' 
#' @param id Namespace
#' @param metadata_r Reactive - métadonnées du dataset (sortie du data_profiler)
#' @param types_autorises Types de variables autorisés
#' @param min_select Nombre minimum de sélections
#' @param max_select Nombre maximum de sélections
#' @param variables_exclues Variables à exclure de la liste
#' @param selected Variables pré-sélectionnées
#' @return Reactive avec la sélection et son état de validation
#' @export
mod_selecteur_variables_server <- function(id, 
                                           metadata_r,
                                           types_autorises = c("tous"),
                                           min_select = 0,
                                           max_select = Inf,
                                           variables_exclues = shiny::reactive(NULL),
                                           selected = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Variables filtrées selon les types autorisés
    vars_filtrees <- shiny::reactive({
      shiny::req(metadata_r())
      
      meta <- metadata_r()
      vars <- character(0)
      
      if ("tous" %in% types_autorises) {
        vars <- meta$noms_variables
      } else {
        if ("numerique" %in% types_autorises) {
          vars <- c(vars, meta$variables_numeriques)
        }
        if ("categoriel" %in% types_autorises) {
          vars <- c(vars, meta$variables_categorielles)
        }
        if ("binaire" %in% types_autorises) {
          vars <- c(vars, meta$variables_binaires)
        }
        if ("date" %in% types_autorises) {
          vars <- c(vars, meta$variables_date)
        }
        if ("identifiant" %in% types_autorises) {
          vars <- c(vars, meta$variables_identifiant)
        }
      }
      
      # Exclure les variables spécifiées
      exclues <- variables_exclues()
      if (!is.null(exclues)) {
        vars <- setdiff(vars, exclues)
      }
      
      unique(vars)
    })
    
    # Organiser les choix par groupe
    choices_groupees <- shiny::reactive({
      shiny::req(metadata_r())
      
      meta <- metadata_r()
      vars <- vars_filtrees()
      
      if (length(vars) == 0) {
        return(list("Aucune variable disponible" = ""))
      }
      
      # Grouper par type
      groups <- list()
      
      nums <- intersect(meta$variables_numeriques, vars)
      if (length(nums) > 0) {
        groups[["Numériques"]] <- nums
      }
      
      cats <- intersect(meta$variables_categorielles, vars)
      if (length(cats) > 0) {
        groups[["Catégorielles"]] <- cats
      }
      
      bins <- intersect(meta$variables_binaires, vars)
      if (length(bins) > 0) {
        groups[["Binaires"]] <- bins
      }
      
      dates <- intersect(meta$variables_date, vars)
      if (length(dates) > 0) {
        groups[["Dates"]] <- dates
      }
      
      ids <- intersect(meta$variables_identifiant, vars)
      if (length(ids) > 0) {
        groups[["Identifiants"]] <- ids
      }
      
      # Si aucun groupe n'a été créé (types non standards)
      if (length(groups) == 0) {
        groups <- as.list(vars)
        names(groups) <- vars
      }
      
      groups
    })
    
    # Mettre à jour les choix quand les métadonnées changent
    shiny::observeEvent(metadata_r(), sans_erreur(function() {
      choices <- choices_groupees()
      
      # Déterminer la sélection par défaut
      sel <- selected
      if (is.null(sel) && length(unlist(choices)) > 0) {
        all_vars <- unlist(choices)
        all_vars <- all_vars[all_vars != ""]
        if (length(all_vars) > 0) {
          sel <- all_vars[1:min(length(all_vars), if (is.finite(max_select)) max_select else 1)]
        }
      }
      
      shinyWidgets::updatePickerInput(
        session,
        "selection",
        choices = choices,
        selected = sel
      )
    }, contexte = "[SELECTEUR] choix"))
    
    # Validation de la sélection
    validation <- shiny::reactive({
      sel <- input$selection
      
      # Gérer le cas NULL ou vide
      if (is.null(sel) || (is.vector(sel) && length(sel) == 0) || 
          (is.character(sel) && all(sel == ""))) {
        return(list(
          valide = min_select == 0,
          n_selections = 0,
          message = if (min_select > 0) paste("Sélectionnez au moins", min_select, "variable(s)") else NULL
        ))
      }
      
      n_sel <- if (is.vector(sel)) length(sel) else 1
      
      # Vérifier le minimum
      if (n_sel < min_select) {
        return(list(
          valide = FALSE,
          n_selections = n_sel,
          message = paste("Sélectionnez au moins", min_select, "variable(s)")
        ))
      }
      
      # Vérifier le maximum
      if (is.finite(max_select) && n_sel > max_select) {
        return(list(
          valide = FALSE,
          n_selections = n_sel,
          message = paste("Sélectionnez au maximum", max_select, "variable(s)")
        ))
      }
      
      list(
        valide = TRUE,
        n_selections = n_sel,
        message = NULL
      )
    })
    
    # Indicateur visuel de validation

    output$indicateur_validation <- shiny::renderUI({
      val <- validation()
      
      if (!val$valide) {
        shiny::div(
          class = "text-danger small",
          shiny::icon("exclamation-circle"), " ", val$message
        )
      } else if (val$n_selections > 0) {
        shiny::div(
          class = "text-success small",
          shiny::icon("check-circle"), " ",
          val$n_selections, " variable(s) sélectionnée(s)"
        )
      }
    })
    
    # Info détaillée sur la sélection
    output$info_selection <- shiny::renderUI({
      sel <- input$selection
      shiny::req(sel)
      shiny::req(metadata_r())
      
      meta <- metadata_r()
      
      # Créer un résumé pour chaque variable sélectionnée
      infos <- lapply(sel, function(var) {
        type <- meta$types_variables[var]
        shiny::tags$span(
          class = "badge badge-info mr-1 mb-1",
          style = "font-size: 0.8em;",
          var, " ",
          shiny::tags$span(class = "text-muted", paste0("(", type, ")"))
        )
      })
      
      shiny::div(
        style = "margin-top: 5px;",
        do.call(shiny::tagList, infos)
      )
    })
    
    # Retourner la sélection et son état
    shiny::reactive({
      list(
        variables = input$selection,
        valide = validation()$valide,
        n_selections = validation()$n_selections,
        message_validation = validation()$message
      )
    })

  })
}

# =============================================================================
# VERSION SIMPLIFIÉE - Sélecteur unique (une seule variable)
# =============================================================================

#' UI du sélecteur de variable unique
#' @export
mod_selecteur_variable_unique_ui <- function(id, 
                                              label = "Sélectionner une variable",
                                              types_autorises = c("tous"),
                                              placeholder = "Choisir une variable...") {
  mod_selecteur_variables_ui(
    id = id,
    label = label,
    multiple = FALSE,
    types_autorises = types_autorises,
    min_select = 0,
    max_select = 1,
    placeholder = placeholder
  )
}

#' Server du sélecteur de variable unique
#' @export
mod_selecteur_variable_unique_server <- function(id, 
                                                  metadata_r,
                                                  types_autorises = c("tous"),
                                                  variables_exclues = shiny::reactive(NULL),
                                                  selected = NULL) {
  mod_selecteur_variables_server(
    id = id,
    metadata_r = metadata_r,
    types_autorises = types_autorises,
    min_select = 0,
    max_select = 1,
    variables_exclues = variables_exclues,
    selected = selected
  )
}

# =============================================================================
# COMPOSANT AVANCÉ - Sélecteur avec prévisualisation
# =============================================================================

#' UI du sélecteur avancé avec prévisualisation
#' @export
mod_selecteur_avance_ui <- function(id,
                                     label = "Sélectionner des variables",
                                     multiple = TRUE,
                                     types_autorises = c("tous")) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    mod_selecteur_variables_ui(
      ns("selecteur"),
      label = label,
      multiple = multiple,
      types_autorises = types_autorises
    ),
    
    # Bouton pour voir la distribution
    shiny::actionButton(
      ns("btn_voir_dist"),
      shiny::tagList(shiny::icon("chart-bar"), " Voir la distribution"),
      class = "btn-outline-info btn-sm btn-block mt-2"
    ),
    
    # Modal de prévisualisation
    shiny::uiOutput(ns("modal_preview"))
  )
}

#' Server du sélecteur avancé
#' @export
mod_selecteur_avance_server <- function(id,
                                        data_r,
                                        metadata_r,
                                        types_autorises = c("tous")) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Utiliser le sélecteur de base
    selection <- mod_selecteur_variables_server(
      "selecteur",
      metadata_r = metadata_r,
      types_autorises = types_autorises
    )
    
    # Afficher la distribution dans un modal
    shiny::observeEvent(input$btn_voir_dist, sans_erreur(function() {
      shiny::req(selection()$variables)
      
      var <- selection()$variables[1]
      
      shiny::showModal(shiny::modalDialog(
        title = paste("Distribution de", var),
        size = "l",
        
        shiny::plotOutput(ns("plot_dist")),
        
        shiny::hr(),
        
        shiny::h5("Statistiques"),
        shiny::tableOutput(ns("table_stats")),
        
        footer = shiny::modalButton("Fermer")
      ))
    }, session, titre = "Distribution impossible", contexte = "[SELECTEUR] distribution"))
    
    output$plot_dist <- shiny::renderPlot({
      shiny::req(selection()$variables)
      shiny::req(data_r())
      
      var <- selection()$variables[1]
      x <- data_r()[[var]]
      
      if (is.numeric(x)) {
        hist(x, main = paste("Distribution de", var), xlab = var, col = "steelblue")
      } else {
        barplot(table(x), main = paste("Distribution de", var), xlab = var, col = "steelblue")
      }
    })
    
    output$table_stats <- shiny::renderTable({
      shiny::req(selection()$variables)
      shiny::req(data_r())
      
      var <- selection()$variables[1]
      x <- data_r()[[var]]
      
      if (is.numeric(x)) {
        data.frame(
          Statistique = c("N", "Moyenne", "Médiane", "Écart-type", "Min", "Max", "% NA"),
          Valeur = c(
            length(x),
            round(mean(x, na.rm = TRUE), 3),
            round(median(x, na.rm = TRUE), 3),
            round(sd(x, na.rm = TRUE), 3),
            round(min(x, na.rm = TRUE), 3),
            round(max(x, na.rm = TRUE), 3),
            paste0(round(sum(is.na(x)) / length(x) * 100, 1), "%")
          )
        )
      } else {
        tbl <- table(x, useNA = "always")
        data.frame(
          Categorie = names(tbl),
          Effectif = as.vector(tbl),
          Pourcentage = paste0(round(as.vector(tbl) / sum(tbl) * 100, 1), "%")
        )
      }
    })
    
    # Retourner la sélection
    return(selection)
  })
}
