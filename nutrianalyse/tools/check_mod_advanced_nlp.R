# Vérifie le module NLP avancé en isolation.
# Les 5 modes d'analyse sont exercés : sentiment, LDA, nuage de mots,
# fréquence et bigrammes, avec les exports associés.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(advancedNLPUI("nlp"))
ids <- c(
  "nlp-nlp_text_col_ui", "nlp-nlp_analyze", "nlp-nlp_analysis",
  "nlp-nlp_lowercase", "nlp-nlp_remove_punct", "nlp-nlp_remove_stopwords",
  "nlp-nlp_stem", "nlp-nlp_n_topics", "nlp-nlp_sentiment_dist",
  "nlp-nlp_sentiment_timeline", "nlp-nlp_topics_plot", "nlp-nlp_wordcloud",
  "nlp-nlp_freq_plot", "nlp-nlp_ngrams_plot", "nlp-nlp_sentiment_table",
  "nlp-nlp_topics_table", "nlp-nlp_examples_table", "nlp-nlp_dl_sentiment_csv",
  "nlp-nlp_dl_topics_csv", "nlp-nlp_dl_wordfreq", "nlp-nlp_dl_report",
  "nlp-nlp_report"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ADVANCED_NLP_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ADVANCED_NLP_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(11)
d <- data.frame(
  commentaire = c(
    "Les agents sont tres aimables et le service est excellent",
    "Temps d attente trop long et accueil desagreable",
    "La qualite du programme est bonne et utile",
    "Je suis satisfait de la formation recue",
    "Le suivi est insuffisant et difficile d acces",
    "Bonne organisation, personnel disponible et competent",
    "Les beneficiaires sont satisfaits du soutien recu",
    "Manque de communication et delais trop longs",
    "Equipe reactive et informative, tres bon accompagnement",
    "Procedure compliquee et documents difficiles a obtenir",
    "Le personnel repond rapidement aux demandes",
    "Les activites sont pertinentes et bien organisees"
  ),
  stringsAsFactors = FALSE
)

expect_out <- function(output, name, classes = NULL) {
  val <- output[[name]]
  if (is.null(val)) stop("Sortie vide : ", name)
  if (!is.null(classes) && !inherits(val, classes)) {
    stop("Classe inattendue pour ", name, " : ",
         paste(class(val), collapse = "/"))
  }
  invisible(val)
}

ok <- tryCatch({
  shiny::testServer(
    advancedNLPServer,
    args = list(
      data_reactive = shiny::reactive(d),
      lang = shiny::reactive("fr")
    ),
    {
      expect_out(output, "nlp_text_col_ui")
      session$setInputs(
        nlp_text_col = "commentaire",
        nlp_lowercase = TRUE,
        nlp_remove_punct = TRUE,
        nlp_remove_stopwords = TRUE,
        nlp_stem = FALSE,
        nlp_n_topics = 3
      )

      # 1. Sentiments
      session$setInputs(nlp_analysis = "sentiment", nlp_analyze = 1)
      session$flushReact()
      expect_out(output, "nlp_sentiment_dist", "json")
      expect_out(output, "nlp_sentiment_timeline", "json")
      expect_out(output, "nlp_sentiment_table", "json")
      expect_out(output, "nlp_examples_table", "json")
      expect_out(output, "nlp_report")
      p_sent <- expect_out(output, "nlp_dl_sentiment_csv", "character")
      if (!file.exists(p_sent)) stop("Export sentiments absent")
      sent <- utils::read.csv(p_sent, check.names = FALSE)
      if (nrow(sent) != nrow(d)) stop("Export sentiments : ", nrow(sent), " lignes")
      p_rep <- expect_out(output, "nlp_dl_report", "character")
      if (!file.exists(p_rep)) stop("Rapport HTML absent")
      if (!grepl("Rapport d'Analyse NLP", paste(readLines(p_rep, warn = FALSE), collapse = " ")))
        stop("Rapport HTML incomplet")
      cat("sentiment         :", nrow(sent), "textes | rapport HTML OK\n")

      # 2. LDA (stopwords désactivés pour garantir un DTM non vide)
      session$setInputs(
        nlp_analysis = "lda", nlp_remove_stopwords = FALSE,
        nlp_n_topics = 3, nlp_analyze = 2
      )
      session$flushReact()
      expect_out(output, "nlp_topics_plot", "json")
      expect_out(output, "nlp_topics_table", "json")
      p_topics <- expect_out(output, "nlp_dl_topics_csv", "character")
      if (!file.exists(p_topics)) stop("Export topics absent")
      topics <- utils::read.csv(p_topics, check.names = FALSE)
      if (nrow(topics) != nrow(d)) stop("Export topics : ", nrow(topics), " lignes")
      cat("LDA               :", nrow(topics), "documents classés\n")

      # 3. Nuage de mots
      session$setInputs(nlp_analysis = "wordcloud", nlp_analyze = 3)
      session$flushReact()
      expect_out(output, "nlp_wordcloud")
      cat("nuage de mots     : OK\n")

      # 4. Fréquences de mots
      session$setInputs(nlp_analysis = "frequency", nlp_analyze = 4)
      session$flushReact()
      expect_out(output, "nlp_freq_plot", "json")
      p_freq <- expect_out(output, "nlp_dl_wordfreq", "character")
      if (!file.exists(p_freq)) stop("Export fréquences absent")
      freq <- utils::read.csv(p_freq, check.names = FALSE)
      if (nrow(freq) == 0) stop("Export fréquences vide")
      cat("fréquences        :", nrow(freq), "mots\n")

      # 5. Bigrammes
      session$setInputs(nlp_analysis = "ngrams", nlp_analyze = 5)
      session$flushReact()
      expect_out(output, "nlp_ngrams_plot", "json")
      cat("bigrammes         : OK\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_NLP_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) {
  cat("CHECK_MOD_ADVANCED_NLP_OK | 5 modes, 15 sorties\n")
} else {
  quit(status = 1)
}
