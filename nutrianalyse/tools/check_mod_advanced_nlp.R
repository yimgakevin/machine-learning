# Vérifie le module NLP avancé en isolation avec des commentaires synthétiques.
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
  "nlp-nlp_topics_table", "nlp-nlp_examples_table", "nlp-nlp_dl_sentiment_csv"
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
    "Manque de communication et delais trop longs"
  ),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    advancedNLPServer,
    args = list(
      data_reactive = shiny::reactive(d),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        nlp_text_col = "commentaire",
        nlp_analysis = "sentiment",
        nlp_lowercase = TRUE,
        nlp_remove_punct = TRUE,
        nlp_remove_stopwords = TRUE,
        nlp_stem = FALSE,
        nlp_n_topics = 3,
        nlp_analyze = 1
      )
      session$flushReact()
      cat("nlp_sentiment_dist  :", class(output$nlp_sentiment_dist)[1], "\n")
      cat("nlp_sentiment_table :", class(output$nlp_sentiment_table)[1], "\n")
      cat("nlp_examples_table  :", class(output$nlp_examples_table)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_NLP_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ADVANCED_NLP_OK\n") else quit(status = 1)
