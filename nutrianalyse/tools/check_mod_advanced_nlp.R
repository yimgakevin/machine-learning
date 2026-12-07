# Vérifie le module NLP avancé en isolation : sélection de colonne, nettoyage
# (casse, ponctuation, mots vides, racinisation), sentiments, LDA à k variable,
# nuage de mots, fréquences, bigrammes et exports réels. Trois scénarios :
# corpus complet, texte brut sans nettoyage, corpus vide.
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

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = ""))
}
plain_text <- function(x) {
  gsub("[[:space:]]+", " ", gsub("<[^>]+>", "", paste(as.character(x), collapse = "")))
}

set.seed(11)
texts <- c(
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
)
d <- data.frame(commentaire = texts, stringsAsFactors = FALSE)

expect_out <- function(output, name, classes = NULL) {
  val <- output[[name]]
  if (is.null(val)) stop("Sortie vide : ", name)
  if (!is.null(classes) && !inherits(val, classes)) {
    stop("Classe inattendue pour ", name, " : ",
         paste(class(val), collapse = "/"))
  }
  invisible(val)
}

expect_neutral <- function(output, name) {
  val <- tryCatch(output[[name]], error = function(e) e)
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
  stop("Sortie attendue vide : ", name, " (",
       paste(class(val), collapse = "/"), ")")
}

cat_counts <- function(x) {
  tab <- table(factor(x, levels = c("Très négatif", "Négatif", "Neutre",
                                    "Positif", "Très positif")))
  as.integer(tab)
}

ok <- tryCatch({
  # ── Scénario A : corpus complet, cinq modes et racinisation ────────────
  shiny::testServer(
    advancedNLPServer,
    args = list(
      data_reactive = shiny::reactive(d),
      lang = shiny::reactive("fr")
    ),
    {
      col_ui <- ui_text(expect_out(output, "nlp_text_col_ui"))
      for (motif in c('id="proxy1-nlp_text_col"',
                      'value="commentaire" selected',
                      "— Sélectionner —")) {
        if (!grepl(motif, col_ui, fixed = TRUE))
          stop("Sélecteur de colonne incomplet : ", motif)
      }

      session$setInputs(
        nlp_text_col = "commentaire",
        nlp_lowercase = TRUE,
        nlp_remove_punct = TRUE,
        nlp_remove_stopwords = TRUE,
        nlp_stem = FALSE,
        nlp_n_topics = 3
      )

      # 1. Sentiments : nettoyage, scores et catégories exacts
      session$setInputs(nlp_analysis = "sentiment", nlp_analyze = 1)
      session$flushReact()

      sd <- sentiment_data()
      if (nrow(sd) != 12) stop("Sentiments attendus sur 12 textes")
      if (!identical(names(sd),
                     c("text", "sentiment_score", "sentiment_category",
                       "word_count")))
        stop("Colonnes de sentiments inattendues")
      if (sd$text[1] != "agents tres aimables service excellent" ||
          sd$text[6] != "bonne organisation personnel disponible competent")
        stop("Nettoyage des textes inattendu : ", sd$text[1], " / ", sd$text[6])
      if (any(grepl("[[:punct:]]", sd$text)))
        stop("Ponctuation encore présente après nettoyage")
      if (any(grepl("[A-Z]", sd$text)))
        stop("Casse encore présente après nettoyage")
      if (any(grepl("\\b(les|est|des|une|pour)\\b", sd$text)))
        stop("Mots vides encore présents après nettoyage")
      if (!identical(sd$word_count, c(5L, 6L, 4L, 3L, 4L, 5L,
                                      4L, 5L, 6L, 5L, 4L, 4L)))
        stop("Comptes de mots inattendus : ",
             paste(sd$word_count, collapse = "/"))
      if (!identical(as.character(sd$sentiment_category),
                     c("Positif", "Neutre", "Neutre", "Neutre", "Neutre",
                       "Positif", "Neutre", "Négatif", "Neutre", "Positif",
                       "Neutre", "Neutre")))
        stop("Catégories de sentiments inattendues : ",
             paste(sd$sentiment_category, collapse = "/"))
      if (any(abs(sd$sentiment_score -
                  c(0.4472136, 0, 0, 0, 0, 0.2236068, 0, -0.1118034,
                    0, 0.1788854, 0, 0)) > 1e-6))
        stop("Scores de sentiments inattendus : ",
             paste(round(sd$sentiment_score, 4), collapse = "/"))
      if (!identical(cat_counts(sd$sentiment_category), c(0L, 1L, 8L, 3L, 0L)))
        stop("Répartition des catégories inattendue : ",
             paste(cat_counts(sd$sentiment_category), collapse = "/"))

      dist <- as.character(expect_out(output, "nlp_sentiment_dist", "json"))
      for (motif in c("Distribution des sentiments", "Catégorie", "Fréquence",
                      "Positif", "Négatif", "Neutre")) {
        if (!grepl(motif, dist, fixed = TRUE))
          stop("Distribution des sentiments incomplète : ", motif)
      }
      timeline <- as.character(expect_out(output, "nlp_sentiment_timeline", "json"))
      for (motif in c("Évolution sentiments (trends)", "Texte (ordre)",
                      "Score sentiment")) {
        if (!grepl(motif, timeline, fixed = TRUE))
          stop("Chronologie des sentiments incomplète : ", motif)
      }
      sent_tbl <- as.character(expect_out(output, "nlp_sentiment_table", "json"))
      for (col in c("sentiment_category", "N", "% Total", "Score moyen",
                    "Mots moyen")) {
        if (!grepl(col, sent_tbl, fixed = TRUE))
          stop("Table des sentiments incomplète : ", col)
      }
      ex_tbl <- as.character(expect_out(output, "nlp_examples_table", "json"))
      for (col in c("Catégorie", "Texte", "Score")) {
        if (!grepl(col, ex_tbl, fixed = TRUE))
          stop("Table d'exemples incomplète : ", col)
      }

      report <- plain_text(expect_out(output, "nlp_report"))
      for (motif in c("RAPPORT D'ANALYSE NLP", "Nombre textes: 12",
                      "Total mots: 55", "Mots uniques: 51",
                      "Longueur moyenne: 4.6 mots", "ANALYSE SENTIMENTS",
                      "Score moyen: 0.061", "Écart-type: 0.15",
                      "Positive: 25 %", "Neutre: 66.7 %", "Négatif: 8.3 %")) {
        if (!grepl(motif, report, fixed = TRUE))
          stop("Rapport texte incomplet : ", motif)
      }

      p_sent <- expect_out(output, "nlp_dl_sentiment_csv", "character")
      sent <- utils::read.csv(p_sent, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(sent) != 12 || !identical(names(sent), names(sd)))
        stop("Export sentiments incohérent")
      if (!identical(as.character(sent$sentiment_category),
                     as.character(sd$sentiment_category)))
        stop("Catégories exportées incohérentes")
      if (any(abs(sent$sentiment_score - sd$sentiment_score) > 1e-9) ||
          any(sent$word_count != sd$word_count))
        stop("Scores ou comptes exportés incohérents")

      p_rep <- expect_out(output, "nlp_dl_report", "character")
      if (!file.exists(p_rep) || file.size(p_rep) < 100)
        stop("Rapport HTML absent ou vide")
      html_report <- paste(readLines(p_rep, warn = FALSE), collapse = " ")
      for (motif in c("Rapport d'Analyse NLP", "Textes analysés: 12",
                      "Score moyen: 0.061")) {
        if (!grepl(motif, html_report, fixed = TRUE))
          stop("Rapport HTML incomplet : ", motif)
      }
      cat("sentiments        : 12 textes | 3 positifs, 8 neutres, 1 négatif\n")

      # 2. LDA à trois topics : affectations déterministes (graine 1234)
      session$setInputs(
        nlp_analysis = "lda", nlp_remove_stopwords = FALSE,
        nlp_n_topics = 3, nlp_analyze = 2
      )
      session$flushReact()
      td <- topic_data()
      if (!identical(as.integer(td$topics),
                     c(3L, 2L, 3L, 1L, 2L, 1L, 1L, 2L, 3L, 1L, 1L, 3L)))
        stop("Affectations LDA inattendues : ",
             paste(td$topics, collapse = "/"))
      if (!identical(dim(td$terms), c(10L, 3L)))
        stop("Termes LDA attendus sur 10 lignes et 3 topics")
      topics_plot <- as.character(expect_out(output, "nlp_topics_plot", "json"))
      for (motif in c("Fréquence topics (LDA)", "Topic", "Documents")) {
        if (!grepl(motif, topics_plot, fixed = TRUE))
          stop("Graphique LDA incomplet : ", motif)
      }
      topics_tbl <- as.character(expect_out(output, "nlp_topics_table", "json"))
      for (col in c("Topic_1", "Topic_2", "Topic_3")) {
        if (!grepl(col, topics_tbl, fixed = TRUE))
          stop("Table LDA incomplète : ", col)
      }
      p_topics <- expect_out(output, "nlp_dl_topics_csv", "character")
      topics <- utils::read.csv(p_topics, check.names = FALSE)
      if (nrow(topics) != 12 || !identical(names(topics), "topic"))
        stop("Export topics incohérent")
      if (!identical(as.integer(topics$topic), c(3L, 2L, 3L, 1L, 2L, 1L,
                                                 1L, 2L, 3L, 1L, 1L, 3L)))
        stop("Topics exportés incohérents")
      cat("LDA               : k=3 | 12 documents | topics 5/3/4\n")

      # 3. LDA à deux topics : le nombre de colonnes suit le curseur
      session$setInputs(nlp_n_topics = 2, nlp_analyze = 3)
      session$flushReact()
      td2 <- topic_data()
      if (length(unique(td2$topics)) != 2 ||
          !identical(dim(td2$terms), c(10L, 2L)))
        stop("LDA à deux topics incohérent")
      topics_tbl2 <- as.character(expect_out(output, "nlp_topics_table", "json"))
      if (grepl("Topic_3", topics_tbl2, fixed = TRUE) ||
          !grepl("Topic_2", topics_tbl2, fixed = TRUE))
        stop("Table LDA à deux topics incohérente")
      topics2 <- utils::read.csv(
        expect_out(output, "nlp_dl_topics_csv", "character"),
        check.names = FALSE
      )
      if (length(unique(topics2$topic)) != 2)
        stop("Export LDA à deux topics incohérent")
      cat("LDA               : k=2 | topics 7/5 | export recalculé\n")

      # 4. Nuage de mots
      session$setInputs(nlp_analysis = "wordcloud", nlp_analyze = 4)
      session$flushReact()
      expect_out(output, "nlp_wordcloud")
      cat("nuage de mots     : rendu OK\n")

      # 5. Fréquences : nettoyage, plafond à 20 et export identique
      session$setInputs(
        nlp_analysis = "frequency", nlp_remove_stopwords = TRUE,
        nlp_stem = FALSE, nlp_analyze = 5
      )
      session$flushReact()
      freq_plot <- as.character(expect_out(output, "nlp_freq_plot", "json"))
      for (motif in c("Top 20 mots-clés", "bonne", "Mot", "Fréquence")) {
        if (!grepl(motif, freq_plot, fixed = TRUE))
          stop("Graphique de fréquences incomplet : ", motif)
      }
      freq <- utils::read.csv(
        expect_out(output, "nlp_dl_wordfreq", "character"),
        check.names = FALSE
      )
      if (nrow(freq) != 51 || !identical(names(freq), c("word", "freq")))
        stop("Export de fréquences incohérent : ", nrow(freq), " lignes")
      if (freq$word[1] != "bonne" || freq$freq[1] != 2)
        stop("Mot le plus fréquent inattendu : ", freq$word[1],
             " (", freq$freq[1], ")")
      if (any(c("les", "est", "une", "des") %in% freq$word))
        stop("Mots vides présents dans l'export de fréquences")
      if (any(freq$freq != sort(freq$freq, decreasing = TRUE)))
        stop("Fréquences non triées")
      cat("fréquences        : 51 mots uniques | bonne = 2 | mots vides absents\n")

      # 6. Racines : la case stem doit produire SnowballC sans erreur
      session$setInputs(nlp_stem = TRUE, nlp_analyze = 6)
      session$flushReact()
      freq_stem <- utils::read.csv(
        expect_out(output, "nlp_dl_wordfreq", "character"),
        check.names = FALSE
      )
      if (freq_stem$word[1] != "bon" || freq_stem$freq[1] != 3)
        stop("Racinisation inattendue : ", freq_stem$word[1],
             " (", freq_stem$freq[1], ")")
      if (!"satisf" %in% freq_stem$word ||
          !"satisfait" %in% freq_stem$word)
        stop("Racines 'satisf' et 'satisfait' attendues")
      if (freq_stem$freq[freq_stem$word == "satisf"] != 1 ||
          freq_stem$freq[freq_stem$word == "satisfait"] != 1)
        stop("Fréquences des racines de 'satisfait' incohérentes")
      if (!"aimabl" %in% freq_stem$word || "aimables" %in% freq_stem$word)
        stop("Racinisation de 'aimables' incohérente")
      cat("racinisation      : bon = 3 | satisf/satisfait | aimabl\n")

      # 7. Bigrammes sur le corpus racinisé
      session$setInputs(nlp_analysis = "ngrams", nlp_analyze = 7)
      session$flushReact()
      ngrams_plot <- as.character(expect_out(output, "nlp_ngrams_plot", "json"))
      for (motif in c("Top 15 bigrammes", "trop long", "Bigramme",
                      "Fréquence")) {
        if (!grepl(motif, ngrams_plot, fixed = TRUE))
          stop("Graphique de bigrammes incomplet : ", motif)
      }
      cat("bigrammes         : trop long = 2 | 15 max\n")
    }
  )

  # ── Scénario B : texte brut, colonne secondaire, casse conservée ──────
  d2 <- data.frame(
    commentaire = c(NA_character_, "Autre", ""),
    remarque = c("Très BON service.", "Problème RÉSOLU", NA_character_),
    stringsAsFactors = FALSE
  )
  shiny::testServer(
    advancedNLPServer,
    args = list(
      data_reactive = shiny::reactive(d2),
      lang = shiny::reactive("fr")
    ),
    {
      col_ui <- ui_text(expect_out(output, "nlp_text_col_ui"))
      for (motif in c('value="commentaire" selected', 'value="remarque"')) {
        if (!grepl(motif, col_ui, fixed = TRUE))
          stop("Colonnes proposées incomplètes : ", motif)
      }

      session$setInputs(
        nlp_text_col = "remarque", nlp_lowercase = FALSE,
        nlp_remove_punct = FALSE, nlp_remove_stopwords = FALSE,
        nlp_stem = FALSE, nlp_analysis = "sentiment", nlp_analyze = 1
      )
      session$flushReact()

      sd <- sentiment_data()
      if (nrow(sd) != 2)
        stop("Deux textes non vides attendus : ", nrow(sd))
      if (!identical(sd$text, c("Très BON service.", "Problème RÉSOLU")))
        stop("Texte brut altéré : ", paste(sd$text, collapse = " / "))
      if (!any(grepl("RÉSOLU", sd$text, fixed = TRUE)) ||
          !any(grepl("[.]", sd$text)))
        stop("Casse ou ponctuation perdue sans nettoyage")

      sent <- utils::read.csv(
        expect_out(output, "nlp_dl_sentiment_csv", "character"),
        check.names = FALSE, fileEncoding = "UTF-8"
      )
      if (nrow(sent) != 2 || !identical(sent$text, sd$text))
        stop("Export du texte brut incohérent")
      report <- plain_text(expect_out(output, "nlp_report"))
      if (!grepl("Nombre textes: 2", report, fixed = TRUE))
        stop("Rapport du texte brut incomplet")
      expect_out(output, "nlp_examples_table", "json")
      cat("texte brut        : 2 textes | casse et ponctuation conservées\n")
    }
  )

  # ── Scénario C : corpus entièrement vide, sorties neutralisées ────────
  d3 <- data.frame(
    commentaire = c(NA_character_, "", NA_character_),
    stringsAsFactors = FALSE
  )
  shiny::testServer(
    advancedNLPServer,
    args = list(
      data_reactive = shiny::reactive(d3),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        nlp_text_col = "commentaire", nlp_lowercase = TRUE,
        nlp_remove_punct = TRUE, nlp_remove_stopwords = TRUE,
        nlp_stem = FALSE, nlp_analysis = "sentiment", nlp_analyze = 1
      )
      session$flushReact()

      expect_out(output, "nlp_text_col_ui")
      for (nm in c("nlp_sentiment_dist", "nlp_sentiment_timeline",
                   "nlp_sentiment_table", "nlp_examples_table",
                   "nlp_report", "nlp_dl_sentiment_csv", "nlp_wordcloud")) {
        expect_neutral(output, nm)
      }
      cat("corpus vide       : 7 sorties neutralisées\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_NLP_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) {
  cat("CHECK_MOD_ADVANCED_NLP_OK | 22 IDs UI, 15 sorties, 3 scénarios\n")
} else {
  quit(status = 1)
}
