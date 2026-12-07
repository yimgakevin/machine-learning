# ╔══════════════════════════════════════════════════════════════════════════════╗
# ║  mod_advanced_nlp_helpers.R — Helpers purs du module NLP                    ║
# ║  Nettoyage, catégories de sentiment, fréquences et bigrammes                ║
# ╚══════════════════════════════════════════════════════════════════════════════╝

# Nettoyage reproductible d'un corpus : casse, ponctuation, mots vides FR et
# racinisation optionnelle. Les textes vides ou NA sont écartés.
nlp_clean_texts <- function(texts, lowercase = TRUE, remove_punct = TRUE,
                            remove_stopwords = TRUE, stem = FALSE) {
  texts <- as.character(texts)
  texts <- texts[!is.na(texts) & nzchar(trimws(texts))]
  if (length(texts) == 0) return(character(0))

  if (isTRUE(lowercase)) texts <- tolower(texts)
  if (isTRUE(remove_punct)) texts <- gsub("[[:punct:]]", " ", texts)

  if (isTRUE(remove_stopwords)) {
    fr_stops <- tm::stopwords("french")
    texts <- vapply(texts, function(t) {
      words <- unlist(strsplit(t, " "))
      words <- words[!words %in% fr_stops & nchar(words) > 2]
      paste(words, collapse = " ")
    }, character(1), USE.NAMES = FALSE)
  }

  if (isTRUE(stem)) {
    texts <- vapply(texts, function(t) {
      words <- unlist(strsplit(t, " "))
      words <- SnowballC::wordStem(words, language = "french")
      paste(words, collapse = " ")
    }, character(1), USE.NAMES = FALSE)
  }

  texts
}

# Catégories de sentiment alignées sur les seuils du module.
nlp_sentiment_categories <- function(scores) {
  dplyr::case_when(
    scores < -0.5 ~ "Très négatif",
    scores < -0.1 ~ "Négatif",
    scores <  0.1 ~ "Neutre",
    scores <  0.5 ~ "Positif",
    TRUE          ~ "Très positif"
  )
}

# Fréquences de mots triées, avec un plafond `top_n`.
nlp_word_frequencies <- function(texts, top_n = 20L) {
  words <- unlist(strsplit(paste(texts, collapse = " "), " "))
  words <- words[nzchar(words)]
  if (length(words) == 0) {
    return(data.frame(word = character(0), freq = integer(0),
                      stringsAsFactors = FALSE))
  }
  freq <- sort(table(words), decreasing = TRUE)
  freq <- utils::head(freq, top_n)
  data.frame(word = names(freq), freq = as.integer(freq),
             stringsAsFactors = FALSE)
}

# Bigrammes les plus fréquents.
nlp_bigrams <- function(texts, top_n = 15L) {
  bigrams <- character(0)
  for (text in texts) {
    words <- unlist(strsplit(text, " "))
    words <- words[nzchar(words)]
    if (length(words) >= 2) {
      bigrams <- c(bigrams, paste(words[-length(words)], words[-1], sep = " "))
    }
  }
  if (length(bigrams) == 0) {
    return(data.frame(bigram = character(0), freq = integer(0),
                      stringsAsFactors = FALSE))
  }
  freq <- sort(table(bigrams), decreasing = TRUE)
  freq <- utils::head(freq, top_n)
  data.frame(bigram = names(freq), freq = as.integer(freq),
             stringsAsFactors = FALSE)
}
