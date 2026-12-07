# Helpers purs du module NLP : nettoyage, catégories de sentiment, fréquences
# de mots et bigrammes.

source("../../mod_advanced_nlp_helpers.R", chdir = TRUE)

test_that("nlp_clean_texts applique casse et ponctuation", {
  skip_if_not_installed("tm")
  out <- nlp_clean_texts(
    c("Bonjour, le MONDE!", NA, "   "),
    lowercase = TRUE, remove_punct = TRUE,
    remove_stopwords = FALSE, stem = FALSE
  )
  expect_length(out, 1)
  expect_match(out, "bonjour")
  expect_match(out, "monde")
  expect_false(grepl("!", out, fixed = TRUE))
  expect_false(grepl("MONDE", out, fixed = TRUE))
})

test_that("nlp_clean_texts retire les mots vides français", {
  skip_if_not_installed("tm")
  out <- nlp_clean_texts(
    "la nutrition est très importante pour la santé",
    lowercase = TRUE, remove_punct = TRUE,
    remove_stopwords = TRUE, stem = FALSE
  )
  expect_match(out, "nutrition")
  expect_match(out, "importante")
  expect_false(grepl("\\bla\\b", out))
})

test_that("nlp_clean_texts racinise le français avec SnowballC", {
  skip_if_not_installed("SnowballC")
  out <- nlp_clean_texts(
    "Les activités sont organisées et pertinentes",
    lowercase = TRUE, remove_punct = TRUE,
    remove_stopwords = TRUE, stem = TRUE
  )
  expect_match(out, "activ")
  expect_match(out, "organis")
  expect_match(out, "pertinent")
})

test_that("nlp_sentiment_categories respecte les seuils", {
  cats <- nlp_sentiment_categories(c(-0.6, -0.2, 0, 0.2, 0.6))
  expect_equal(cats, c("Très négatif", "Négatif", "Neutre",
                       "Positif", "Très positif"))
})

test_that("nlp_word_frequencies et nlp_bigrams trient par fréquence", {
  freq <- nlp_word_frequencies("un deux deux trois trois trois", top_n = 2)
  expect_equal(nrow(freq), 2)
  expect_equal(freq$word[1], "trois")
  expect_equal(freq$freq[1], 3L)

  bigrams <- nlp_bigrams(c("rouge vert bleu", "rouge vert"), top_n = 2)
  expect_equal(nrow(bigrams), 2)
  expect_equal(bigrams$bigram[1], "rouge vert")
  expect_equal(bigrams$freq[1], 2L)

  expect_equal(nrow(nlp_word_frequencies(character(0))), 0)
  expect_equal(nrow(nlp_bigrams(character(0))), 0)
})
