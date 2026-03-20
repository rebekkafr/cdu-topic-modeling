options(stringsAsFactors = FALSE)

library(tidyverse)
library(quanteda)
library(topicmodels)
library(spacyr)
library(LDAvis)
library(tsne)
library(stopwords)

CDU_FRAKTION <- "CDU/CSU"
WP_19        <- 19
WP_20        <- 20
CHUNK_SIZE   <- 150
MIN_CHUNK    <- 50
STICHPROBE   <- 2000

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("results",        recursive = TRUE, showWarnings = FALSE)
dir.create("models",         recursive = TRUE, showWarnings = FALSE)

spacy_initialize(model = "de_core_news_sm")

stopwoerter <- unique(c(
  stopwords("de", source = "snowball"),
  "herr", "frau", "kollege", "kollegin", "kollegen", "kolleginnen",
  "bundesminister", "bundesministerin", "praesident", "praesidentin",
  "abgeordnete", "abgeordneten", "fraktion", "fraktionen",
  "bundestag", "bundesregierung", "bundesrat", "ausschuss",
  "sitzung", "drucksache", "tagesordnung", "debatte", "antrag",
  "bitte", "danke", "sehr", "geehrte", "liebe", "damen", "herren",
  "cdu", "csu", "spd", "fdp", "gruene", "afd", "linke",
  "koalition", "opposition", "regierung", "partei", "parteien"
))
stopwoerter <- stopwoerter[!is.na(stopwoerter)]

df_raw <- read.csv("~/Downloads/CPP-BT_2025-05-24_DE_CSV_Reden_Gesamt.csv",
                   encoding = "UTF-8", stringsAsFactors = FALSE)

df_cdu <- df_raw %>%
  filter(redner_fraktion == CDU_FRAKTION,
         wahlperiode %in% c(WP_19, WP_20),
         !is.na(rede_text),
         nchar(trimws(rede_text)) > 200) %>%
  mutate(periode = ifelse(wahlperiode == WP_19, "WP19_Regierung", "WP20_Opposition"))

if (nrow(df_cdu) == 0) stop("Keine CDU-Reden gefunden. Spaltennamen pruefen.")

set.seed(42)
df_cdu <- df_cdu %>%
  group_by(wahlperiode) %>%
  slice_sample(n = STICHPROBE) %>%
  ungroup()

df_cdu$rede_text <- gsub("([[:alpha:]])([[:punct:]])", "\\1 \\2", df_cdu$rede_text)
df_cdu$rede_text <- gsub("([[:punct:]])([[:alpha:]])", "\\1 \\2", df_cdu$rede_text)

# HINWEIS: Dokumente duerfen fuer LDA nicht zu lang sein!
# Einzelne Bundestagsreden werden daher in Abschnitte (Chunks) unterteilt.
# Jeder Chunk wird als eigenes Dokument ins Topic Model eingespeist.
# --> CHUNK_SIZE = 150 Woerter pro Abschnitt (einstellbar oben unter Konfiguration)
# --> Abschnitte unter MIN_CHUNK = 50 Woerter werden verworfen
chunk_text <- function(text, chunk_size = CHUNK_SIZE) {
  woerter <- strsplit(trimws(text), "\\s+")[[1]]
  n <- length(woerter)
  if (n < MIN_CHUNK) return(character(0))
  starts <- seq(1, n, by = chunk_size)
  chunks <- sapply(starts, function(s) paste(woerter[s:min(s + chunk_size - 1, n)], collapse = " "))
  chunks[sapply(strsplit(chunks, "\\s+"), length) >= MIN_CHUNK]
}

df_chunks <- bind_rows(lapply(seq_len(nrow(df_cdu)), function(i) {
  row <- df_cdu[i, ]
  ch  <- chunk_text(row$rede_text)
  if (length(ch) == 0) return(NULL)
  data.frame(chunk_id = paste0(row$doc_id, "_", seq_along(ch)),
             chunk_text = ch, periode = row$periode,
             wahlperiode = row$wahlperiode, stringsAsFactors = FALSE)
}))

write.csv(df_chunks, "data/processed/cdu_chunks.csv", row.names = FALSE)

run_lda_for_periode <- function(df_periode, label) {
  parsed <- spacy_parse(df_periode$chunk_text, docnames = df_periode$chunk_id,
                        lemma = TRUE, pos = TRUE, entity = FALSE)
  
  noun_docs <- parsed[parsed$pos == "NOUN" & !is.na(parsed$lemma), ] %>%
    group_by(doc_id) %>%
    summarise(text = paste(tolower(lemma), collapse = " "), .groups = "drop")
  
  toks <- corpus(noun_docs, text_field = "text", docid_field = "doc_id") %>%
    tokens(remove_punct = TRUE, remove_numbers = TRUE, remove_symbols = TRUE) %>%
    tokens_remove(pattern = stopwoerter) %>%
    tokens_keep(min_nchar = 4)
  
  DTM <- dfm(toks) %>%
    dfm_trim(min_docfreq = 3)
  
  if (nrow(DTM) == 0 | ncol(DTM) == 0) stop("DTM fuer ", label, " ist leer!")
  
  top15 <- names(sort(colSums(DTM), decreasing = TRUE))[1:15]
  DTM   <- DTM[, !(colnames(DTM) %in% top15)]
  DTM   <- DTM[rowSums(DTM) > 0, ]
  
  topicModel <- LDA(DTM, k = 10, method = "Gibbs",
                    control = list(iter = 500, seed = 1, verbose = 25, alpha = 0.02))
  
  saveRDS(topicModel, paste0("models/lda_", label, ".rds"))
  
  tmResult <- posterior(topicModel)
  
  keywords_df <- as.data.frame(terms(topicModel, 10)) %>%
    rownames_to_column("rank") %>%
    pivot_longer(-rank, names_to = "topic", values_to = "term") %>%
    group_by(topic) %>%
    summarise(keywords = paste(term, collapse = ", "), .groups = "drop") %>%
    mutate(topic = as.integer(gsub("Topic ", "", topic)), label_de = "")
  
  write.csv(keywords_df, paste0("results/topic_keywords_", label, ".csv"), row.names = FALSE)
  
  svd_tsne <- function(x) tsne(svd(x)$u)
  serVis(createJSON(phi = tmResult$terms, theta = tmResult$topics,
                    doc.length = rowSums(DTM), vocab = colnames(DTM),
                    term.frequency = colSums(DTM), mds.method = svd_tsne,
                    plot.opts = list(xlab = "", ylab = "")))
  
  return(topicModel)
}

lda_wp19 <- run_lda_for_periode(df_chunks %>% filter(wahlperiode == WP_19), "WP19_Regierung")
lda_wp20 <- run_lda_for_periode(df_chunks %>% filter(wahlperiode == WP_20), "WP20_Opposition")

spacy_finalize()
