library(tidyverse)
library(topicmodels)
library(tidytext)

dir.create("results/plots", recursive = TRUE, showWarnings = FALSE)

lda_wp19 <- readRDS("models/lda_WP19_Regierung.rds")
lda_wp20 <- readRDS("models/lda_WP20_Opposition.rds")
kw_wp19  <- read.csv("results/topic_keywords_WP19_Regierung.csv", stringsAsFactors = FALSE)
kw_wp20  <- read.csv("results/topic_keywords_WP20_Opposition.csv", stringsAsFactors = FALSE)
df_chunks <- read.csv("data/processed/cdu_chunks.csv", stringsAsFactors = FALSE)

get_topic_sizes <- function(lda_model, kw_df, label) {
  tidy(lda_model, matrix = "gamma") %>%
    group_by(document) %>%
    slice_max(gamma, n = 1) %>%
    ungroup() %>%
    count(topic, name = "count") %>%
    mutate(anteil = count / sum(count) * 100, periode = label) %>%
    left_join(kw_df %>% select(topic, label_de), by = "topic") %>%
    mutate(label_de = ifelse(is.na(label_de) | label_de == "", paste("Topic", topic), label_de))
}

sizes_wp19 <- get_topic_sizes(lda_wp19, kw_wp19, "19. WP (Regierung)")
sizes_wp20 <- get_topic_sizes(lda_wp20, kw_wp20, "20. WP (Opposition)")

plot_sizes <- function(sizes_df, titel, farbe) {
  ggplot(sizes_df, aes(x = reorder(label_de, anteil), y = anteil)) +
    geom_col(fill = farbe, width = 0.7) +
    geom_text(aes(label = paste0(round(anteil, 1), "%")), hjust = -0.1, size = 3.2) +
    coord_flip() +
    scale_y_continuous(limits = c(0, max(sizes_df$anteil) * 1.15),
                       labels = function(x) paste0(x, "%")) +
    labs(title = titel, x = NULL, y = "Anteil der Chunks (%)") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 13),
          panel.grid.major.y = element_blank(),
          panel.grid.minor   = element_blank())
}

p1 <- plot_sizes(sizes_wp19, "Topic-Verteilung: 19. WP (Regierung)", "#1a5276")
p2 <- plot_sizes(sizes_wp20, "Topic-Verteilung: 20. WP (Opposition)", "#922b21")

ggsave("results/plots/topic_groessen_WP19.pdf", p1, width = 8, height = 6)
ggsave("results/plots/topic_groessen_WP20.pdf", p2, width = 8, height = 6)
ggsave("results/plots/topic_groessen_WP19.png", p1, width = 8, height = 6, dpi = 300)
ggsave("results/plots/topic_groessen_WP20.png", p2, width = 8, height = 6, dpi = 300)

p3 <- bind_rows(sizes_wp19, sizes_wp20) %>%
  ggplot(aes(x = reorder(label_de, anteil), y = anteil, fill = periode)) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("19. WP (Regierung)" = "#1a5276",
                               "20. WP (Opposition)" = "#922b21")) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Thematische Schwerpunkte CDU/CSU im Vergleich",
       x = NULL, y = "Anteil der Chunks (%)", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        legend.position  = "bottom",
        panel.grid.major.y = element_blank(),
        panel.grid.minor   = element_blank())

ggsave("results/plots/topic_vergleich.pdf", p3, width = 10, height = 7)
ggsave("results/plots/topic_vergleich.png", p3, width = 10, height = 7, dpi = 300)

plot_keywords <- function(lda_model, kw_df, titel, farbe) {
  tidy(lda_model, matrix = "beta") %>%
    group_by(topic) %>%
    slice_max(beta, n = 8) %>%
    ungroup() %>%
    left_join(kw_df %>% select(topic, label_de), by = "topic") %>%
    mutate(label_de = ifelse(is.na(label_de) | label_de == "", paste("Topic", topic), label_de)) %>%
    ggplot(aes(x = reorder_within(term, beta, topic), y = beta)) +
    geom_col(fill = farbe, width = 0.7) +
    facet_wrap(~ label_de, scales = "free_y", ncol = 3) +
    scale_x_reordered() +
    coord_flip() +
    labs(title = titel, x = NULL, y = "Beta (Gewicht im Topic)") +
    theme_minimal(base_size = 10) +
    theme(plot.title  = element_text(face = "bold", size = 12),
          strip.text  = element_text(face = "bold", size = 9),
          axis.text.x = element_blank(),
          panel.grid  = element_blank())
}

p4 <- plot_keywords(lda_wp19, kw_wp19, "Top-Keywords pro Topic: 19. WP (Regierung)", "#1a5276")
p5 <- plot_keywords(lda_wp20, kw_wp20, "Top-Keywords pro Topic: 20. WP (Opposition)", "#922b21")

ggsave("results/plots/keywords_WP19.pdf", p4, width = 12, height = 10)
ggsave("results/plots/keywords_WP20.pdf", p5, width = 12, height = 10)
ggsave("results/plots/keywords_WP19.png", p4, width = 12, height = 10, dpi = 300)
ggsave("results/plots/keywords_WP20.png", p5, width = 12, height = 10, dpi = 300)

full_join(
  sizes_wp19 %>% select(topic, label_de, anteil) %>% rename(label_WP19 = label_de, anteil_WP19 = anteil),
  sizes_wp20 %>% select(topic, label_de, anteil) %>% rename(label_WP20 = label_de, anteil_WP20 = anteil),
  by = "topic"
) %>%
  arrange(topic) %>%
  write.csv("results/vergleichstabelle.csv", row.names = FALSE)
