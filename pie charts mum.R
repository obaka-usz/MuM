library(tidyverse)
library(scales)

# -----------------------------
# 1) Paths
# -----------------------------
base_dir <- "J:/VDI_Qualitätsmanagement/3_Qualitätsmonitoring/2_Indikatoren/0_datenanfragen/20260409_Wyss_MuMJahresbericht/"
file_path <- file.path(base_dir, "MuMJahresbericht_DATA_2026-04-09_0916.csv")

# Check path
print(dir.exists(base_dir))
print(file.exists(file_path))

# -----------------------------
# 2) Load data
# -----------------------------
df <- read_csv(file_path, show_col_types = FALSE)

# -----------------------------
# 3) Filter data safely
# -----------------------------
df_clean <- df %>%
  mutate(
    record_id = as.character(record_id),
    mum_jahresbericht_complete = as.character(mum_jahresbericht_complete)
  ) %>%
  filter(mum_jahresbericht_complete == "2", record_id != "37")

# Check remaining rows
print(nrow(df_clean))

# -----------------------------
# 4) Official USZ palette
# -----------------------------
usz_palette <- c(
  "#005ea8", # USZ-Blau
  "#ae0060", # USZ-Bordeaux
  "#00afa5", # USZ-Grün
  "#f17900", # USZ-Orange
  "#c5d5db", # USZ-Grau
  "#00a8d8"  # USZ-Hellblau
)

# -----------------------------
# 5) Labels
# -----------------------------
label_list <- list(
  anzahlv3_v2 = c("0" = "0", "1" = "1", "2" = "2", "3" = "3", "4" = "4", "5" = "mehr"),
  falleingabev4_v2 = c("0" = "No", "1" = "Yes"),
  teilnahmepflmttbv5_v2 = c("0" = "0", "1" = "1-5", "2" = "5-10", "3" = ">10"),
  anmerkungenv8_v2 = c("0" = "No", "1" = "Yes")
)

title_list <- c(
  anzahlv3_v2 = "Wie viele MuM-Konferenzen haben Sie im 2025 durchgeführt?",
  falleingabev4_v2 = "Gab es Falleingaben und/oder Fallvorstellungen durch Nicht-Ärztliche Berufsgruppen?",
  teilnahmepflmttbv5_v2 = "Wie viele Teilnehmenden der Pflege/MTTB haben durchschnittlich teilgenommen?",
  anmerkungenv8_v2 = "Wurden die MuM mit Beteiligung anderer Kliniken / Bereiche durchgeführt?"
)

# -----------------------------
# 6) Pie chart function
# -----------------------------
make_pie <- function(data, var, labels, title) {
  
  counts <- data %>%
    mutate(value = as.character(.data[[var]])) %>%
    filter(!is.na(value), value != "") %>%
    count(value, name = "n") %>%
    mutate(
      label = dplyr::recode(value, !!!labels, .default = value),
      pct = n / sum(n),
      label_text = paste0(label, "\n", n, " (", percent(pct, accuracy = 0.1), ")")
    ) %>%
    arrange(desc(n))
  
  plot_colors <- usz_palette[seq_len(nrow(counts))]
  names(plot_colors) <- counts$label
  
  ggplot(counts, aes(x = "", y = n, fill = label)) +
    geom_col(width = 1, color = "white", linewidth = 0.8) +
    coord_polar(theta = "y") +
    geom_text(
      aes(label = label_text),
      position = position_stack(vjust = 0.5),
      size = 4,
      lineheight = 0.95
    ) +
    scale_fill_manual(values = plot_colors) +
    labs(title = title, fill = NULL) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      legend.position = "right"
    )
}

# -----------------------------
# 7) Create plots
# -----------------------------
p_anzahl <- make_pie(df_clean, "anzahlv3_v2", label_list$anzahlv3_v2, title_list["anzahlv3_v2"])
p_falleingabe <- make_pie(df_clean, "falleingabev4_v2", label_list$falleingabev4_v2, title_list["falleingabev4_v2"])
p_teilnahme <- make_pie(df_clean, "teilnahmepflmttbv5_v2", label_list$teilnahmepflmttbv5_v2, title_list["teilnahmepflmttbv5_v2"])
p_anmerkungen <- make_pie(df_clean, "anmerkungenv8_v2", label_list$anmerkungenv8_v2, title_list["anmerkungenv8_v2"])

# -----------------------------
# 8) Show plots
# -----------------------------
print(p_anzahl)
print(p_falleingabe)
print(p_teilnahme)
print(p_anmerkungen)

# -----------------------------
# 9) Save plots
# -----------------------------
ggsave(file.path(base_dir, "pie_anzahlv3_v2.png"), p_anzahl, width = 8, height = 6, dpi = 300)
ggsave(file.path(base_dir, "pie_falleingabev4_v2.png"), p_falleingabe, width = 8, height = 6, dpi = 300)
ggsave(file.path(base_dir, "pie_teilnahmepflmttbv5_v2.png"), p_teilnahme, width = 8, height = 6, dpi = 300)
ggsave(file.path(base_dir, "pie_anmerkungenv8_v2.png"), p_anmerkungen, width = 8, height = 6, dpi = 300)