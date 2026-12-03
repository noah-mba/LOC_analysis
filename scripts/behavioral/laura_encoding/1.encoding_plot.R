#Laura Cardós-Vicente, lauracardos@ugr.es#
#02-07-2026#

# =========================================================================
# Encoding Performance Plot
# =========================================================================

# 1. Load required libraries
if (!require("ggplot2")) install.packages("ggplot2"); library(ggplot2)
if (!require("dplyr")) install.packages("dplyr"); library(dplyr)
if (!require("fs")) install.packages("fs"); library(fs)
if (!require("readr")) install.packages("readr"); library(readr)

# 2. Define base paths
bids_dir <- "/Volumes/Data/jortiz/levels_of_congruency/data/bids"
txt_path <- "/Volumes/Data/jortiz/levels_of_congruency/code/analysis/filtered_subjects.txt"

# 3. Load EXCLUSIVELY the subjects specified in the .txt file
if (!file_exists(txt_path)) {
  stop("Filtered subjects file not found at: ", txt_path)
}
filtered_subjects <- readLines(txt_path)

# 4. Initialize an empty data frame to store results
df_group_performance <- data.frame()

# 5. Loop through each filtered subject's folder
for (sujeto in filtered_subjects) {
  
  ruta_carpeta <- file.path(bids_dir, sujeto)
  
  if (!dir_exists(ruta_carpeta)) {
    warning(sprintf("Folder not found, skipping: %s", ruta_carpeta))
    next
  }
  
  archivos_csv <- dir_ls(ruta_carpeta, regexp = "\\.csv$")
  
  if (length(archivos_csv) == 0) {
    warning(sprintf("No CSV files found for subject: %s", sujeto))
    next
  }
  
  for (archivo in archivos_csv) {
    datos <- read_csv(archivo, col_types = cols(.default = "c"), show_col_types = FALSE)
    
    # --- ENCODING PERFORMANCE ---
    if ("enc_acc" %in% colnames(datos)) {
      
      # Logic provided by the user
      target_corr <- as.numeric(datos$enc_acc)
      enc_performance <- mean(target_corr, na.rm = TRUE) * 100
      
      # Append the extracted data to our master data frame
      df_group_performance <- rbind(
        df_group_performance, 
        data.frame(Subject = sujeto, enc_acc = enc_performance)
      )
    } else {
      warning(sprintf("Column 'enc_acc' not found in the file for: %s", sujeto))
    }
  }
}

# 6. Generate the plot if data collection was successful
if (nrow(df_group_performance) > 0) {
  
  group_mean <- mean(df_group_performance$enc_acc, na.rm = TRUE)
  
  # Añadimos un pequeño margen por si hay algún dato por debajo de 80
  min_val <- min(df_group_performance$enc_acc, na.rm = TRUE)
  limite_inferior <- ifelse(min_val < 80, min_val - 5, 80)
  
  plot_enc <- ggplot(df_group_performance, aes(x = reorder(Subject, enc_acc), y = enc_acc)) +
    geom_bar(stat = "identity", fill = "#41b6c4", width = 0.7, color = "#253494", alpha = 0.85) +
    geom_hline(yintercept = group_mean, linetype = "dashed", color = "#e31a1c", linewidth = 0.8) +
    annotate("text", x = 3, y = group_mean - 2, 
             label = paste0("Mean: ", round(group_mean, 2), "%"), color = "#e31a1c", fontface = "bold") +
    coord_flip(ylim = c(limite_inferior, 102)) + 
    labs(
      title = "Encoding Phase Performance",
      subtitle = paste0("Data loaded from individual subject .csv files (N = ", nrow(df_group_performance), ")"),
      x = "Subject (Ordered by performance)",
      y = "Encoding Accuracy (%)",
      caption = "Study: Levels of Congruency"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 13, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray30"),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.text.y = element_text(face = "bold"),
      axis.title = element_text(face = "bold")
    )
  
  print(plot_enc)
  message("Success! Plot displayed in RStudio.")
  
} else {
  stop("Could not extract any performance data. Please verify your CSV column names.")
}
