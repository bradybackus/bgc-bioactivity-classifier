library(jsonlite)
library(tidyverse)
library(data.table)
library(caret)

json_folder <- "./data/mibig_json/" 
tsv_file    <- "./data/mibig_metadata.tsv"

json_files <- list.files(path = json_folder, pattern = "\\.json$", full.names = TRUE)
pfam_data <- fread(tsv_file)

X_features <- rename(
  pivot_wider(
    mutate(
      distinct(select(pfam_data, sequence_id, pfam_id)),
      present = 1
    ),
    names_from = pfam_id, 
    values_from = present, 
    values_fill = 0
  ),
  bgc_id = sequence_id
)

get_answer_and_class <- function(file_path) {
  tryCatch({
    data <- fromJSON(file_path, flatten = TRUE)
    bgc_id <- data$accession
    
    explicit_text <- ""
    if (!is.null(data$compounds$bioactivities)) {
      if (length(unlist(data$compounds$bioactivities)) > 0) {
        explicit_text <- tolower(paste(unlist(data$compounds$bioactivities), collapse = " "))
      }
    }
    
    fallback_sources <- c()
    if (!is.null(data$compounds$name)) {
      fallback_sources <- c(fallback_sources, data$compounds$name)
    }
    if (!is.null(data$biosynthesis$classes)) {
      if (is.data.frame(data$biosynthesis$classes) && "subclass" %in% names(data$biosynthesis$classes)) {
        fallback_sources <- c(fallback_sources, data$biosynthesis$classes$subclass)
      } else if (is.list(data$biosynthesis$classes)) {
        fallback_sources <- c(fallback_sources, unlist(data$biosynthesis$classes))
      }
    }
    fallback_text <- tolower(paste(fallback_sources, collapse = " "))
    
    classify_string <- function(text) {
      if (text == "") return(NULL)
      
      if (str_detect(text, "bleomycin|mitomycin|doxorubicin|enediyne")) {
        return("Toxic")
      } else if (str_detect(text, "rapamycin|sirolimus|tacrolimus")) {
        return("Other") 
      } else if (str_detect(text, "fungal|fungin|mycotic|polyene|antifungal|antimycotic|fungicidal")) {
        return("Antifungal")
      } else if (str_detect(text, "siderophore|bactin|chelin")) {
        return("Siderophore")
      } else if (str_detect(text, "antibiotic|bacteri|microbial|lactam|carbapenem|mycin|peptin|gram|cepha")) {
        return("Antibiotic")
      } else if (str_detect(text, "toxin|cytotox|tumor|cancer")) {
        return("Toxic")
      } else if (str_detect(text, "pigment|inhibitor|viral|surfactant|herbicide|suppress|antioxidant|signalling|insecticidal")) {
        return("Other")
      }
      return(NULL)
    }
    
    target_class <- classify_string(explicit_text)
    
    if (is.null(target_class)) {
      target_class <- classify_string(fallback_text)
    }
    
    if (is.null(target_class)) {
      if (explicit_text != "") {
        target_class <- "Other"
      } else {
        target_class <- "Unknown"
      }
    }
    
    return(data.frame(bgc_id = bgc_id, target = target_class))
    
  }, error = function(e) return(NULL))
}

Y_labels <- map_dfr(json_files, get_answer_and_class)
raw_dataset <- inner_join(Y_labels, X_features, by = "bgc_id")

nzv_cols <- nearZeroVar(raw_dataset)
data_clean <- raw_dataset[, -nzv_cols]
keepers <- c("Antibiotic", "Other", "Toxic", "Antifungal", "Siderophore")

unknown_data <- subset(data_clean, target == "Unknown")
write.csv(unknown_data, "UNKNOWN_DATA_TO_PREDICT.csv", row.names = FALSE)

final_dataset <- subset(data_clean, target %in% keepers)
final_dataset$target <- factor(final_dataset$target)

class_counts <- table(final_dataset$target)
print(class_counts)
print(round(prop.table(class_counts) * 100, 1))

write.csv(final_dataset, "MAYBEFINAL.csv", row.names = FALSE)
