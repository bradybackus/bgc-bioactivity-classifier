# BGC Bioactivity Classifier

A supervised machine learning pipeline for predicting the bioactivity of 
biosynthetic gene clusters (BGCs) using Pfam domain presence/absence as 
features with no gene sequencing required.

## Background

Antibiotic resistance is a growing crisis. This project explores whether 
known Pfam domain compositions can predict BGC bioactivity (antibiotic, 
antifungal, siderophore, toxin) using supervised ML, potentially enabling 
bioactivity screening without full sequence analysis.

## Dataset

- Source: MIBiG 4.0 (Minimum Information about a Biosynthetic Gene Cluster)
- ~3,000+ BGC records parsed from JSON annotations
- Features: binary (0/1) vectors encoding presence/absence of ~4,000 Pfam domains
- Labels: extracted and standardized via keyword matching on compound names, 
  subclass tags, and explicit bioactivity fields
  (e.g. compounds ending in "-mycin" classified as Antibiotic)
- Classes: Antibiotic, Antifungal, Siderophore, Toxic, Other
- Baseline accuracy: 69% (majority class)

## Models & Results

| Model | Accuracy | Notes |
|---|---|---|
| Random Forest | 75.8% | mtry=120, ntree=200, class weights |
| k-Nearest Neighbor | ~74% | k optimized over 1–20 |
| SVM | 72% | |
| Naive Bayes | ~29% | Excluded — independence assumption invalid for correlated Pfam domains |

ROC-AUC curves compared across RF hyperparameter configurations 
(mtry: 33, 62, 120 / ntree: 200, 500, 1000).

## Pipeline

1. **Data acquisition:** MIBiG JSON files parsed to extract BGC IDs and 
   compound metadata
2. **Label engineering:** regex-based keyword classifier assigns bioactivity 
   labels from compound names and subclass tags; ambiguous entries excluded
3. **Feature construction:** Pfam domain TSV pivoted to wide binary matrix; 
   near-zero variance features removed
4. **Modeling:** 90/10 train/test split; RF tuned via `tuneRF`, KNN tuned 
   over k=1–20 with accuracy curve
5. **Evaluation:** accuracy, confusion matrix, ROC-AUC

## Tech Stack
- R (randomForest, caret, class, jsonlite, tidyverse, data.table)

## Files
| File | Description |
|---|---|
| `data_processor.R` | Parses MIBiG JSON, builds feature matrix, engineers labels |
| `rf_model1.R` | RF hyperparameter search (mtry, ntree) + ROC comparison |
| `rf_model2.R` | RF model variant |
| `rf_model3.R` | RF model variant |
| `KNN_Model.R` | KNN with k optimization loop and confusion matrix |
| `umap.Rmd` | UMAP dimensionality reduction and visualization |
| `Data3.csv` | Processed dataset sample |
