
# From Monitoring to Early Warning
## Beijing Multi-Site Air Quality Analytics and PM2.5 Prediction

### Project Overview

This project investigates air pollution patterns across 12 air-quality monitoring stations in Beijing, China, using R.

The study analyses hourly air-quality and meteorological observations collected between March 2013 and February 2017.

The primary objective is to develop a data-driven analytical framework that investigates spatial and temporal pollution patterns and evaluates the potential to predict future PM2.5 concentrations and identify elevated pollution episodes.

### Research Objectives

1. Investigate air pollution patterns across the 12 monitoring stations.
2. Identify temporal trends, seasonal patterns and relationships between pollutants and meteorological variables.
3. Assess and address data-quality issues.
4. Engineer meaningful temporal and environmental features.
5. Develop and evaluate regression models for future PM2.5 prediction.
6. Develop classification models for elevated pollution identification.
7. Apply clustering to discover distinct pollution profiles.
8. Translate analytical findings into evidence-based recommendations.

### Dataset

Source: UCI Machine Learning Repository.

Dataset: Beijing Multi-Site Air Quality.

Coverage: 1 March 2013 – 28 February 2017.

Frequency: Hourly.

Monitoring stations: 12.

Total observations: 420,768.

### Technologies

- R
- RStudio
- tidyverse
- ggplot2
- caret
- randomForest
- rpart
- cluster
- lubridate

### Project Structure

- data/: Raw and processed datasets.
- R/: Data processing, visualisation and modelling scripts.
- outputs/: Generated analytical outputs.
- report/: Final academic report.
- references/: Academic references.
- docs/: Project documentation.

### Reproducibility

The analysis is organised into modular R scripts.

The main workflow will be executed using:

source("R/00_main.R")

### Dataset Attribution

Chen, S. (2017). Beijing Multi-Site Air Quality.
UCI Machine Learning Repository.
https://doi.org/10.24432/C5RK5G

### Academic Integrity

This project was developed for the PUSL2076 Data Programming in R coursework. All sources, tools and contributions will be acknowledged in the final report.
