# Bayesian Spatial-Temporal Modelling of Melbourne Housing Prices

## Overview
This project investigates the relationships between residential property prices, property
characteristics, geographical location and time across Melbourne. The objective was to develop
a Bayesian statistical model that accounts for spatial and temporal dependencies in property prices.

This project was completed as part of a university capstone project.

## Technologies Used
- R
- R-INLA (Integrated Nested Laplace Approximation)
- ggplot2
- sf
- spdep

## Methodology
- Data cleaning and exploratory data analysis.
- Construction of postcode adjacency matrices using queen contiguity.
- Bayesian statistical modelling using INLA.
- Fixed-effect selection through backward elimination.
- Comparison of temporal models including linear, RW1, RW2 and AR1.
- Comparison of spatial models including IID, Besag, Besag Proper, BYM and Leroux.
- Model selection using the Deviance Information Criterion and WAIC and Conditional Predictive Ordinates (CPO).
- Evaluation of agreement between observed and fitted property prices.
- Spatial and temporal visualisation of predicted property prices.

## Key Findings
- Spatially structured models outperformed the independent postcode model.
- The Besag Proper spatial model combined with the property type specific RW1 temporal effects was selected as the final model.
- Predicted property prices generally decreased with increasing distance from central Melbourne, with a stronger geographical decline for houses than units.
- The mean absolute percentage difference between observed and fitted postcode-level prices was 9.18% across all groups and 6.25% for groups containing more than 20 observations.
- Predicted property prices generally increased throughout 2016 and 2017 before declining during 2018.

## Dataset
The project uses a Melbourne residential property dataset containing 63, 023 property records covering January 2016 to October 2018.
The original dataset is not included in this repository.

## Repository Contents
- `MelbourneHousingPrices Report.pdf` - Final report detailing the methodology, statistical analysis, visualisations, results and conclusions.
- `MelbourneHousePrice R Code.R` - R code used for data preparation, exploratory analysis, statistical modelling, model comparison and visualisation.
