# Introduction

This is the analytic repository for the manuscript "Real-World Effectiveness of GLP-1 Receptor Agonists in Adolescents with Obesity: 
A Target Trial Emulation." It contains the code and codesets that were used to generate the study cohorts and analytic datasets, run statistical analyses, and generate tables and figures for the manuscript. 

The code was run against the PEDSnet database (version 04/2026), a multi-institutional EHR data source (modeled using OMOP data model).

# Repository organization

The file [setup.R](setup.R) manages the database connection and loading the necessary files--source this first. 

The file [driver.R](driver.R) generates the study cohorts, creates the analytic datasets, and runs the statistical analyses. 

Functions used in the code are located in [cohorts.R](cohorts.R). Codesets used in the code re located in the [/specs](/specs) subdirectory.

A report generating the tables and figures for the manuscript is generated in [tables_and_figures_v1.Rmd](/reporting/tables_and_figures_v1.Rmd) in the reporting subdirectory.

All other files were used in preliminary/exploratory analyses and are not necessary to reproducing the study results. 

Tables used to compute the unscaled concurrent risk covariate (used in propensity score matching and adjusted for in the outcome model) were generated using software implementing the ACG System (Version 13.0.1) licensed by Johns Hopkins University, and the code to generate them is not included in this repository.
