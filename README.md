# Latent Class Trajectory Analysis (LCTA)

## Overview

This module performs **Latent Class Trajectory Analysis (LCTA)** to identify distinct longitudinal patterns of HbA1c over repeated follow-up visits. The analysis groups individuals 
into homogeneous trajectory classes based on the evolution of HbA1c measurements over time, allowing the identification of clinically meaningful subgroups with similar glycemic progression.

## Features

* Data cleaning and preprocessing
* Long-format longitudinal data preparation
* Latent class trajectory modelling
* Assignment of individuals to trajectory groups
* Merging trajectory classes with the original longitudinal dataset
* Summary statistics for each trajectory group
* Publication-quality trajectory plots
* High-resolution figure export (TIFF, 600 dpi)

## Input Data

The input dataset should contain at least the following variables:

* **Refno** – Unique participant identifier
* **Visit** – Follow-up visit number
* **HbA1c** – HbA1c measurement (%)

The data should be arranged in **long format**, with one row representing one participant at one follow-up visit.

## Workflow

1. Import and clean longitudinal HbA1c data.
2. Remove invalid observations (e.g., HbA1c = 0, missing values).
3. Fit latent class trajectory models.
4. Determine the optimal number of trajectory groups.
5. Assign each participant to the most probable trajectory class.
6. Merge trajectory class assignments with the longitudinal dataset.
7. Visualize individual trajectories and class-specific mean trajectories.
8. Export publication-ready figures.

## Output

The analysis generates:

* Trajectory class assignments for each participant
* Longitudinal dataset with trajectory group labels
* Mean HbA1c at each follow-up visit within each trajectory class
* Individual trajectory plots
* Class-specific trajectory plots
* High-resolution figures suitable for publication

## R Packages

This analysis primarily uses the following R packages:

* `lcmm`
* `dplyr`
* `tidyr`
* `ggplot2`
* `haven`
* `purrr`

## Notes

* The data should be in **long format** before trajectory modelling.
* Each participant should have a unique identifier (`Refno`).
* Follow-up visits should be coded numerically and ordered chronologically.
* HbA1c values of **0** should be treated as invalid measurements and removed before modelling.
* Ensure that trajectory class assignments contain one record per participant before merging with longitudinal data.

