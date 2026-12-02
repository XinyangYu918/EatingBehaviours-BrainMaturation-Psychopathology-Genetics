# Relationships of Eating Behaviors with Psychopathology, Brain Maturation and Genetic Risk for Obesity in an Adolescent Cohort Study

[![Publication](https://img.shields.io/badge/Published-Nature%20Mental%20Health-006699)](https://doi.org/10.1038/s44220-024-00354-7)
[![DOI](https://img.shields.io/badge/DOI-10.1038%2Fs44220--024--00354--7-blue)](https://doi.org/10.1038/s44220-024-00354-7)
![R](https://img.shields.io/badge/Language-R-276DC3?logo=r)
![MATLAB](https://img.shields.io/badge/Language-MATLAB-orange)
![Research](https://img.shields.io/badge/Research-Multimodal%20Longitudinal%20Analysis-teal)

This repository contains the analysis scripts accompanying our study published in **Nature Mental Health**, investigating the relationships of eating behaviours with psychopathology, structural brain maturation and genetic susceptibility to obesity from adolescence to early adulthood.

**[Read the published article](https://doi.org/10.1038/s44220-024-00354-7)**

## Study Overview

Eating behaviours emerge and develop during adolescence alongside substantial changes in psychological functioning, brain structure and metabolic health.

Using longitudinal behavioural, neuroimaging and genetic data from the IMAGEN cohort, this study investigates the psychological and neurobiological characteristics associated with distinct eating behaviour profiles and their relationships with genetic susceptibility to obesity.

The analytical framework includes:

- Identification of eating behaviour profiles using unsupervised machine learning.
- Longitudinal characterisation of disordered eating symptoms.
- Modelling developmental trajectories of internalising and externalising problems.
- Multivariate latent growth curve modelling.
- Longitudinal structural MRI processing and regional cortical morphology analysis.
- Genotype quality control and genetic ancestry assessment.
- Evaluation of polygenic susceptibility to higher body mass index (BMI).

## Analytical Framework

```mermaid
flowchart TD
    A[IMAGEN longitudinal cohort] --> B[Eating behaviour assessment]
    A --> C[Longitudinal psychopathology]
    A --> D[Structural MRI]
    A --> E[Genotype data]

    B --> F[K-means clustering]
    F --> G[Eating behaviour profiles]

    G --> H[Disordered eating symptoms]
    C --> I[Latent growth curve modelling]
    D --> J[Longitudinal MRI processing]
    J --> K[Cortical morphology analysis]

    E --> L[Genotype quality control]
    L --> M[BMI polygenic score]

    H --> N[Characterisation of eating behaviour profiles]
    I --> N
    K --> N
    M --> N
    G --> N
```

## Repository Contents

### 1. Participant Characteristics and Eating Behaviour Profiles

| Script | Description |
|---|---|
| [For demographics.R](For%20demographics.R) | Descriptive statistics and demographic characterisation of the study sample. |
| [K means clustering.R](K%20means%20clustering.R) | Identification of eating behaviour profiles using K-means clustering. |
| [Linear mixed model for ED symptoms.R](Linear%20mixed%20model%20for%20ED%20symptoms.R) | Longitudinal mixed-effects modelling of disordered eating symptoms. |

### 2. Longitudinal Psychopathology

| Script | Description |
|---|---|
| [LGCM.R](LGCM.R) | Latent growth curve modelling of internalising and externalising problems. |
| [Multivariate LGCM.R](Multivariate%20LGCM.R) | Multivariate latent growth curve modelling of longitudinal psychopathology. |
| [Check site effects LGCM.R](Check%20site%20effects%20LGCM.R) | Assessment of potential site effects in latent growth curve models. |

### 3. Structural Neuroimaging

#### MRI Preprocessing and Quality Control

| Script | Description |
|---|---|
| [Preprocessing.txt](Preprocessing.txt) | Structural MRI preprocessing procedures using CAT12. |
| [batch_long_420s_1-420.m](batch_long_420s_1-420.m) | MATLAB batch script for longitudinal structural MRI processing. |
| [Extract Euler numbers.R](Extract%20Euler%20numbers.R) | Extraction of Euler numbers for structural MRI quality assessment. |

#### Longitudinal Cortical Morphology Analysis

| Script | Description |
|---|---|
| [Linear mixed models for CT and SD.R](Linear%20mixed%20models%20for%20CT%20and%20SD.R) | Longitudinal mixed-effects modelling of cortical thickness (CT) and sulcal depth (SD). |

### 4. Statistical Genetics

#### Genotype Quality Control and Genetic Ancestry

| Script | Description |
|---|---|
| [Preimputation1: initial QC steps](Preimputation1%3A%20initial%20QC%20steps) | Initial pre-imputation genotype quality control. |
| [Preimputation2: identify participants with excessive heterozygosity.R](Preimputation2%3A%20identify%20participants%20with%20excessive%20heterozygosity.R) | Identification of participants with excessive heterozygosity. |
| [Preimputation3: generate genetic PCs and identify genetic ancestry.R](Preimputation3%3A%20generate%20genetic%20PCs%20and%20identify%20genetic%20ancestry.R) | Genetic principal component analysis and genetic ancestry assessment. |
| [Postimputation.R](Postimputation.R) | Post-imputation genotype processing and quality control. |

#### Polygenic Score Analysis

| Script | Description |
|---|---|
| [Get BMI PGS](Get%20BMI%20PGS) | Generation of BMI polygenic scores to assess genetic susceptibility to higher BMI. |
