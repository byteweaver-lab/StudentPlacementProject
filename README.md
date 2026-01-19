# Student Placement Analysis Project

## Overview
This project analyzes the placement data of students using R. The dataset includes student demographics, academic performance, and extracurricular activities. The analysis helps to identify factors that affect student placement and salary outcomes.

## Features
- Data preprocessing using `dplyr` and `tidyverse`
- Data visualization with `ggplot2`, `plotrix`, `ggpubr`, `ggmosaic`
- Automated saving of all plots to the `plots` folder
- Analysis of:
  - Placement status
  - Gender, age, and work experience
  - Academic performance (SSC, HSC, Degree, MBA)
  - Family background and support
  - Internet access and paid classes
  - Salary trends

## Folder Structure


## Installation
1. Install R and RStudio
2. Install required packages:

```r
install.packages(c("dplyr", "ggplot2", "tidyverse", "magrittr", "conflicted", 
                   "ggpubr", "crayon", "ggmosaic", "hrbrthemes", "wesanderson", 
                   "ggmisc", "RColorBrewer", "plotrix"))
