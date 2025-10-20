# Movie Recommendation System using Association Rules

This project is part of my learning journey in **Unsupervised Machine Learning**.  
It focuses on building a **movie recommendation system** using the **Market Basket Analysis (Apriori algorithm)**.  
The main goal was to understand how to find hidden relationships between movies that users often watch together — similar to how stores find which products are bought together.

---

## Project Overview

In this notebook, I explored how association rules can be applied to movie data to make meaningful recommendations.  
The dataset contains information about users, the movies they watched, and their genres.  
I followed the full analytical process — from data cleaning to visualization of association rules.

---

## Project Steps

### 1. Exploratory Data Analysis (EDA)
- Explored number of users, unique movies, and distribution of watch counts.
- Visualized how many movies each user watched.

### 2. Data Transformation
- Converted the dataset into a **transactional format** suitable for the `arules` package.
- Removed duplicates, normalized text, and ensured consistent data structure.

### 3. Frequency Analysis
- Found the most and least watched movies.
- Plotted absolute and relative frequencies using `itemFrequencyPlot()`.

### 4. Association Rule Mining (Apriori Algorithm)
- Applied Apriori with different combinations of **support** and **confidence**.
- Compared rule counts for different parameter thresholds.
- Selected **support = 0.3** and **confidence = 0.9** as the optimal balance.

### 5. Visualization of Rules
- Created scatter plots, matrices, and graph visualizations using `arulesViz` and `igraph`.
- Highlighted strong associations between movie pairs (e.g., *Lord of the Rings* trilogy).

### 6. Behavioral Analysis (Case Study: Pulp Fiction)
- Analyzed which movies lead viewers to watch *Pulp Fiction* and which ones are watched afterward.
- Found that people who watched *Fight Club* are almost twice as likely to watch *Pulp Fiction* next.

---

## Technologies Used

- **Language:** R  
- **Packages:** `tidyverse`, `dplyr`, `ggplot2`, `arules`, `arulesViz`, `igraph`, `Matrix`, `lubridate`, `knitr`
- **Techniques:** Market Basket Analysis, Association Rule Mining, Exploratory Data Analysis, Data Visualization

---

## Key Insights

- The dataset was sparse — only **4.3%** of possible user–movie interactions existed.  
- The **“Lord of the Rings”** movies showed the strongest associations, appearing together frequently.  
- The **top lift value (2.63)** indicated a strong relationship between *The Two Towers* and *The Return of the King*.  
- *Fight Club* strongly predicted *Pulp Fiction* viewing — showing a behavioral pattern among movie fans.

---

## Repository Structure

