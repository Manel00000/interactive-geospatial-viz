# 🗺️ Interactive Choropleth Map Dashboard (R Shiny)

This project implements a **dynamic R Shiny dashboard** for visualizing and analyzing regional economic and administrative data using **choropleth maps**. Users can interactively explore metrics across administrative divisions such as governorates, districts, and offices.

---

## 🎯 Objectives
- Build an **interactive dashboard** to explore key metrics in real time.  
- Visualize regional trends using **choropleth maps** colored by selected indicators.  
- Preprocess and aggregate tabular data linked to **geographical boundaries** for accurate spatial representation.  

---

## 🛠️ Methodology & Implementation
### Core Pipeline
1. **Data Preparation**
   - Load Excel datasets (e.g., `base IDR 2021.xlsx`) and perform cleaning (handle missing values using `zoo::na.locf`).  
   - Rename and standardize columns for consistency.  

2. **Geospatial Integration**
   - Load GeoJSON or shapefiles representing administrative boundaries using `sf` and `rgdal`.  
   - Merge aggregated metrics with geographic data to enable choropleth mapping.  

3. **Reactive Visualization (Server Logic)**
   - Application reacts to user input (variable selection, geographic split).  
   - Generates **choropleth maps** with color intensity reflecting metric values.  
   - Provides interactive features such as highlighting regions on hover.  

---

## 💻 Technologies & Libraries
| Category | Library | Purpose |
|----------|---------|--------|
| App Framework | shiny | Core library for interactive dashboards |
| Data Manipulation | readxl, dplyr | Load, filter, aggregate, and clean tabular data |
| Geospatial | leaflet, sf, rgdal | Interactive choropleth mapping and spatial data handling |
| Data Cleaning | zoo | Handling missing values with na.locf |
| Statistical Analysis | stats | PCA to summarize economic indicators |

---

## 📂 Dataset Overview
- **Administrative Data:** Excel file (`base IDR 2021.xlsx`) containing metrics at governorate and district levels.  
- **Geospatial Boundaries:** GeoJSON/Shapefiles for administrative divisions.  
- **Metrics:** Numerical indicators for visualization (e.g., economic or performance measures).  

> PCA is performed on sectoral data to reduce dimensionality and highlight regional variance.

---

## 🚀 Getting Started
### Prerequisites
- R (version 4.x recommended)  
- RStudio (optional but recommended)  

### Installation
Install required R packages:
```r
install.packages(c("readxl", "shiny", "leaflet", "dplyr", "sf", "rgdal", "zoo"))
