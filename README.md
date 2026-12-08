# Untapped rooftops: Disparities between residential solar photovoltaic suitability and installation in California

This repository contains the replication code and data for the manuscript *"Untapped rooftops: Disparities between residential solar photovoltaic suitability and installation in California"*. Please direct questions to **Dr. Haoluan Wang** at haoluan.wang@miami.edu, who may pass them to the appropriate coauthor(s).

## Repository organization

* `data`: contains raw data and processed data used for analysis.
    * `data/PV_Installations`: contains raw PV installation data.
    * `data/PV_Suitable_Rooftop`: contains raw PV suitability data.
    * `data/Sample_CA`: contains the geospatial datasets for CA, e.g., the shapefile for CA ZCTA boundaries.
    * `data/Raw data`: contains the descriptive PDF user guides for the PV-related datasets. Also available on their source websites.
* `code`: contains scripts for data analysis, figures, and tables.
* `figures`: contains figures.

## Data

**PV Installations**

We obtained the individual PV installations data from U.S. PV-Suitable Rooftop Resources (https://data.nlr.gov/submissions/47). The raw dataset includes all records for the US, which is over 2GB (exceeding the file size limits by GitHub). So `pv_filtered_CA.csv` is the filtered raw dataset for the study state of CA.

**PV Suitable Rooftop**

We obtained the data from Rooftop Photovoltaic Technical Potential in the United States (https://data.nlr.gov/submissions/121). These data provide zipcode level estimates of number of suitable rooftops and suitable rooftop area in three building classes:

  * Small (1,000 - 5,000 m^2)
  * Medium (5,000 - 10,000 m^2)
  * Large (> 10,000 m^2)
  
The estimates are made using a statistical model described in detail in this technical report:

Pieter Gagnon, Robert Margolis, Jennifer Melius, Caleb Phillips, and Ryan Elmore. Rooftop Solar Photovoltaic Technical Potential in the United States: A Detailed Assessment. National Renewable Energy Laboratory. Technical Report. NREL/TP-6A20-65298. January, 2016. http://www.nrel.gov/docs/fy16osti/65298.pdf

Upper and lower estimates correspond to a 95% confidence interval around the mean (center) prediction. Medium and large building results are provided at a census-region resolution due to limited source data for building counts.

When "true" data was available from LiDAR data, those numbers are provided in place of estimates.

Each file is a standard CSV with these fields:

  * zip - the zipcode	
  * locale - the NECS locale description (e.g., Rural, Suburb, etc,)
  * npln - the predicted number of suitable planes
  * nbld - the predicted number of suitable buildings
  * pct.suitable - the percentage of buildings that are suitable	
  * area_t?a? - the amount of area in m^2 in each tilt and azimuth class
  * bldg_t?a? - the number of planes in each tilt and azimuth class
  
The tilt classes are:

  * 0 degress (flat)
  * 15 degrees
  * 28 degrees
  * 41 degrees
  * 54 degrees
  
The azimuth classes are:

  * 0: Flat
  * 3: East
  * 4: Southeast
  * 5: South
  * 6: Southwest
  * 7: West

**Census tract variables**

To further investigate the socio-demographic characteristics associated with the census tracts in this study, we selected several variables from the *American Community Survey (ACS) 5-Year-Estimates* (over 3 time periods of 2010-2014, 2015-2019, and 2020-2024), including total population, age groups, race and ethnicity (White, Black, Asian, and Hispanic populations), and median household income. The raw data are available at https://www.socialexplorer.com/.

## Figures

Figures 1-2 and 4-5: plotted using `./code/04_plot_figures.ipynb`

Figure 3: plotted using `./code/04_plot_figure.r`

Figures S1-S7: plotted using `./code/03_check_CA_data.ipynb`

## Table

Table 1: created using `./code/06_regression.r`
