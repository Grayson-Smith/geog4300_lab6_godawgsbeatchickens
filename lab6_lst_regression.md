Geog6300: Lab 6
================

**Name: Grayson Smith**

## Regression

``` r
library(sf)
library(tidyverse)
library(tmap)
library(patchwork) #Did this so I could make a better figure on Task 1
library(car)
library(lmtest)
```

**Overview:** This lab focuses on regression techniques. You’ll be
analyzing the association of various land cover, vegetation, climate,
and terrain characteristics with summer land surface temperature (LST)
in tracts across California, Oregon, and Washington. The goal is to
understand which characteristics of places are associated with urban
heat, and how well a linear regression model can explain it.

### Data and research questions

Let’s import the dataset.

``` r
# Although not included in the "Assistance Disclosure" below, I did use AI to troubleshoot why my document would not knit. It evidently required a full path -- rather than pulling from my wd. I did not include it in the disclosure statement because it did not effect the code for the lab itself.

print(getwd())
```

    ## [1] "/Users/graysonsmith/DataScience_General/geog4300_lab6_godawgsbeatchickens"

``` r
print(file.exists("/Users/graysonsmith/DataScience_General/geog4300_lab6_godawgsbeatchickens/data/lab6_gee_lstdata.gpkg"))
```

    ## [1] TRUE

``` r
lab6_data<-st_read("/Users/graysonsmith/DataScience_General/geog4300_lab6_godawgsbeatchickens/data/lab6_gee_lstdata.gpkg")
```

    ## Reading layer `lab6_gee_lstdata' from data source 
    ##   `/Users/graysonsmith/DataScience_General/geog4300_lab6_godawgsbeatchickens/data/lab6_gee_lstdata.gpkg' 
    ##   using driver `GPKG'
    ## Simple feature collection with 11837 features and 20 fields
    ## Geometry type: MULTIPOLYGON
    ## Dimension:     XY
    ## Bounding box:  xmin: -2356114 ymin: -364417.2 xmax: -1545551 ymax: 1565791
    ## Projected CRS: USA_Contiguous_Albers_Equal_Area_Conic

The variables in the dataset are:

- GISJOIN: Unique tract identifier from NHGIS (2024)
- lst_c: Land surface temperature (C), the median of clear-sky Landsat
  8/9 observations from June-August 2021. This is the thermal “skin”
  temperature of the surface at the satellite overpass (late morning),
  not air temperature.
- ndvi: Normalized difference vegetation index from Landsat (June-August
  2021 median). Values range from -1 to 1, with higher values indicating
  more vegetation.
- ndbi: Normalized difference built-up index from Landsat (June-August
  2021 median). Higher values indicate more built-up or bare surfaces.
- ndwi: Normalized difference water index from Landsat (June-August 2021
  median). Higher values indicate more water or moisture.
- impervious_pct: Percent of the 30 m pixel covered by impervious
  surface (data from the 2021 National Land Cover Database)
- tree_cover_pct: Percent tree canopy cover (data from MODIS Vegetation
  Continuous Fields, 250 m resolution)
- prism_tmean_c: Mean air temperature (C) from June-August 2021 (data
  from PRISM, 4 km resolution)
- prism_ppt_mm: Total precipitation (mm) from June-August 2021 (data
  from PRISM, 4 km resolution)
- elevation: Elevation in meters (data from the Shuttle Radar Topography
  Mission/NASA)
- slope: Terrain slope in degrees, derived from the elevation data
- nlcd_class/nlcd_label: Land cover class code and label (data from the
  2021 National Land Cover Database)
- developed: 1 if the land cover class at the centroid is one of the
  NLCD developed classes (21-24), 0 otherwise

Our primary research question is how the vegetation, land cover,
climate, and terrain variables in our dataset are predictive of land
surface temperature. Note that the variables come from different sources
at different spatial resolutions, and that the sample is dominated by
developed areas (a large majority of tracts are in developed land cover
classes), so our results speak most directly to urban and suburban heat.

### Part 1: Analysis of summer 2021 data

We will start by exploring the distribution of our variables.

**Question 1** *Create histograms for LST, NDVI, impervious surface,
tree cover, precipitation, slope, and elevation. Based on these graphs,
assess the normality of these variables.*

``` r
#Code goes here.
LST_plot <- ggplot(lab6_data, aes(x = lst_c)) + 
  geom_histogram() + 
  labs(title = "Landsat Temp (°C)")

NDVI_plot <- ggplot(lab6_data, aes(x = ndvi)) + 
  geom_histogram() + 
  labs(title = "NDVI") 

Impervious_pct_plot <- ggplot(lab6_data, aes(x = impervious_pct)) + 
  geom_histogram() + 
  labs(title = "Impervious %") 

Tree_cover_pct_plot <- ggplot(lab6_data, aes(x = tree_cover_pct)) + 
  geom_histogram() + 
  labs(title = "Tree Cover %") 

PRISM_ppt_plot <- ggplot(lab6_data, aes(x = prism_ppt_mm)) + 
  geom_histogram() + 
  labs(title = "PRISM Precip (mm)")

slope_plot <- ggplot(lab6_data, aes(x = slope)) + 
  geom_histogram() + 
  labs(title = "Slope (°)") 

elevation_plot <- ggplot(lab6_data, aes(x = elevation)) + 
  geom_histogram() + 
  labs(title = "Elevation (m)") 

wrap_plots(LST_plot,NDVI_plot,Impervious_pct_plot,PRISM_ppt_plot,slope_plot,elevation_plot, Tree_cover_pct_plot, ncol = 4) #Needed some help here, but this seems to make the plots more visually appealing and interpret able. 
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

It appears that Landsat Temp is the most normal variable here (although
it certainly is not a perfectly normal distribution). NDVI and
Impervious % are also somewhat normal; however, NDVI is skewed to the
right and Impervious % has far too many areas that have no impervious
cover. The remaining variables (PRISM, Slope, and Elevation) are all
strongly right skewed.

**Question 2** *Use tmap to map these same variables using “fisher” as
the classification method/style. For an extra challenge, use
`tmap_arrange` to plot all maps in a single figure.*

``` r
temp_map <- tm_shape(lab6_data) +
  tm_bubbles(fill="lst_c",size = 0.5, fill.scale = tm_scale_intervals(style = "fisher"))
#temp_map

NDVI_map <- tm_shape(lab6_data) + 
  tm_bubbles(fill= "ndvi",size = 0.5, fill.scale = tm_scale_intervals(style = "fisher"))
#NDVI_map

Tree_Cover_map <- tm_shape(lab6_data) +
  tm_bubbles(fill = "tree_cover_pct", size = 0.5, fill.scale = tm_scale_intervals(style = "fisher"))
#Tree_Cover_map

Elevation_map <- tm_shape(lab6_data) +
  tm_bubbles(fill = "elevation", size = 0.5, fill.scale = tm_scale_intervals(style = "fisher"))
#Elevation_map

Impervious_pct_map <- tm_shape(lab6_data) + 
  tm_bubbles(fill = "impervious_pct", size = 0.5, fill.scale = tm_scale_intervals(style = "fisher"))
#Impervious_pct_map

PRISM_ppt_map <- tm_shape(lab6_data) + 
  tm_bubbles(fill = "prism_ppt_mm", size = 0.5, fill.scale = tm_scale_intervals(style = "fisher"))
#PRISM_ppt_map

slope_map <- tm_shape(lab6_data) + 
  tm_bubbles(fill = "slope", size = 0.5, fill.scale = tm_scale_intervals(style = "fisher"))
#slope_map

tmap_arrange(temp_map, NDVI_map, Tree_Cover_map, Elevation_map, Impervious_pct_map, PRISM_ppt_map, slope_map, ncol = 4, nrow = 2)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [`tm_scale_intervals()`] Variable(s) "fill" contains positive and negative
    ## values, so midpoint is set to 0. Set midpoint = NA to show the full range of
    ## visual values.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

**Question 3** *Based on the maps from question 2, summarise major
patterns you see in the spatial distribution of these data from any of
your variables of interest. How do they appear to be associated with the
LST variable?*

Based on the maps created in Task 2, the most notable correlations (both
of which are not entirely surprising) to the LST variable are tree cover
percent (and related NDVI value) and precip amount. The remaining
variables – elevation and impervious percentage do not appear to be as
strongly correlated to any of the variables noted above. In terms of the
relationships between LST (temperature), tree cover percent, and
precipitation, it is relatively clear that (generally) areas with higher
precipitation and tree cover tend to have lower temperatures. This trend
is, as mentioned above, not unexpected, as the majority of this region’s
trees are located along the immediate coastline, especially in the area
between NW CA and NW WA (where the highest amounts of precip and some of
the coolest temperatures also tend to occur).

**Question 4** *Create univariate models for each of the variables
listed in question 1, with LST as the dependent variable. Print the
summary of each model. Write a summary of those results that indicates
the direction, magnitude, and significance for each model coefficient.*

``` r
model_ndvi <- lm(lst_c~ndvi, data=lab6_data)
model_tree_cover_pct <- lm(lst_c~tree_cover_pct, data=lab6_data)
model_impervious_pct <- lm(lst_c~impervious_pct, data=lab6_data)
model_prism_precip <- lm(lst_c~prism_ppt_mm, data=lab6_data)
model_elevation <- lm(lst_c~elevation, data=lab6_data)
model_slope <- lm(lst_c~slope, data=lab6_data)

summary(model_ndvi)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ ndvi, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -27.058  -2.685  -0.034   2.657  19.114 
    ## 
    ## Coefficients:
    ##              Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)  51.58466    0.09442   546.3   <2e-16 ***
    ## ndvi        -25.01029    0.24042  -104.0   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.56 on 11835 degrees of freedom
    ## Multiple R-squared:  0.4776, Adjusted R-squared:  0.4776 
    ## F-statistic: 1.082e+04 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
summary(model_tree_cover_pct)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -31.750  -2.396  -0.131   2.266  20.641 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    47.444158   0.051786   916.2   <2e-16 ***
    ## tree_cover_pct -0.376627   0.002905  -129.7   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.056 on 11835 degrees of freedom
    ## Multiple R-squared:  0.5869, Adjusted R-squared:  0.5868 
    ## F-statistic: 1.681e+04 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
summary(model_impervious_pct)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ impervious_pct, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -30.4223  -3.6406   0.1517   3.1178  25.4533 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    40.371928   0.113320  356.27   <2e-16 ***
    ## impervious_pct  0.053475   0.002178   24.55   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 6.155 on 11835 degrees of freedom
    ## Multiple R-squared:  0.04848,    Adjusted R-squared:  0.0484 
    ## F-statistic:   603 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
summary(model_prism_precip)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ prism_ppt_mm, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -29.0867  -3.0951   0.0335   2.8056  21.8801 
    ## 
    ## Coefficients:
    ##               Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)  44.809290   0.056561   792.2   <2e-16 ***
    ## prism_ppt_mm -0.149021   0.002117   -70.4   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 5.297 on 11835 degrees of freedom
    ## Multiple R-squared:  0.2952, Adjusted R-squared:  0.2951 
    ## F-statistic:  4956 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
summary(model_elevation)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ elevation, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -32.063  -3.293   0.674   3.685  21.434 
    ## 
    ## Coefficients:
    ##              Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) 4.222e+01  6.933e-02  608.94   <2e-16 ***
    ## elevation   3.035e-03  2.074e-04   14.63   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 6.253 on 11835 degrees of freedom
    ## Multiple R-squared:  0.01777,    Adjusted R-squared:  0.01769 
    ## F-statistic: 214.1 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
summary(model_slope)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ slope, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -32.499  -3.349   0.062   3.197  27.387 
    ## 
    ## Coefficients:
    ##             Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) 45.30398    0.08062  561.96   <2e-16 ***
    ## slope       -0.56538    0.01341  -42.16   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 5.883 on 11835 degrees of freedom
    ## Multiple R-squared:  0.1306, Adjusted R-squared:  0.1305 
    ## F-statistic:  1778 on 1 and 11835 DF,  p-value: < 2.2e-16

Model 1: LST-NDVI – This model indicates a negative direction, a rather
large magnitude, and statistical significance. This indicates that for
every 1 point increase in NDVI (which would indicate the entire positive
range of the NDVI, so a more useful threshold might be for every 0.01 or
0.01 point increase in NDVI), temperature is expected to decrease by
25.01°C (or 0.2501°C for a 0.01 point increase; 2.501°C for a 0.1 point
increase). Although less clear because of the 0 to 1 (for positive
values) nature of the NDVI, I would argue that this is a large effect
because the entire range of NDVI can cause temperature variations of the
aforementioned 25.01°C – roughly half of the entire variation of the
temp variable. In terms of explanatory power of this tree cover percent
variable, the R-squared value indicates that the percent of tree cover
in an area can explain roughly 47.8% of variation in temp.

Model 2: LST-Tree Cover Percent – This model indicates a negative
direction, a relatively large magnitude, and statistical significance.
Here, this indicates that for every 1 percentage point increase in tree
cover, the temperature decreases by 0.38°C. This change does not appear
very large; however, it does indicate that over the range of potential
tree covers (with a range of roughly 65%), the change in temp could be
as much as 24.7°C, meaning that temp does vary considerably over the
range of tree cover percent values present in this dataset. In terms of
relational magnitude, the R-squared value here suggests that tree cover
percent is a good predictor of temperature, indicating that roughly
58.7% of the variation in temp can be explained by tree cover percent
alone.

Model 3: LST-Impervious Percent – This model indicates a positive
direction, small magnitude, and statistical significance. Here, this
indicates that for every one percentage point increase in impervious
land cover, temp only increases about 0.05°C. This effect, although
apparent, is not very large and is indicative that impervious land cover
alone does not have too much direct affect on temperature – indicated
(at least in part) by the fact that the entire range of impervious land
cover percent values would only yield a 5°C temp difference (roughly
1/8th of the range of temps). This relatively small magnitude might
change if this study was examining a smaller area (i.e., looking for an
effect like the Urban Heat Island). Nevertheless, a small R-squared
variable confirms that the relationship here is not particularly strong
(even if still statistically significant), indicating that this
impervious land cover variable can only explain roughly 4.8% of the
variation in temp.

Model 4: LST-PRISM Precip – This model indicates a negative direction,
relatively moderate magnitude, and statistical significance. Here, this
indicates that for every one additional mm in PRISM-measured study
period precip, temperature decreases by 0.15°C. Although this effect
itself does not appear large, the fact that the range of precip exceeds
roughly 100 mm indicates that over the range of precip values, temp
could vary by as much as roughly 15°C (around a third of the temp
range), indicating a moderate effect for this variable. In terms of
explanatory power, the precip data here is able to explain about 29.5%
of the variation in temp, indicating that (again) there is a notable
(even if not large) relationship between precip and temp.

Model 5: LST-Elevation – This model indicates a positive direction,
small magnitude, and statistical significance. Here, this means that for
every 1 m increase in elevation, temp tends to increase by 0.003035°C.
This number itself is rather small, and when combined with the idea that
the (rough) range of elevation (approximated at around 1000 m for all
but outlier elevation amounts) can only yield a ~3°C increase in temps,
further suggests that the magnitude of relationship between these two
variables is not that large. Further, the very low R-squared value here
(indicating that elevation can only explain roughly 1.8% of temp
variations) indicates that this relationship is not strong either (in
addition to being small in magnitude).

Model 6: LST-Slope – This model indicates a negative direction, somewhat
moderate magnitude, and statistical significance. Here, this means that
for every 1° increase in slope, temp tends to decrease by 0.57°C – good
for a rough potential decrease of 11.4°C over the entire (rather rough)
range of slope values. In my estimation, this borders between a small
and moderate magnitude, as this overall variation in temp over the range
of slope is roughly equal to 1/4th of the observed overall temp range.
In terms of relational strength between these two variables, this seems
to also be of relatively small (but not minuscule) strength, with the
R-squared value indicating that slope can explain roughly 13.1% of the
variation in temp.

**Question 5** *Create a multivariate regression model with the
variables of interest, choosing EITHER NDVI or tree cover (but not
both), since both measure vegetation. You may also choose to leave out
any variables that were insignificant in Q4. Use the univariate models
as your guide. Print the summary of the model.*

``` r
#Code goes here

model1_all_vars_tree_pct <- lm(lst_c~tree_cover_pct+prism_ppt_mm+elevation+impervious_pct+slope, data= lab6_data)

summary(model1_all_vars_tree_pct) 
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct + prism_ppt_mm + elevation + 
    ##     impervious_pct + slope, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -31.2911  -2.0494   0.0531   2.0254  17.7059 
    ## 
    ## Coefficients:
    ##                  Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    48.2184271  0.1186240 406.481   <2e-16 ***
    ## tree_cover_pct -0.3714310  0.0043268 -85.845   <2e-16 ***
    ## prism_ppt_mm   -0.0035077  0.0021240  -1.651   0.0987 .  
    ## elevation       0.0054605  0.0001398  39.067   <2e-16 ***
    ## impervious_pct -0.0181026  0.0016392 -11.044   <2e-16 ***
    ## slope          -0.2232057  0.0102784 -21.716   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 3.718 on 11831 degrees of freedom
    ## Multiple R-squared:  0.6528, Adjusted R-squared:  0.6527 
    ## F-statistic:  4450 on 5 and 11831 DF,  p-value: < 2.2e-16

``` r
#This model, including the variables that exhibited an R-squared (percent) value of greater than 10% (namely, tree cover percent, precip, and slope), is included for interest purposes. The model given above is likely more correct, as it includes all of the variables (each of which were statistically significant). 

model2_3bigger_vars_tree_pct <- lm(lst_c~tree_cover_pct+prism_ppt_mm+slope, data= lab6_data)
summary(model2_3bigger_vars_tree_pct)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct + prism_ppt_mm + slope, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -31.664  -2.390  -0.151   2.245  20.858 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    47.588461   0.058976 806.915  < 2e-16 ***
    ## tree_cover_pct -0.362010   0.004516 -80.154  < 2e-16 ***
    ## prism_ppt_mm   -0.005493   0.002309  -2.379   0.0174 *  
    ## slope          -0.056181   0.010436  -5.383 7.45e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.051 on 11833 degrees of freedom
    ## Multiple R-squared:  0.588,  Adjusted R-squared:  0.5879 
    ## F-statistic:  5628 on 3 and 11833 DF,  p-value: < 2.2e-16

``` r
#This model, including the variable that I expected to be the most important at the beginning of this lab (namely, tree cover percent, precip, and impervious percent), is also included for interest and analysis purposes. 

model3_3personalbigger_vars_tree_pct <- lm(lst_c~tree_cover_pct+prism_ppt_mm+impervious_pct, data = lab6_data)
summary(model3_3personalbigger_vars_tree_pct)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct + prism_ppt_mm + impervious_pct, 
    ##     data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -32.187  -2.309   0.010   2.322  18.912 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    49.372905   0.102251 482.858   <2e-16 ***
    ## tree_cover_pct -0.409903   0.004346 -94.315   <2e-16 ***
    ## prism_ppt_mm    0.002348   0.002244   1.046    0.295    
    ## impervious_pct -0.034352   0.001574 -21.829   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 3.976 on 11833 degrees of freedom
    ## Multiple R-squared:  0.6029, Adjusted R-squared:  0.6028 
    ## F-statistic:  5990 on 3 and 11833 DF,  p-value: < 2.2e-16

``` r
# This model exists solely to test if it will be multicollinear according to the VIF test in Task 8. 
model4_test_for_multicollinearity <- lm(lst_c~ndvi+tree_cover_pct+prism_ppt_mm+elevation+impervious_pct+slope, data= lab6_data)
model4_test_for_multicollinearity
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ ndvi + tree_cover_pct + prism_ppt_mm + elevation + 
    ##     impervious_pct + slope, data = lab6_data)
    ## 
    ## Coefficients:
    ##    (Intercept)            ndvi  tree_cover_pct    prism_ppt_mm       elevation  
    ##      52.754319      -12.117416       -0.268567        0.007279        0.004553  
    ## impervious_pct           slope  
    ##      -0.048529       -0.256806

**Question 6** *Summarize the results of the multivariate model. What
are the direction, magnitude, and significance of each coefficient? How
did it change from the univariate models you created in Q4 (if at all)?
What do the R2 and F-statistic values tell you about overall model fit?*

Examining just the model1 given above – given that it examines each
variable (since each was statistically significant in Task 4, according
to my analysis) – I found the following relationships for each variable:

- Tree Cover Percent: Negative direction, large magnitude, and
  statistical significance.
- Precip: Negative direction, moderate magnitude, *not* statistically
  significant.
- Elevation: Positive direction, small magnitude, statistically
  significant
- Impervious Percent: Negative direction, small magnitude, statistically
  significant
- Slope: Negative direction, marginally moderate magnitude,
  statistically significant

Here, there was not overwhelming change from the univariate analyses in
Task 4; however, the changes that were noted are provided below.

- Tree Cover Percent: The direction and significance remained the same;
  however, the magnitude decreased.
- Precip: The direction remained the same; however, the magnitude
  decreased notably and the multivariate regression did not find precip
  to be statistically significant (which I suspect is related to
  multicollinearity issues, as will be examined below).
- Elevation: No major changes were noted in direction, magnitude, or
  significance.
- Impervious Percent: The direction changed to negative for this
  regression model, while the magnitude remained small and significance
  did not change.
- Slope: There was not much change here either, although the magnitude
  seemed to decrease slightly. Direction and significance remained
  unchanged.

Finally, in terms of the fit of this model (as told by the F-statistics
and R-squared values), it appears that this model is of relatively good
fit. This all-variable model accomplished an R-squared value of 0.6527
(indicating that this model explains roughly 65.27% of the variability
in temperature) and a very large F-statistic of 4450 (partially as a
result of the very large sample size). Although not examined above, it
should be noted that the other two models (using a subset of all the
variables examined in model1 \[as described above\]) both had a lower
R-squared values (indicated they explained less of the variation), but
had higher F-statistic values. Although this required some research, it
appears that this F-statistic is a result of these two additional models
have relatively good predictive power with fewer predicting variables –
compared to all-vars model (model1) that explains more of the
variability, but requires more variables to do so.

**Question 7** *Use a histogram and a map to assess the normality of
residuals and any spatial autocorrelation. Summarise any notable
patterns that you see.*

``` r
#Code goes here

lab6_data$residuals <- residuals(model1_all_vars_tree_pct) #Needed help to realize this step -- allows me to add the residuals to the original data, which has the geographic information necessary to do the mapping

residuals_plot <- ggplot(lab6_data, aes(x = residuals)) + 
  geom_histogram() +
  labs(title = "Residuals for Model1 (as examined above)")
residuals_plot
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
residuals_map <- tm_shape(lab6_data) + 
  tm_bubbles(fill = "residuals", size = 0.5, fill.scale = tm_scale_intervals(style = "fisher"))
residuals_map
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-2.png)<!-- -->

Starting with the histogram of the residuals, it appears that the
residuals for this model are normally distributed – providing an initial
indication that there is not much of a tendency for this to model to
skew toward more positive or negative estimation errors.

When examining the map of residuals to examine spatial autocorrelation,
a similar story appears. Although there does appear to be some
clustering of more positive residuals along the central part of CA,
juxtaposed with relative clusters of negative residuals near the SW CA
coastline and most of WA, the general pattern of these residuals is not
overly convincing in a way that demonstrates that the residuals are
particularly associated with each other in a meaningful geographic way.
Combined with the relatively normal distribution examined above, this
suggests to me that this model does not struggle with a certain type of
error (whether that is over or under-estimation). It would be very
interesting to diagnose why some marginal clustering of certain
residuals occurs; however, that will be left to a future analysis (given
that the overall spatial pattern seems to suggest a lack of meaningful
spatial autocorrelation for the model as a whole).

**Question 8** *Assess any issues with multicollinearity or
heteroskedastity in this model using the techniques shown in class. Run
the appropriate tests and explain what their results show you.*

``` r
#Code goes here
# For multicollinearity
vif(model1_all_vars_tree_pct)
```

    ## tree_cover_pct   prism_ppt_mm      elevation impervious_pct          slope 
    ##       2.639726       2.043566       1.284603       1.552308       1.470900

``` r
# Out of interest, I just wanted to test a model containing both NDVI and Tree Cover Percentage to see if that would indicate strong multicollinearity (as I would expect it to)
vif(model4_test_for_multicollinearity)
```

    ##           ndvi tree_cover_pct   prism_ppt_mm      elevation impervious_pct 
    ##       4.553191       4.417559       2.106371       1.349117       2.189628 
    ##          slope 
    ##       1.489631

``` r
# After running this test, NDVI and Tree Cover Percent do demonstrate multicollinearity -- I just wanted to test this to ensure that something was not awry with my coding in a way that would preclude me from seeing an effect.

# For heteroskedasticity
bptest(model1_all_vars_tree_pct)
```

    ## 
    ##  studentized Breusch-Pagan test
    ## 
    ## data:  model1_all_vars_tree_pct
    ## BP = 644.36, df = 5, p-value < 2.2e-16

Based on the rule of thumb we learned in class concerning the VIF
(variance inflation factor) test (i.e., looking for values above 4 to
indicate meaningful multicollinearity), it does not appear that this is
an issue for this model. I am somewhat surprised by this finding, given
that I would have expected meaningful multicollinearity between the
variables tree cover percentage and precip given how closely related
they are to each other (which do appear to be more strongly related, but
not to a yet overly meaningful amount); however, the values suggest that
this is not the case. The same holds for elevation and slope – the two
variables would (by reason) be closely related to each other, but that
effect is somehow muted in this model so as to not indicate
multicollinearity for these variables either.

On the other hand, the bptest performed above does imply that the data
does have heteroskedastic tendencies, given that it results in a
statistically significant finding (meaning we can reject the null
hypothesis that the data is not heteroskedastic). This indicates to me
that the model has an issue with variance changing at one of the tails
of the distribution. This finding is not entirely surprising, given that
there is a slightly longer tail on the left side of the residuals
distribution (perhaps indicating that there is some “fanning out” of
variance on the under-estimation side of the distribution); however, I
suspect that this very small p-value is also influenced by the very
large sample size here (as research indicated that a very large sample
size can make for a result that is significant, even if
heteroskedasticity is ultimately not very strong).

**Question 9** *How would you summarise the results of this model in a
sentence or two? In addition, looking at the full model and your
diagnostics, do you feel this is a model that provides meaningful
results? Explain your answer. As part of your answer, consider that NDVI
(or tree cover), impervious surface, and LST are all derived from
satellite data, and that neighboring tracts tend to have similar values.
How might each of these affect how you interpret the model?*

In short, I would say that this model is a relatively skillful way to
predict temperature on the West Coast given a number of variables –
ranging from tree cover percentage in a census tract to the slope of
that tract. The most important predictor in this model is tree cover
percent (in terms of magnitude), followed by magnitude – with both of
those variables have a negative relationship with temperature (i.e., a
higher value of tree cover or slope is indicative of lower
temperatures).

Looking at the model as a whole, I also do believe that it offers
meaningful results. Not only does it have a respectable R-squared
statistic (indicating that is can explain ~62.57% of the temperature
variation based on the variables included therein), but it has a very
large F-statistic and lacks meaningful multicollinearity. At the same
time, it does appear to have some limited heteroskedasticity, but it
appears that this effect is minimal and likely exaggerated by the very
large sample size.

At the same time, it should be noted that this model might not be the
best to examine the opening research question that aimed to tie urban
heat to the factors studied here (like tree cover and slope). Although I
have no doubt that there is an effect present between those variables
and temperature (as suggested by the model itself), I do not think a
study of this magnitude (including much larger proportions of rural land
than urban) is the best way to answer this question. Instead, I would
have aimed to narrow my analysis just to cities and their surrounding
hinterlands to get a more direct result of whether various factors are
causing differences in temperature between these adjacent areas (given
that those adjacent areas would likely have otherwise similar background
conditions – which is certainly not the case when examining a full three
state’s worth of data).

Finally, it is important to consider limitations of this study as a
result of the data used therein. As noted in the prompt, most of the
data used here (aside from the elevation and slope data) was taken by
satellite, and that most of the data is likely to not vary starkly from
tract to tract due to the mostly continuous nature of each of the
examined variables. I am not overly concerned about the issue of data
quality with the satellite data, given that Landsat appears to be pretty
high-quality and medium-resolution data that can be trusted to be mostly
reliable (even if obviously not as accurate as in-situ measurements).

The issue of correlation between adjacent tracks is a bit more
interesting. Still, I am not overly concerned about this aspect either,
given that the continuous nature of each of the variables (i.e., that
there is not typically strong distinctions from tract to tract for any
of the measured variables) doe not preclude there being a relationship
(or lack thereof) between separate variables to explain a trend.
Although this might be far too basic of an interpretation, it appears to
me the continuity of any single variable does not necessarily interfere
with finding relationships between that mostly-continuous variable and
another similar variable, given that the values of those variables might
differ strongly in the same tract. As such, I do think that this model
is still of use, given that the primary question here was to determine
if there was a relationship between distinct variables over the same
tracts and there effect on a dependent variable (i.e., land surface
temperature), not to determine if there were distinct differences in the
tract-to-tract variability of one variable in and of itself (i.e., what
we might have done if we attempted to determine differences in a
variable, like temp again, against itself over space \[although that
might be more fitting of a correlation analysis than a regression
one\]).

Nevertheless, is does appear that this is a relatively skillful (despite
being basic) regression model that does demonstrate some skill at
explaining how various factors influence land surface temperature.
Although these findings might have limited hyper-local implications for
testing an urban effect (again, given that this study does not focus on
urban areas and contains far more rural area than urban), they are
certainly still useful and interesting overall.

**Disclosure of assistance:** *Besides class materials, what other
sources of assistance did you use while completing this lab? These can
include input from classmates, relevant material identified through web
searches (e.g., Stack Overflow), or assistance from ChatGPT or other AI
tools. How did these sources support your own learning in completing
this lab?*

My need – thanks to the use of in-class practice skills and materials –
for outside assistance on this lab was somewhat limited. I did utilize
AI (particularly, Google Gemini and ChatGPT) to help me realize how to
reconnect the residual and geographic data for Task 7, and also utilized
this same tool to help me combine my histograms into one figure for Task
1; however, I did not use AI to write either of those portions of code
and do not recall utilizing it for coding elsewhere in this lab. At the
same time, I did utilize search results (generated through Google
Gemini) to help me get a better understanding of the definitions and
meanings of heteroskedasticity (in particular), along with some
interpretation questions concerning multicollinearity. I also consulted
Google searches a number of time to determine if sample size was
responsible for some of the results I was getting – which it was in all
cases I could identify. Put together, the use of these AI-driven
resources for some limited coding assistance and additional conceptual
understanding aided in my learning on this lab by allowing me to realize
the reasons for my roadblocks and learn strategies to solve them
(demonstrated no better than my issue on Task 7 – as I was aware that I
could not map the residuals in a geospatial sense without joining them
back to the original data, but could not immediately find a solution
(given that a join might not have fully worked since there was not an
immediately obvious field with which to perform that join). Further, my
utilizing these tools to get a deeper conceptual understanding of the
content practiced in this lab, I think I became more informed on the
underlying statistics performed here so I can more intelligently use
those measures in the future.

**Lab reflection:** *How do you feel about the work you did on this lab?
Was it easy, moderate, or hard? What were the biggest things you learned
by completing it?*

I found this lab to be of moderate difficulty – particularly in the need
to interpret my results for Tasks 6-9 – given that I require more
practice understanding exactly how to estimate factors like magnitude in
a linear regression model. At the same time (as noted in the assistance
disclosure provided above), I also did have some issues with the code
for Task 7; however, using outside assistance on this part of the lab
helped me to gain a better understanding of how to accomplish a task
similar to that one in the future (and helped me realize that this was a
skill we had practiced, but that I needed to be more proficient with).
Beyond that, most of the other tasks were very good practice (but not
necessarily difficult) because they were similar to work we performed in
class. Altogether, I thought that this lab was very good practice at
writing code to create both uni- and multi-variate regressions, thinking
about how to setup and explain those regression models, and examining
the implications of those models on a real-world problem. Although I
certainly have some improving to do to understand the full depth of the
meaning of heteroskedasticity and multicollinearity, I also thought that
I learned more about each of those factors of evaluating regression
models through the completion of this lab.

**Challenge question**

So far we have treated land cover only through continuous variables. Add
the land cover class (`nlcd_label`) to your multivariate model from
Question 5 as a categorical variable. Use `relevel()` or `fct_relevel()`
to choose a meaningful reference category (for example, Developed,
medium). Interpret the coefficients for the land cover categories
relative to your reference category, and explain how the coefficients
for the continuous variables changed after adding land cover. Also chart
and map the residuals of the new model to assess whether it improves on
the model from Question 5. Finally, write a short section that
summarizes what, if anything, this model tells you.
