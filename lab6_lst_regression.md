Geog6300: Lab 6
================

## Regression

``` r
library(sf)
library(tidyverse)
library(tmap)
library(lmtest)
library(car)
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
lab6_data<-st_read("data/lab6_gee_lstdata.gpkg") 
```

    ## Reading layer `lab6_gee_lstdata' from data source 
    ##   `/Users/cn51231/Documents/GitHub/Lab6inthehouse/data/lab6_gee_lstdata.gpkg' 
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
hist(lab6_data$lst_c)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
hist(lab6_data$ndvi)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-2.png)<!-- -->

``` r
hist(lab6_data$impervious_pct) 
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-3.png)<!-- -->

``` r
hist(lab6_data$tree_cover_pct) 
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-4.png)<!-- -->

``` r
hist(lab6_data$prism_ppt_mm)  
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-5.png)<!-- -->

``` r
hist(lab6_data$slope)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-6.png)<!-- -->

``` r
hist(lab6_data$elevation)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-7.png)<!-- -->

{Your assessment of the variables’ normality goes here.}

LST appears normal. NDVI appears slightly right-skewed. Impervious
appears left-skewed with a major outlier of zero. Tree cover % is very
strongly right skewed. Precipitation is very strongly right skewed with
a major outlier of zero. Slope is strongly right skewed. Elevation is
right skewed, with a small number of negative values.

**Question 2** *Use tmap to map these same variables using “fisher” as
the classification method/style. For an extra challenge, use
`tmap_arrange` to plot all maps in a single figure.*

``` r
lst <- tm_shape(lab6_data) +
  tm_dots("lst_c",
          fill.scale = tm_scale_intervals(style = "fisher"),
          fill.legend=tm_legend(title="LST (°C)"))

ndvi <- tm_shape(lab6_data) +
  tm_dots("ndvi",
          fill.scale = tm_scale_intervals(style = "fisher"),
          fill.legend=tm_legend(title="NDVI"))

impervious <- tm_shape(lab6_data) +
  tm_dots("impervious_pct",
          fill.scale = tm_scale_intervals(style = "fisher"),
          fill.legend=tm_legend(title="Impervious %"))

trees <- tm_shape(lab6_data) +
  tm_dots("tree_cover_pct",
          fill.scale = tm_scale_intervals(style = "fisher"),
          fill.legend=tm_legend(title="Tree Cover %"))

precip <- tm_shape(lab6_data) +
  tm_dots("prism_ppt_mm",
          fill.scale = tm_scale_intervals(style = "fisher"),
          fill.legend=tm_legend(title="Precip (mm)"))

slope <- tm_shape(lab6_data) +
  tm_dots("slope",
          fill.scale = tm_scale_intervals(style = "fisher"),
          fill.legend=tm_legend(title="Slope (°)"))

elevation <- tm_shape(lab6_data) +
  tm_dots("elevation",
          fill.scale = tm_scale_intervals(style = "fisher"),
          fill.legend=tm_legend(title="Elevation (m)"))

tmap_arrange(lst, ndvi, impervious, trees, precip, slope, elevation)
```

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
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

**Question 3** *Based on the maps from question 2, summarise major
patterns you see in the spatial distribution of these data from any of
your variables of interest. How do they appear to be associated with the
LST variable?*

Temperature broadly decreases as we move north as well as closer to the
Pacific coast. It’s cold in the mountains and very warm in the desert
southeast. It looks to be inversely associated with NDVI and tree cover
%, which is at a maximum in the coastal NW, indicating higher tree cover
with colder temperatures.You can see the desert based on the negative
NDVI values. Colder areas also look to get more precipitation, you can
see where the atmospheric river pounds the coast, but there’s a sharp
cutoff when you move south of the bay area. Very dry down there as well
as inland PNW. Elevation and slope I am interested to see the
relationship with temperature, as California has weird topography. There
is an almost inverse relationship between those and temperature.

**Question 4** *Create univariate models for each of the variables
listed in question 1, with LST as the dependent variable. Print the
summary of each model. Write a summary of those results that indicates
the direction, magnitude, and significance for each model coefficient.*

``` r
ndvi_model<-lm(lst_c~ndvi, data=lab6_data) 
summary(ndvi_model)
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
imp_model<-lm(lst_c~impervious_pct, data=lab6_data) 
summary(imp_model)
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
tree_model<-lm(lst_c~tree_cover_pct, data=lab6_data) 
summary(tree_model)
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
ppt_model<-lm(lst_c~prism_ppt_mm, data=lab6_data) 
summary(ppt_model)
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
slp_model<-lm(lst_c~slope, data=lab6_data) 
summary(slp_model)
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

``` r
elv_model<-lm(lst_c~elevation, data=lab6_data) 
summary(elv_model)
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

NDVI has a significant (at 0.001 per \*\*\*) negative relationship with
LST; the coefficient is -25 which means that for every unit of NDVI that
we go up, we decrease 25 degrees. NDVI explains 47.76% of the LST
variance.

Impervious surface was able to find a significant (\*\*\*) positive
relationship with LST, albeit very small (0.05, increase of 1%
imperviousness = 0.05 increase in LST). Imperviousity only explains
4.84% of LST variance with this model.

Tree cover % explains 58.69% of LST variance, the best so far. You can
see it in the maps as well. It is a significant (\*\*\*) negative
relationship, where with each increase in 1% tree cover, we decrease
0.37 degrees.

Precipitation has a significant (\*\*\*) negative relationship with LST,
where with each increase of 1mm precip, LST decreases 0.14 degrees.
Precipitation variance explains 29.52% of LST variance.

Slope has a significant (\*\*\*) negative relationship with LST, where
with each increase of 1 degree slope, LST decreases 0.56 degrees. Slope
explains 12.06% of LST variance.

Elevation has the worst model fit with LST with a 1.7% r^2. It is a
significant (\*\*\*) positive relationship, where an increase of 1m of
elevation will increase LST by 3.035e-03 degrees.

Overall, tree cover has the highest relationship and it’s interesting
that it’s so much higher than NDVI. It’s not very useful to predict
using elevation, slope, or imperviousness by themselves. Precipitation
is meh, but either of the tree cover variables will be your best bet to
predict if using just one variable.

**Question 5** *Create a multivariate regression model with the
variables of interest, choosing EITHER NDVI or tree cover (but not
both), since both measure vegetation. You may also choose to leave out
any variables that were insignificant in Q4. Use the univariate models
as your guide. Print the summary of the model.*

``` r
bigmodel<-lm(lst_c~tree_cover_pct+impervious_pct+prism_ppt_mm+slope+elevation,data=lab6_data)
summary(bigmodel)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct + impervious_pct + prism_ppt_mm + 
    ##     slope + elevation, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -31.2911  -2.0494   0.0531   2.0254  17.7059 
    ## 
    ## Coefficients:
    ##                  Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    48.2184271  0.1186240 406.481   <2e-16 ***
    ## tree_cover_pct -0.3714310  0.0043268 -85.845   <2e-16 ***
    ## impervious_pct -0.0181026  0.0016392 -11.044   <2e-16 ***
    ## prism_ppt_mm   -0.0035077  0.0021240  -1.651   0.0987 .  
    ## slope          -0.2232057  0.0102784 -21.716   <2e-16 ***
    ## elevation       0.0054605  0.0001398  39.067   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 3.718 on 11831 degrees of freedom
    ## Multiple R-squared:  0.6528, Adjusted R-squared:  0.6527 
    ## F-statistic:  4450 on 5 and 11831 DF,  p-value: < 2.2e-16

``` r
library(sjPlot)
```

    ## 
    ## Attaching package: 'sjPlot'

    ## The following object is masked from 'package:ggplot2':
    ## 
    ##     set_theme

``` r
tab_model(bigmodel)
```

<table style="border-collapse:collapse; border:none;">

<tr>

<th style="border-top: double; text-align:center; font-style:normal; font-weight:bold; padding:0.2cm;  text-align:left; ">

 
</th>

<th colspan="3" style="border-top: double; text-align:center; font-style:normal; font-weight:bold; padding:0.2cm; ">

Dependent variable
</th>

</tr>

<tr>

<td style=" text-align:center; border-bottom:1px solid; font-style:italic; font-weight:normal;  text-align:left; ">

Predictors
</td>

<td style=" text-align:center; border-bottom:1px solid; font-style:italic; font-weight:normal;  ">

Estimates
</td>

<td style=" text-align:center; border-bottom:1px solid; font-style:italic; font-weight:normal;  ">

CI
</td>

<td style=" text-align:center; border-bottom:1px solid; font-style:italic; font-weight:normal;  ">

p
</td>

</tr>

<tr>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:left; ">

(Intercept)
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

48.22
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

47.99 – 48.45
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

<strong>\<0.001</strong>
</td>

</tr>

<tr>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:left; ">

tree cover pct
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

-0.37
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

-0.38 – -0.36
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

<strong>\<0.001</strong>
</td>

</tr>

<tr>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:left; ">

impervious pct
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

-0.02
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

-0.02 – -0.01
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

<strong>\<0.001</strong>
</td>

</tr>

<tr>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:left; ">

prism ppt mm
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

-0.00
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

-0.01 – 0.00
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

0.099
</td>

</tr>

<tr>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:left; ">

slope
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

-0.22
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

-0.24 – -0.20
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

<strong>\<0.001</strong>
</td>

</tr>

<tr>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:left; ">

elevation
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

0.01
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

0.01 – 0.01
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:center;  ">

<strong>\<0.001</strong>
</td>

</tr>

<tr>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:left; padding-top:0.1cm; padding-bottom:0.1cm; border-top:1px solid;">

Observations
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; padding-top:0.1cm; padding-bottom:0.1cm; text-align:left; border-top:1px solid;" colspan="3">

11837
</td>

</tr>

<tr>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; text-align:left; padding-top:0.1cm; padding-bottom:0.1cm;">

R<sup>2</sup> / R<sup>2</sup> adjusted
</td>

<td style=" padding:0.2cm; text-align:left; vertical-align:top; padding-top:0.1cm; padding-bottom:0.1cm; text-align:left;" colspan="3">

0.653 / 0.653
</td>

</tr>

</table>

**Question 6** *Summarize the results of the multivariate model. What
are the direction, magnitude, and significance of each coefficient? How
did it change from the univariate models you created in Q4 (if at all)?
What do the R2 and F-statistic values tell you about overall model fit?*

(with tree cover) Every variable has a negative relationship with LST
except for elevation, which has a slight positive (0.01). Precipitation
is no longer a significant predictor (p=0.099) and shows no relationship
(0.00) with the confidence interval indicating a possibility of a tiny
negative relationship (-0.01-0.00). For the magnitudes of the negative
relationships, tree cover remains -0.37 from the univariate,
imperviosity decreased slightly to -0.02, precipitation decreased to
zero, slope decreased from -0.56 degrees per meter to -0.22, and
elevation remained tiny. The overall model fit is 65.3% which is higher
than any of the univariates.

It is of note that the model differs based on the usage of tree cover vs
NDVI. Using NDVI instead will retain the significance of precipitation
and reduces the relationship with elevation to zero. The model fit is
61% (vs 65% above), so tree cover % is a better addition to the model.

**Question 7** *Use a histogram and a map to assess the normality of
residuals and any spatial autocorrelation. Summarise any notable
patterns that you see.*

``` r
lab6_data$ndvi_residuals <- residuals(ndvi_model)
lab6_data$elv_residuals <- residuals(elv_model)
lab6_data$slp_residuals <- residuals(slp_model)
lab6_data$tree_residuals <- residuals(tree_model)
lab6_data$ppt_residuals <- residuals(ppt_model)
lab6_data$imp_residuals <- residuals(imp_model)
lab6_data$big_residuals <- residuals(bigmodel)

hist(residuals(ndvi_model))
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
ndvi_r <- tm_shape(lab6_data) +
  tm_dots("ndvi_residuals",
          fill.legend = tm_legend(title = "NDVI Residuals"))
     
hist(residuals(elv_model))
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-2.png)<!-- -->

``` r
elv_r <- tm_shape(lab6_data) +
  tm_dots("elv_residuals",
          fill.legend = tm_legend(title = "Elevation Residuals"))

hist(residuals(slp_model))
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-3.png)<!-- -->

``` r
slp_r <- tm_shape(lab6_data) +
  tm_dots("slp_residuals",
          fill.legend = tm_legend(title = "Slope Residuals"))

hist(residuals(tree_model))
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-4.png)<!-- -->

``` r
tree_r <- tm_shape(lab6_data) +
  tm_dots("tree_residuals",
          fill.legend = tm_legend(title = "Tree Cover Residuals"))

hist(residuals(ppt_model))
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-5.png)<!-- -->

``` r
ppt_r <- tm_shape(lab6_data) +
  tm_dots("ppt_residuals",
          fill.legend = tm_legend(title = "Precip Residuals"))

hist(residuals(imp_model))
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-6.png)<!-- -->

``` r
imp_r <- tm_shape(lab6_data) +
  tm_dots("imp_residuals",
          fill.legend = tm_legend(title = "Imperviosity Residuals"))

hist(residuals(bigmodel))
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-7.png)<!-- -->

``` r
big_r <- tm_shape(lab6_data) +
  tm_dots("big_residuals",
          fill.legend = tm_legend(title = "Multivariate Residuals"))

tmap_arrange(ndvi_r, elv_r, slp_r, ppt_r, tree_r, imp_r, big_r)
```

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
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-8.png)<!-- -->

NDVI: Normal histogram. Negative residuals along the Pacific coast,
positive ones further inland Elevation: Normalish histogram, slightly
left (negative) skewed. Negative residuals along the coast but extra
prominent up north. Positive residuals in Death Valley, negative in the
Sierras.\
Slope: Normal histogram, extremely similar spatial pattern to NDVI but
with slighly higher magnitudes. Trees: Normal histogram. Negative
residuals along the coast and in Washington. Magnitudes remain low aside
from a few high magnitude outliers - negative in north Washington,
positive in Death Valley. Precip: Normal histogram, Magnitude of
residuals is large. Negatives along the coast and in the Sierras,
positive in the southeast and Death Valley. Impervious: Normal, spatial
pattern mirrors elevation and slope maps. Multivariate model: Normal
histogram, spatially, very low magnitudes of residuals everywhere.
Largest negatives (same as above) in northern Washignton, positive in SE
California and Death Valley.

**Question 8** *Assess any issues with multicollinearity or
heteroskedastity in this model using the techniques shown in class. Run
the appropriate tests and explain what their results show you.*

``` r
vif(bigmodel)
```

    ## tree_cover_pct impervious_pct   prism_ppt_mm          slope      elevation 
    ##       2.639726       1.552308       2.043566       1.470900       1.284603

``` r
bptest(bigmodel)
```

    ## 
    ##  studentized Breusch-Pagan test
    ## 
    ## data:  bigmodel
    ## BP = 644.36, df = 5, p-value < 2.2e-16

Low multicollinearity, \>1 so its not zero but still good. VIF \< 5 is
good. Indicates how much of the variance is due to the correlation
between the predictors, which is not much. NDVI had the highest value
which means it has the most correlation with the other predictors.

Highly heteroskedastic, variance isn’t constant. Statistically
significant (p\<0.001), reject the null of constant variance.

**Question 9** *How would you summarise the results of this model in a
sentence or two? In addition, looking at the full model and your
diagnostics, do you feel this is a model that provides meaningful
results? Explain your answer. As part of your answer, consider that NDVI
(or tree cover), impervious surface, and LST are all derived from
satellite data, and that neighboring tracts tend to have similar values.
How might each of these affect how you interpret the model?*

The multivariate model has a better overall fit than any single
predictor with a 65% fit. All predictors have negative relationships
with LST indicating that they tend to decrease as temperature increases.
I would think that all of the satellite derived variables would be
highly correlated with each other, but this doesn’t show in the
multicollinearity so it probably isn’t too much of an issue. High
variance and heteroskedasticity, though, indicate that substantial
variability remains. Neighbors with similar values also introduces
spatial autocorrelation. However, I would say that the model is useful
for predicting LST due to the normality of all of the residuals and low
multicollinearity, despite potential for overfitting/autocorrelation.

**Disclosure of assistance:** *Besides class materials, what other
sources of assistance did you use while completing this lab? These can
include input from classmates, relevant material identified through web
searches (e.g., Stack Overflow), or assistance from ChatGPT or other AI
tools. How did these sources support your own learning in completing
this lab?*

I had ChatGPT help with interpreting the heteroskedastic results. It was
helpful but I still feel like I don’t understand that concept very well.
I need to read some papers that use it to get a better understanding of
what it means for the model’s viability.

**Lab reflection:** *How do you feel about the work you did on this lab?
Was it easy, moderate, or hard? What were the biggest things you learned
by completing it?*

It was easier as most of the code was already written, just had to
interpret the results! I learned about how relationship strength can
change, and become significant or insignificant, by adding predictors to
the model. I also learned that it takes forever to draw census tract
polygons.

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
summarises what, if anything, this model tells you.
