Geog6300: Lab 6
================

Mary Elizabeth Rudd

## Regression

``` r
library(sf)
library(tidyverse)
library(tmap)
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
lab6_data<-st_read("data/lab6_gee_lstdata.gpkg") 
```

    ## Reading layer `lab6_gee_lstdata' from data source 
    ##   `/Users/maryerudd/Downloads/Lab-6/data/lab6_gee_lstdata.gpkg' 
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
ggplot(lab6_data,aes(x=lst_c)) +
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
ggplot(lab6_data,aes(x=ndvi)) + 
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-2.png)<!-- -->

``` r
ggplot(lab6_data,aes(x=impervious_pct)) + 
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-3.png)<!-- -->

``` r
ggplot(lab6_data,aes(x=tree_cover_pct)) + 
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-4.png)<!-- -->

``` r
ggplot(lab6_data,aes(x=prism_ppt_mm)) + 
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-5.png)<!-- -->

``` r
ggplot(lab6_data,aes(x=slope)) +  
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-6.png)<!-- -->

``` r
ggplot(lab6_data,aes(x=elevation)) +  
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-7.png)<!-- -->

-LST: fairly normal, slight right skew

-NDVI: left skew

-Impervious Surface: kind of normal but with a some large left outliers

-Tree Cover Pct: left skewed

-Precipitation: very left!

-Slope: also very left

-Elevation: again, very left skewed

**Question 2** *Use tmap to map these same variables using “fisher” as
the classification method/style. For an extra challenge, use
`tmap_arrange` to plot all maps in a single figure.*

``` r
tmap_mode("plot") #maybe change to dots to render within the QMD
```

    ## ℹ tmap modes "plot" - "view"
    ## ℹ toggle with `tmap::ttm()`

``` r
tm1<-tm_shape(lab6_data)+
  tm_fill(fill="lst_c", fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)

tm2<-tm_shape(lab6_data)+
  tm_polygons(fill="ndvi",fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)


tm3<-tm_shape(lab6_data)+
  tm_polygons(fill="impervious_pct", fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)


tm4<-tm_shape(lab6_data)+
  tm_polygons(fill="tree_cover_pct", fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)


tm5<-tm_shape(lab6_data)+
  tm_polygons(fill="prism_ppt_mm", fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)


tm6<-tm_shape(lab6_data)+
  tm_polygons(fill="slope", fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)


tm7<-tm_shape(lab6_data)+
  tm_polygons(fill="elevation", fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)

maps<-tmap_arrange(tm1,tm2,tm3,tm4,tm5,tm6,tm7, ncol=4)

png("lab6_maps.png", width=16, height=8, units="in", res=150)
print(maps)
```

    ## [`tm_scale_intervals()`] Variable(s) "fill" contains positive and negative
    ## values, so midpoint is set to 0. Set midpoint = NA to show the full range of
    ## visual values.
    ## This message is displayed once per session.

``` r
dev.off()
```

    ## quartz_off_screen 
    ##                 2

``` r
print(maps)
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

Higher surface temperatures are concentrated in the eastern and southern
part of the study area. Vegetation, precipitation, slope, and and tree
cover seem to have an inverse relationship with surface temperature, and
elevation seems to have a positive correlation with surface
temperatures. There does not seem to be much of a spatial pattern with
impervious surfaces, but it seems as though impervious services are more
present in urban areas (shocking!) and also follow interstate 5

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
imperv_model<-lm(lst_c~impervious_pct, data=lab6_data)
summary(imperv_model)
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
tree_cover_model<-lm(lst_c~tree_cover_pct, data=lab6_data)
summary(tree_cover_model)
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
precip_model<-lm(lst_c~prism_ppt_mm, data=lab6_data)
summary(precip_model)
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
slope_model<-lm(lst_c~slope, data=lab6_data)
summary(slope_model)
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
elev_model<-lm(lst_c~elevation, data=lab6_data)
summary(elev_model)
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

NDVI: The vegetation variable is significant, and for every one unit
increase in vegetation (whatever unit that might be), land surface
temperature goes down by about 25ºC. Our multiple R^2 is 0.4776, meaning
this model explains around 47.76% of variance in temperatures are
explained by vegetation levels.

Impervious surface: This variable is also significant. For every unit of
increase in percentage of impervious surfaces, land surface temperature
goes up by about 0.05ºC. Our multiple R^2 is 0.0484, meaning only 4.84%
of variance in temperatures are explained by the percentage of
impervious surfaces in a pixel

Tree cover: This variable is significant. For every unit increase in
percentage of tree cover, land surface temperatures go down by 0.376ºC.
Our multiple R^2 is 0.5869, meaning that 58.69% of the variance in land
surface temperatures are explained by tree cover. This variable is very
similar to the NDVI variable, as they are measuring very similar things.

Precipitation: This variable is significant. For every millimeter
increase in precipitation, we see land surface temperatures decrease by
0.149ºC. Our R^2 is 0.2952, meaning 29.52% of variance in land surface
temperatures are explained by precipitation amounts

Slope: This variable is significant. For every degree increase in slope,
land surface temperature decreases by 0.565ºC. The R^2 is 0.1306,
meaning 13.06% of variance in temperatures can be explained by slope

Elevation: This variable is significant, but it has the least amount of
explanatory power in the model. There is a positive relationship between
elevation and slope, meaning that when elevation increases, temperature
also increases, but extremely modestly. The R^2 is only at 0.0177,
meaning only 1.77% of the variance in temperatures can be explained by
elevation.

**Question 5** *Create a multivariate regression model with the
variables of interest, choosing EITHER NDVI or tree cover (but not
both), since both measure vegetation. You may also choose to leave out
any variables that were insignificant in Q4. Use the univariate models
as your guide. Print the summary of the model.*

``` r
big_model<-lm(lst_c~ndvi+impervious_pct+prism_ppt_mm+slope+elevation,data=lab6_data)
summary(big_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ ndvi + impervious_pct + prism_ppt_mm + slope + 
    ##     elevation, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -26.6163  -2.1761   0.1061   2.2683  17.6186 
    ## 
    ## Coefficients:
    ##                  Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)     5.595e+01  1.959e-01  285.65   <2e-16 ***
    ## ndvi           -2.485e+01  3.428e-01  -72.50   <2e-16 ***
    ## impervious_pct -6.315e-02  2.038e-03  -30.98   <2e-16 ***
    ## prism_ppt_mm   -3.558e-02  2.080e-03  -17.10   <2e-16 ***
    ## slope          -4.219e-01  1.034e-02  -40.80   <2e-16 ***
    ## elevation       4.215e-03  1.517e-04   27.79   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 3.941 on 11831 degrees of freedom
    ## Multiple R-squared:  0.6099, Adjusted R-squared:  0.6098 
    ## F-statistic:  3700 on 5 and 11831 DF,  p-value: < 2.2e-16

**Question 6** *Summarize the results of the multivariate model. What
are the direction, magnitude, and significance of each coefficient? How
did it change from the univariate models you created in Q4 (if at all)?
What do the R2 and F-statistic values tell you about overall model fit?*

Each coefficient is significant, having a p-value of \<2e-16. All of the
coefficients had a negative relationship with land surface temperatures
other than elevation. With increases in NDVI, we see a decrease in
temperature by 24.85ºC. The relationship between vegetation and land
surface temperatures had the highest magnitude of any of the
coefficients. Impervious surface percentage, precipitation, slope, and
elevation all have modest magnitudes in their relationship with land
surface temperatures compared to NDVI. Our R^2 of 0.6099 shows us that
60.99% of the variance in land surface temperatures can be explained by
this model. Our F statistic shows that our model is statistically
significant, with a value of 3700 on 5 and 11831 DF and a p-value of \<
2.2e-16. This model together explains more than any one singular
variable, so it is a better fit than just looking at individual
variables.

**Question 7** *Use a histogram and a map to assess the normality of
residuals and any spatial autocorrelation. Summarise any notable
patterns that you see.*

``` r
lab6_data$residuals<-residuals(big_model)

ggplot(lab6_data,aes(x=residuals)) +
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
tm_shape(lab6_data)+
  tm_fill(fill="residuals",fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-2.png)<!-- -->

``` r
tm_shape(lab6_data)+
  tm_dots("residuals", size=0.5)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-3.png)<!-- -->

The residuals seem to be normally distributed, with the residuals being
centered near zero on the histogram. Without running a Moran’s I or any
other spatial autocorrelation test, it seems just from looking at the
map that there is some degree of positive spatial autocorrelation.
Residuals with low values are typically surrounded by other low value
residuals, and the same for high value residuals. I see clustering of
higher value residuals in southern California, as well as northeastern
Oregon and Washington, whereas I see clustering on the other end closer
to the coast of California and in the middle of Washington and Oregon.

**Question 8** *Assess any issues with multicollinearity or
heteroskedastity in this model using the techniques shown in class. Run
the appropriate tests and explain what their results show you.*

``` r
vif(big_model) #multicollinearity
```

    ##           ndvi impervious_pct   prism_ppt_mm          slope      elevation 
    ##       2.720773       2.135958       1.744933       1.324816       1.345852

``` r
bptest(big_model) #heteroskedasticity
```

    ## 
    ##  studentized Breusch-Pagan test
    ## 
    ## data:  big_model
    ## BP = 244.91, df = 5, p-value < 2.2e-16

All of the values generated in the vif test are below 5, meaning that
there is no severe multicollinearity among the different coefficients we
are measuring. With the Breusch-Pagan test, we can see that we have a
very small p-value, meaning that there is some heteroskedasticity and
that the residual variance is not constant across different variables.
This could affect things like our standard error, confidence intervals,
or p-values.

**Question 9** *How would you summarise the results of this model in a
sentence or two? In addition, looking at the full model and your
diagnostics, do you feel this is a model that provides meaningful
results? Explain your answer. As part of your answer, consider that NDVI
(or tree cover), impervious surface, and LST are all derived from
satellite data, and that neighboring tracts tend to have similar values.
How might each of these affect how you interpret the model?*

Across tracts in California, Oregon, and Washington during summer 2021,
higher vegetation (ndvi), greater precipitation, and steeper slopes are
associated with lower land surface temperature, while higher elevation
is associated with slightly higher LST, with our model accounting for
around 61% of variation in land surface temperatures. I think this model
provides some meaningful results, however because the residuals show
some spatial autocorrelation and heteroskedasticity, our standard errors
and p-values might not be entirely accurate. While I’m not overly
familiar with the effects that satellite based data have on models, I
would expect satellite data to have a higher degree of spatial
autocorrelation or a higher degree of error as some colors or other
things within the satellite imagery might be ambiguous or harder to
interpret. There is always a chance that the model processing these
images in the first place could have some error, possibly leading to
skewed results or values. This error could be caused by differences in
resolutions or maybe even weather conditions making it hard to measure.

**Disclosure of assistance:** *Besides class materials, what other
sources of assistance did you use while completing this lab? These can
include input from classmates, relevant material identified through web
searches (e.g., Stack Overflow), or assistance from ChatGPT or other AI
tools. How did these sources support your own learning in completing
this lab?*

Question 4 maps - used google gemini responses to figure out how to make
it run faster and settled on using the png() function. Camryn and I
compared our answers at home before submitting (so not really help I
guess, we just found that we had the same answers in the lab). I used
various webpages to help learn more about fct_relevel() and to try and
brush up on multicollinearity and heteroskedasticity. I also used our
class notes and readings to review how to interpret my results.

**Lab reflection:** *How do you feel about the work you did on this lab?
Was it easy, moderate, or hard? What were the biggest things you learned
by completing it?*

I felt like the content of this lab was fairly easy, but the hard part
is trying to interpret results. I feel like I got a pretty basic
understanding of my models and was able to interpret them well, but I
have a feeling that there are some gaps in my knowledge. I still do not
feel super confident in interpreting heteroskedasticity or
multicollinearity results, and so I was uncertain about my
interpretations due to that. I feel like while I have a good basis for
interpreting statistical results, I could definitely go more in depth
and get a deeper understanding of what these tests are saying. If you
have time (even if over email) I would love to know what was maybe
missing in this lab or what I could expand upon in my analysis.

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

``` r
table(lab6_data$nlcd_label) #I counted the number of occurrences of each category, because after brushing up on reference categories, I wanted to pick the most frequently occurring category, which in this case is "Developed, medium". There is a good bit of variation among these categories so I decided to use the largest
```

    ## 
    ##                Barren      Cultivated crops      Deciduous forest 
    ##                    30                   273                    36 
    ##       Developed, high        Developed, low     Developed, medium 
    ##                   841                  2730                  5252 
    ## Developed, open space      Evergreen forest             Grassland 
    ##                  1390                   467                   190 
    ##   Herbaceous wetlands          Mixed forest            Open water 
    ##                    11                    83                    58 
    ##           Pasture/hay           Shrub/scrub        Woody wetlands 
    ##                    74                   393                     9

``` r
lab6_nlcd_data<-lab6_data %>%
  mutate(nlcd_label=fct_relevel(nlcd_label,"Developed, medium"))

nlcd_model<-lm(lst_c~ndvi+impervious_pct+prism_ppt_mm+slope+elevation+nlcd_label,data=lab6_nlcd_data)
summary(nlcd_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ ndvi + impervious_pct + prism_ppt_mm + slope + 
    ##     elevation + nlcd_label, data = lab6_nlcd_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -27.1437  -2.1267   0.0611   2.1566  16.7505 
    ## 
    ## Coefficients:
    ##                                   Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                      5.543e+01  2.546e-01 217.691  < 2e-16 ***
    ## ndvi                            -2.373e+01  3.678e-01 -64.521  < 2e-16 ***
    ## impervious_pct                  -5.843e-02  3.024e-03 -19.323  < 2e-16 ***
    ## prism_ppt_mm                    -3.174e-02  2.061e-03 -15.401  < 2e-16 ***
    ## slope                           -3.715e-01  1.069e-02 -34.757  < 2e-16 ***
    ## elevation                        4.562e-03  1.535e-04  29.728  < 2e-16 ***
    ## nlcd_labelBarren                 1.001e+00  7.206e-01   1.389 0.164789    
    ## nlcd_labelCultivated crops      -6.353e-01  2.788e-01  -2.279 0.022693 *  
    ## nlcd_labelDeciduous forest      -3.319e+00  6.573e-01  -5.049 4.51e-07 ***
    ## nlcd_labelDeveloped, high       -2.318e+00  1.553e-01 -14.922  < 2e-16 ***
    ## nlcd_labelDeveloped, low         2.554e-02  1.026e-01   0.249 0.803455    
    ## nlcd_labelDeveloped, open space -4.221e-01  1.501e-01  -2.812 0.004925 ** 
    ## nlcd_labelEvergreen forest      -3.808e+00  2.552e-01 -14.924  < 2e-16 ***
    ## nlcd_labelGrassland              1.199e+00  3.220e-01   3.723 0.000198 ***
    ## nlcd_labelHerbaceous wetlands   -5.211e+00  1.156e+00  -4.510 6.56e-06 ***
    ## nlcd_labelMixed forest          -1.808e+00  4.501e-01  -4.017 5.94e-05 ***
    ## nlcd_labelOpen water            -7.375e+00  5.142e-01 -14.342  < 2e-16 ***
    ## nlcd_labelPasture/hay           -2.567e+00  4.691e-01  -5.472 4.53e-08 ***
    ## nlcd_labelShrub/scrub            3.169e-01  2.623e-01   1.208 0.227068    
    ## nlcd_labelWoody wetlands        -8.243e+00  1.277e+00  -6.453 1.14e-10 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 3.795 on 11817 degrees of freedom
    ## Multiple R-squared:  0.6389, Adjusted R-squared:  0.6383 
    ## F-statistic:  1100 on 19 and 11817 DF,  p-value: < 2.2e-16

``` r
lab6_nlcd_data$residuals<-residuals(nlcd_model)

ggplot(lab6_nlcd_data,aes(x=residuals)) +
  geom_histogram()
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
tm_shape(lab6_nlcd_data)+
  tm_fill(fill="residuals",fill.scale=tm_scale_intervals(style="fisher"), col_alpha=0)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-9-2.png)<!-- -->

Writeup:

Not much changes about the continuous variables, they all keep the same
direction as the previous model, and their magnitudes only change
slightly. The overall model fit is better with the addition of the NLCD
variable, with our model R^2 going from 60.99% to 63.89%. Our F
statistic also shows an improvement in fit. Compared to developed,
medium density land, a lot of land classes have lower estimated land
surface temperature values. High density developed land even has a lower
land surface temperature. The only land classes that have a similar or
higher land surface temperature value are grassland, low density
developed, barren, and shrub/scrub. However, the only one of these that
is statistically significant is Grassland.
