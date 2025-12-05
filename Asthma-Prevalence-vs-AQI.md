Asthma Prevalence vs AQI
================
Ryan Colqui
2025-12-05

- [ABSTRACT](#abstract)
- [BACKGROUND](#background)
- [STUDY QUESTION and HYPOTHESIS](#study-question-and-hypothesis)
  - [Questions](#questions)
  - [Hypothesis](#hypothesis)
  - [Prediction](#prediction)
- [METHODS/RESULTS](#methodsresults)
  - [Air Quality Index table](#air-quality-index-table)
  - [Histogram](#histogram)
  - [1st Analysis](#1st-analysis)
  - [2nd Analysis](#2nd-analysis)
  - [Interpretation of 1st analysis](#interpretation-of-1st-analysis)
  - [Interpretation of 2nd analysis](#interpretation-of-2nd-analysis)
- [DISCUSSION](#discussion)
- [CONCLUSION](#conclusion)
- [REFERENCES](#references)

# ABSTRACT

We investigated whether “poor” outdoor air quality is associated with
higher asthma prevalence across U.S. states. Using 2022 data from the
EPA Air Quality System, we calculated the proportion of poor air quality
days for each state and paired these values with 2022 adult asthma
prevalence estimates from the CDC. We then tested our hypothesis with a
simple linear regression and a Pearson correlation between poor-air days
and asthma prevalence. We failed to prove our hypothesis as more
polluted states would have higher asthma rates, we found a weak but
statistically significant negative relationship (r ≈ −0.28, p ≈ 0.05).
States with more poor-air days tended to report slightly lower asthma
prevalence. California, for example, had relatively high pollution but
among the lowest asthma rates, while states with cleaner air such as
Vermont and New Hampshire showed some of the highest asthma prevalence.
These results suggest that state-level outdoor air quality alone does
not explain variation in asthma prevalence and that other factors such
as indoor exposures, healthcare access, smoking, climate, and reporting
practices likely play a larger role.

# BACKGROUND

Asthma is a lung condition that causes difficulty in breathing due to
constricted airways in the lungs. Severity of the condition differs from
person to person with some only experiencing minor inconveniences while
others can experience debilitating and life-threatening challenges from
the disease (American Academy of Allergy, Asthma & Immunology, n.d.).
Poor air quality can impact those who suffer from asthma by causing
their condition to worsen and trigger attacks (Tee-Melegrito, 2023). Due
to this, it is possible that air quality can affect the prevalence of
asthma per state. We hypothesize that states that have a higher amounts
of poor air quality days will have a higher prevalence of asthma. We
predict that California will have the most poor air quality days and
because of that they will also have the highest rates of asthma compared
to other states.

``` r
# Load the data
air_data <- data.frame(
  State = c("Alabama", "Alaska", "Arizona", "Arkansas", "California", "Colorado", "Connecticut", "Delaware", "Florida", "Georgia", "Hawaii", "Idaho", "Illinois", "Indiana", "Iowa", "Kansas", "Kentucky", "Louisiana", "Maine", "Maryland", "Massachusetts", "Michigan", "Minnesota", "Mississippi", "Missouri", "Montana", "Nebraska", "Nevada", "New Hampshire", "New Jersey", "New Mexico", "New York", "North Carolina", "North Dakota", "Ohio", "Oklahoma", "Oregon", "Pennsylvania", "Rhode Island", "South Carolina", "South Dakota", "Tennessee", "Texas", "Utah", "Vermont", "Virginia", "Washington", "West Virginia", "Wisconsin", "Wyoming"),
  Poor_Air = c(0.27, 0.12, 0.33, 0.3, 0.46, 0.25, 0.22, 0.31, 0.24, 0.3, 0.03, 0.28, 0.34, 0.25, 0.27, 0.29, 0.23, 0.29, 0.08, 0.19, 0.23, 0.24, 0.14, 0.31, 0.22, 0.19, 0.1, 0.25, 0.1, 0.27, 0.22, 0.16, 0.2, 0.17, 0.25, 0.34, 0.29, 0.31, 0.16, 0.25, 0.15, 0.23, 0.33, 0.29, 0.13, 0.12, 0.24, 0.16, 0.2, 0.15),
  Asthma = c(9.6, 10.7, 9.7, 10.5, 8.7, 10.8, 12.4, 9.9, 9.3, 9.6, 9.1, 11.1, 8.7, 11, 9.7, 10.7, 10.8, 10, 13.1, 10.4, 11.3, 11.9, 9.9, 9.4, 10.4, 11.7, 8.1, 10.1, 13.1, 8.9, 10.4, 10.3, 9.2, 10.4, 11.4, 12.3, 11.5, 10.1, 13.3, 9, 8.3, 11.7, 7.9, 11, 12.9, 9.9, 10.9, 12.9, 10.9, 10.5)
)
```

``` r
# Use the existing air_data from our environment
# Convert to appropriate format and calculate percentages
df <- data.frame(
  State = air_data$State,
  asthma_pct = air_data$Asthma,
  poor_air_pct = air_data$Poor_Air * 100  # Convert proportion to percentage
)

# Sort by asthma percentage (descending)
df <- df[order(-df$asthma_pct), ]

# Set up plotting parameters
par(mar = c(5, 10, 4, 6))  # Adjust margins for state names
y_pos <- 1:nrow(df)  # Y positions for bars

# Create empty plot
plot(0, 0, type = "n", 
     xlim = c(0, 50), 
     ylim = c(0.5, nrow(df) + 0.5),
     xlab = "Percent", 
     ylab = "",
     main = "Adults with Current Asthma vs. Poor-Air Days by State\n(Ranked by Asthma %)",
     yaxt = "n")  # No default y-axis

# Add asthma bars (blue)
barplot_height <- df$asthma_pct
rect(xleft = 0, ybottom = y_pos - 0.3, 
     xright = barplot_height, ytop = y_pos + 0.3,
     col = "lightblue", border = NA)

# Add air quality bars (red) - offset slightly
barplot_height_air <- df$poor_air_pct
rect(xleft = 0, ybottom = y_pos - 0.3 + 0.6, 
     xright = barplot_height_air, ytop = y_pos + 0.3 + 0.6,
     col = "lightcoral", border = NA)

# Add state names
axis(2, at = y_pos, labels = df$State, las = 1, cex.axis = 0.6)

# Add legend
legend("bottomright", 
       legend = c("Adults with Current Asthma (%)", "Poor Air Quality Days (%)"),
       fill = c("lightblue", "lightcoral"),
       cex = 0.8,
       bty = "n")
```

<figure>
<img
src="Asthma-Prevalence-vs-AQI_files/figure-gfm/asthma-ranked-bars-1.png"
alt="Adults with Current Asthma vs. Poor-Air Days by State (ranked by Asthma %)" />
<figcaption aria-hidden="true">Adults with Current Asthma vs. Poor-Air
Days by State (ranked by Asthma %)</figcaption>
</figure>

# STUDY QUESTION and HYPOTHESIS

## Questions

Does air quality effect the prevalence of asthma per state?

## Hypothesis

The states with the highest amounts of poor air quality days will also
have higher prevalence of asthma.

## Prediction

California will have the highest prevelance of asthma because of its
high amounts of poor air quality days.

# METHODS/RESULTS

We used data sets provided from the United states Environmental
Protection Agency (EPA). EPA gathered annual data from each county
within each state to present an Air Quality Index (AQI). The AQI is
calculated using each day for each monitor for the Criteria Gases and
PM10 and PM2.5 (FRM and non FRM). We used the AQI that was produced from
the data collected from 2022 and compared it to the CDC’s Asthma data
collected in 2022. They screened the population per state and recorded
who had asthma. To get the calculate the proportion of poor air quality
days, the total days recorded was subtracted from the “Good days” to get
the total number of poor air quality days. With this, we then divided
the poor air quality days divide the total amount of days recorded to
give us our proportion of poor air quality days. We did this to each of
the counties in a state and produced an average per state. With the data
gathered, we ran some statistical tests such as a Linear Regression and
a Pearson correlation test.

## Air Quality Index table

<img src="AQI Table.png" width="2138" />

The US Environmental Protection Agency (EPA) uses the US Air Quality
Index (AQI) to measure and report outdoor air quality. The AQI includes
six categories, each based on a range of index values. The higher the
AQI value, the greater the air pollution, and the worse the air quality.
We used this when acquiring the proportions.

## Histogram

``` r
# Set up side-by-side plots
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2))

# Histogram with density curve for Asthma
hist(df$asthma_pct, 
     breaks = 15,
     main = "Distribution of Asthma Prevalence",
     xlab = "Adults with Current Asthma (%)",
     ylab = "Density",
     col = "cyan",
     border = "black",
     freq = FALSE,
     xlim = c(0, max(df$asthma_pct) + 2))

# Add density curve
lines(density(df$asthma_pct), col = "black", lwd = 2)


# Histogram with density curve for Poor Air Quality
hist(df$poor_air_pct, 
     breaks = 15,
     main = "Distribution of Poor Air Quality Days",
     xlab = "Poor Air Quality Days (%)",
     ylab = "Density",
     col = "red",
     border = "black",
     freq = FALSE,
     xlim = c(0, max(df$poor_air_pct) + 5))

# Add density curve
lines(density(df$poor_air_pct), col = "black", lwd = 2)
```

![](Asthma-Prevalence-vs-AQI_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

``` r
# Reset plotting parameters
par(mfrow = c(1, 1))
```

This is a Histogram that shows the distribution of Asthma prevalence and
the Distribution of poor air quality days.

## 1st Analysis

``` r
## 1st Analysis: Linear Regression - Air Quality vs Asthma Rates

# Convert Poor_Air from proportion to percentage
air_data$Poor_Air_Percent <- air_data$Poor_Air * 100

# Scatter plot with regression line
plot(air_data$Poor_Air_Percent, air_data$Asthma,
     xlab = "Percentage of Poor Air Quality Days",
     ylab = "Asthma Rate (%)",
     main = "Air Quality vs Asthma Rates by State",
     pch = 16, col = "blue", cex = 1.2)

# Add regression line
model <- lm(Asthma ~ Poor_Air_Percent, data = air_data)
abline(model, col = "red", lwd = 2)

# Calculate statistics
correlation <- cor(air_data$Poor_Air_Percent, air_data$Asthma)
r_squared <- summary(model)$r.squared
p_value <- summary(model)$coefficients[2,4]

# Create comprehensive results table
regression_stats <- data.frame(
  Statistic = c("Correlation Coefficient", "R-squared", "Adjusted R-squared", 
                "Overall Model p-value", "Regression p-value", "Observations"),
  Value = c(round(correlation, 3),
            round(r_squared, 3),
            round(summary(model)$adj.r.squared, 3),
            round(pf(summary(model)$fstatistic[1], summary(model)$fstatistic[2], 
                     summary(model)$fstatistic[3], lower.tail = FALSE), 4),
            round(p_value, 4),
            nrow(air_data))
)


# Create coefficients table
coefficients_table <- data.frame(
  Term = c("Intercept", "Poor Air Quality (%)"),
  Estimate = c(round(coef(model)[1], 3), round(coef(model)[2], 3)),
  Std_Error = c(round(summary(model)$coefficients[1,2], 3), 
                round(summary(model)$coefficients[2,2], 3)),
  t_value = c(round(summary(model)$coefficients[1,3], 3), 
              round(summary(model)$coefficients[2,3], 3)),
  p_value = c(round(summary(model)$coefficients[1,4], 4), 
              round(summary(model)$coefficients[2,4], 4))
)


# Add clean statistics to plot
legend("topright", 
       legend = c(paste("r =", round(correlation, 3)),
                  paste("R² =", round(r_squared, 3)),
                  paste("p =", ifelse(p_value < 0.001, "< 0.001", round(p_value, 3)))),
       bty = "n", cex = 0.9)
```

![](Asthma-Prevalence-vs-AQI_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

## 2nd Analysis

``` r
## Pearson Correlation Analysis

# Calculate Pearson correlation
cor_test <- cor.test(air_data$Poor_Air, air_data$Asthma, method = "pearson")

# Create correlation results table
correlation_table <- data.frame(
  Statistic = c("Pearson Correlation Coefficient", 
                "95% Confidence Interval Lower",
                "95% Confidence Interval Upper",
                "t-statistic",
                "Degrees of Freedom",
                "p-value",
                "Sample Size"),
  Value = c(round(cor_test$estimate, 3),
            round(cor_test$conf.int[1], 3),
            round(cor_test$conf.int[2], 3),
            round(cor_test$statistic, 3),
            cor_test$parameter,
            ifelse(cor_test$p.value < 0.001, "< 0.001", round(cor_test$p.value, 4)),
            nrow(air_data))
)

# Display correlation results
knitr::kable(correlation_table, caption = "Pearson Correlation Analysis")
```

| Statistic                       |   Value |
|:--------------------------------|--------:|
| Pearson Correlation Coefficient | -0.2790 |
| 95% Confidence Interval Lower   | -0.5170 |
| 95% Confidence Interval Upper   | -0.0010 |
| t-statistic                     | -2.0130 |
| Degrees of Freedom              | 48.0000 |
| p-value                         |  0.0497 |
| Sample Size                     | 50.0000 |

Pearson Correlation Analysis

## Interpretation of 1st analysis

In our first statistical analysis, A scatterplot of the percentage of
poor air quality days and the prevalence of adult asthma by state, with
a linear regression line. The linear regression line has a slope of
-0.279, indicating a negative correlation between the two variables. A
p-value of \<.05 shows a statistically significant correlation.

## Interpretation of 2nd analysis

The Pearson correlation shows a weak negative relationship between the
proportion of poor air quality days and adult asthma prevalence across
states (r = -0.279, n = 50). In this data set, states with more poor air
days tend to have slightly lower reported asthma prevalence, which is
the opposite of what we might expect biologically.

The 95% confidence interval just barely excludes zero (−0.517 to
−0.001), and the p-value is 0.0497, so this result is statistically
significant but right on the edge of the conventional 0.05 cutoff. It
likely reflects the influence of other factors such as healthcare
access, reporting differences, smoking rates, urban vs. rural
populations rather than a true protective effect of poor air quality.

# DISCUSSION

The statistical analyses that we did, failed to support our hypothesis
which is “The states with the highest amounts of poor air quality days
will also have higher prevalence of asthma.”. The data instead showed us
that there was a statistically significant negative correlation as shown
in our first analysis. This tells us that there is a low pollution group
actually had higher mean asthma rate when comparing it to a high
pollution group. We initially predicted that the state of California
will have prevalence of asthma out of the fifty states. Surprisingly,
our analyses showed us that California is actually the lowest asthma
rates with a 8.7%. Our data also shows that states like Rhode Island,
New Hampshire, and Vermont typically have the lowest amount of poor air
quality days yet, report the highest percentages of Asthma with the high
being 13.3%. We also got roughly an 8.8% R-squared value meaning that
theres roughly 90% of other confounding factors that are in play.

# CONCLUSION

With the data and analyses produced, we can see that state-level outdoor
air quality is not the determining factor of asthma prevalence. Asthma
rates has many other factors that play a role in its prevalence. A
couple of examples are; The indoor environment, this can be mold, dust,
and poor sanitation areas. Climate and Geography, this can be Humidity,
temperature, and the intensity of seasonal allergens. Public Health
Practices and Reporting and this can be Regional differences in
diagnosis, health education, and public health campaigns. For future
studies to be able to gather a more accurate sample such as including
demographics a more individual-level data or to employ a multivariate
regression techniques that can isolate the effect of air quality while
controlling. Another reason why we could have these confounding factors
could be attributed to people not reporting to the CDC about their
asthma and if people have asthma, they will move out of the areas with
poor air quality. These are some things we should take into account when
we are looking at our results.

# REFERENCES

1.  American Academy of Allergy, Asthma & Immunology. (n.d.). Your
    questions answered on air pollution, wildfires and asthma.
    <https://www.aaaai.org/tools-for-the-public/conditions-library/asthma/your-questions-answered-on-air-pollution-and-asthma>

2.  Centers for Disease Control and Prevention. (2024, August 20).
    Asthma surveillance data.
    <https://www.cdc.gov/asthma-data/about/index.html>

3.  Centers for Disease Control and Prevention. (2024, November 21).
    Most recent asthma data.
    <https://www.cdc.gov/asthma-data/about/most-recent-asthma-data.html>

4.  OpenAI. (2025). ChatGPT (Jan 2025 version) \[Large language model\].
    <https://chat.openai.com/>

5.  Tee-Melegrito, R. A. (2023, March 31). What to know about asthma and
    air pollution. Medical News Today.
    <https://www.medicalnewstoday.com/articles/asthma-and-air-pollution>

6.  U.S. Environmental Protection Agency. (n.d.). AirData: Download data
    files (Air Quality System data). Retrieved December 2, 2025, from
    <https://aqs.epa.gov/aqsweb/airdata/download_files.html>

7.  U.S. Environmental Protection Agency. (n.d.). Asthma and outdoor air
    pollution (EPA-452-F-04-002) \[Fact sheet\]. AirNow. Retrieved
    December 2, 2025, from
    <https://document.airnow.gov/asthma-and-outdoor-air-pollution.pdf>
