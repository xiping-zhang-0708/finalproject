# finalproject

## BST 260 Final Project

**Xiping Zhang \| Harvard T.H. Chan School of Public Health \| Fall
2026**

This project presents two independent statistical analyses of public
health datasets using reproducible data science workflows in R. The
analyses incorporate data preparation, exploratory data analysis,
regression modeling, statistical inference, model diagnostics, and
sensitivity analysis.

The project aims to investigate meaningful statistical associations
while emphasizing the importance of data provenance, model assumptions,
and the limitations of observational data.

## Analysis 1: BMI and Systolic Blood Pressure Among U.S. Adults

This analysis examines the association between body mass index (BMI) and
systolic blood pressure using NHANES data from 2009–2012.

After accounting for demographic and socioeconomic characteristics, BMI
was positively associated with systolic blood pressure. The association
also became weaker with increasing age, highlighting the importance of
considering potential effect modification.

![Estimated BMI associations at selected ages with participant-level
cluster-robust confidence
intervals](reference/figures/nhanes-bmi-age.png)

Estimated BMI associations at selected ages with participant-level
cluster-robust confidence intervals

[Read the full NHANES
analysis](https://xiping-zhang-0708.github.io/finalproject/articles/nhanes-analysis.html)

## Analysis 2: Foodborne and Waterborne Disease Outbreaks in the United States

This analysis investigates whether the expected number of reported
illnesses per outbreak differs between foodborne and waterborne
transmission modes using CDC outbreak surveillance data.

The primary adjusted negative binomial model did not identify a
statistically significant difference during 2009–2023. However,
sensitivity analyses revealed that the estimated association was
influenced by exceptionally large outbreaks and the inclusion of earlier
surveillance records.

![Sensitivity of the estimated association between transmission mode and
outbreak size](reference/figures/outbreak-sensitivity.png)

Sensitivity of the estimated association between transmission mode and
outbreak size

[Read the full outbreak
analysis](https://xiping-zhang-0708.github.io/finalproject/articles/outbreak-analysis.html)

## Project Resources

- [Original project
  proposal](https://xiping-zhang-0708.github.io/finalproject/articles/proposal.html)
- [GitHub repository](https://github.com/xiping-zhang-0708/finalproject)

The analysis source files and reproducible R code are available in the
`vignettes` directory of the GitHub repository.
