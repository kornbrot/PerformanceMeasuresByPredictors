Calculates measure + SEs for both continuous distributions like reaction time and theory of signal detection sensitivity proportion based measures  (d', c)

Three Shiny applications

Input.  Files (.csv OR .xlsx) with raw data comprising many values (trials) for columns: id, predictor 1, predictor 2, predictor 3, stimulus (2 possible values), response (same 2 values, rt (any continuous variable)

Output. Files (.csv AND .xlsx) with cellwise outputs with columns id, predictor 1, predictor 2, predictor 3 and estinated values of measures and their standard errors

SensitivityTool1 Measures are d', c, SE(d'), SE(c) https://kornbrot.shinyapps.io/SensitivityTool1/

RawDistributionTool2 Measures for (all trials, stimuluA, stimulusB, hits false alartmsn misses, correct rejects) are mnean, standard deciation, skew percentiles (5,10,25,50,75,90,95) followed by equivalent SEs Many columns, but user chooses according to their needs https://kornbrot.shinyapps.io/RawDistributionTool2/

DisplacedDistribution5-9 Measures for any or all of the theoretical distributions: displaced loglogistic, displaced normal, displaced gamma, displaced Wibbull, dispalced Wald paramaters, SEs, goodness of fit measures https://kornbrot.shinyapps.io/DisplacedDistribution5-9/

Tools are based on tested flexible R modules, e.g. rtdists that have many options and can only be used by people who know R.

These tools do NOT require any programming knowledge

They produce output that can be directly imported into standard ANOVA and other procedures in statistical packages such as JAMOVI (free), or SPSS (widely used commercial).

They aim to enable researchers who have no programming knowledge to apply theoretical models to domains such as word recognition an sensory perception
They enable researchers who have no programming knowledge to explore parameters beyond the mean such as the 95th percentile that are important for exploring extremes such as 95th percentile length of hospital stay or rainfal, or income. They can be used by students to explore their own data

Tools 5 - 9 can be used for economics, hydrology or any domain with skewed distribtuions far beyond human reaction time, for whihc they were originally developed

AI, chatgpt, was used to help create R script for the Shiny Tools. Results were checked on raw data file from Rafiei, F., & Rahnev, D. (2021). Qualitative speed-accuracy tradeoff effects that cannot be explained by the diffusion model under the selective influence assumption. Scientific Reports, 11(1), 45. https://doi.org/10.1038/s41598-020-79765-2

Results for Tool1 were checked against [EXCEL workbook ](https://www.icloud.com/iclouddrive/0b1nMLM6j9din-79ffixDOL_g#HypothesisTestsEffectsizeROC_Demo), Results for Tooll2 were checked against JAMOVI explorative. Results for tools 5-9 were checked against chatgpt results using Python, Results for 2 cells (id=1, tp =4, contrast =4; id=1, tp =5, contrast =5)

## Feedback and discussion

Comments, suggestions for improvements, discussion of the statistical methodology, and reports of errors are very welcome.

Please use [GitHub Issues](https://github.com/kornbrot/PerformanceMeasuresByPredictors/issues) to contribute.
