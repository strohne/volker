# Linear regression table

    Code
      model_metrics_tab(data, use_work, categorical = sd_gender, metric = sd_age)
    Output
      
      
      |Term               | estimate| ci low| ci high| standard beta| standard error|     t|     p| stars|
      |:------------------|--------:|------:|-------:|-------------:|--------------:|-----:|-----:|-----:|
      |(Intercept)        |     3.22|   2.35|    4.09|              |           0.44|  7.36| 0.000|   ***|
      |female (Reference) |         |       |        |              |               |      |      |      |
      |male               |    -0.16|  -0.72|    0.41|         -0.06|           0.28| -0.55| 0.582|      |
      |sd_age             |    -0.02|  -0.04|    0.00|         -0.18|           0.01| -1.83| 0.105|      |
      
      Adjusted significance p values with fdr method.
      
      
      
      |Item      | Partial Eta Squared| Sum of Squares| Df|    F|     p| stars|  VIF|
      |:---------|-------------------:|--------------:|--:|----:|-----:|-----:|----:|
      |sd_gender |                0.00|           0.58|  1| 0.30| 0.582|      | 1.02|
      |sd_age    |                0.03|           6.37|  1| 3.35| 0.140|      | 1.02|
      |Residuals |                    |         184.21| 97|     |      |      |     |
      
      Adjusted significance p values with fdr method.
      
      
      
      |Statistic                     |  value| stars|
      |:-----------------------------|------:|-----:|
      |Adjusted R squared            |   0.02|      |
      |Degrees of freedom            |      2|      |
      |Residuals' degrees of freedom |     97|      |
      |AIC                           | 352.88|      |
      |F                             |      2|      |
      |p                             |   0.14|      |

# Logistic regression table

    Code
      model_counts_tab(data, sd_gender, categorical = age_group, metric = use_work)
    Output
      
      
      |Term                      | estimate| standard error|     z|     p| odds ratio| or ci low| or ci high| stars|
      |:-------------------------|--------:|--------------:|-----:|-----:|----------:|---------:|----------:|-----:|
      |(Intercept)               |     0.56|           0.48|  1.15| 0.612|       1.75|      0.68|       4.60|      |
      |40 or younger (Reference) |         |               |      |      |           |          |           |      |
      |40+                       |     0.21|           0.42|  0.51| 0.612|       1.24|      0.54|       2.86|      |
      |use_work                  |    -0.10|           0.15| -0.67| 0.612|       0.90|      0.67|       1.22|      |
      
      Adjusted significance p values with fdr method.
      
      
      
      |Item      | Chi Squared| Df|     p| stars|  VIF|
      |:---------|-----------:|--:|-----:|-----:|----:|
      |age_group |        0.26|  1| 0.612|      | 1.04|
      |use_work  |        0.45|  1| 0.612|      | 1.04|
      
      Adjusted significance p values with fdr method.
      
      
      
      |Statistic                     |  value| stars|
      |:-----------------------------|------:|-----:|
      |McFadden's R squared          |   0.01|      |
      |Nagelkerke's R squared        |   0.01|      |
      |Degrees of freedom            |      2|      |
      |Residuals' degrees of freedom |     97|      |
      |AIC                           | 139.71|      |
      |BIC                           | 147.53|      |
      |Deviance                      | 133.71|      |
      |Null deviance                 |  134.6|      |
      |Chi Squared                   |   0.89|      |
      |p                             |   0.64|      |
      |AUC                           |   0.55|      |

