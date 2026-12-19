# s_surv_time works with default arguments

    Code
      res
    Output
      $median
      [1] 23.91143
      attr(,"label")
      [1] "Median"
      
      $median_ci
      [1] 18.25878 32.85945
      attr(,"label")
      [1] "95% CI"
      
      $quantiles
      [1]  9.822926 41.981812
      attr(,"label")
      [1] "25% and 75%-ile"
      
      $range_censor
      [1]  6.157775 78.913544
      attr(,"label")
      [1] "Range (censored)"
      
      $range_event
      [1]   0.07143141 154.08901021
      attr(,"label")
      [1] "Range (event)"
      
      $range
      [1]   0.07143141 154.08901021
      attr(,"label")
      [1] "Range"
      
      $median_ci_3d
      [1] 23.91143 18.25878 32.85945
      attr(,"label")
      [1] "Median (95% CI)"
      
      $quantiles_lower
      [1]  9.822926  5.628823 16.690121
      attr(,"label")
      [1] "25%-ile (95% CI)"
      
      $quantiles_upper
      [1] 41.98181 32.85945 53.41445
      attr(,"label")
      [1] "75%-ile (95% CI)"
      
      $range_with_cens_info
      [1]   0.07143141 154.08901021   0.00000000   0.00000000
      attr(,"label")
      [1] "Min - Max (with censoring)"
      

# s_surv_time works with customized arguments

    Code
      res
    Output
      $median
      [1] 23.91143
      attr(,"label")
      [1] "Median"
      
      $median_ci
      [1] 13.59124 37.97055
      attr(,"label")
      [1] "99% CI"
      
      $quantiles
      [1]  6.649204 51.094870
      attr(,"label")
      [1] "20% and 80%-ile"
      
      $range_censor
      [1]  6.157775 78.913544
      attr(,"label")
      [1] "Range (censored)"
      
      $range_event
      [1]   0.07143141 154.08901021
      attr(,"label")
      [1] "Range (event)"
      
      $range
      [1]   0.07143141 154.08901021
      attr(,"label")
      [1] "Range"
      
      $median_ci_3d
      [1] 23.91143 13.59124 37.97055
      attr(,"label")
      [1] "Median (99% CI)"
      
      $quantiles_lower
      [1]  6.649204  1.887860 12.771697
      attr(,"label")
      [1] "20%-ile (99% CI)"
      
      $quantiles_upper
      [1] 51.09487 37.97055       NA
      attr(,"label")
      [1] "80%-ile (99% CI)"
      
      $range_with_cens_info
      [1]   0.07143141 154.08901021   0.00000000   0.00000000
      attr(,"label")
      [1] "Min - Max (with censoring)"
      

# a_surv_time works with default arguments

    Code
      res
    Output
      RowsVerticalSection (in_rows) object print method:
      ----------------------------
                     row_name        formatted_cell indent_mod
      1                median                  24.8          0
      2             median_ci        (21.10, 31.35)          0
      3          median_ci_3d 24.76 (21.10 - 31.35)          0
      4             quantiles           10.8 - 47.6          0
      5       quantiles_lower  10.81 (6.65 - 13.43)          0
      6       quantiles_upper 47.60 (39.27 - 57.82)          0
      7          range_censor           0.8 to 78.9          0
      8           range_event          0.1 to 155.5          0
      9                 range           0.1 - 155.5          0
      10 range_with_cens_info          0.1 to 155.5          0
                          row_label
      1                      Median
      2               Median 95% CI
      3             Median (95% CI)
      4             25% and 75%-ile
      5            25%-ile (95% CI)
      6            75%-ile (95% CI)
      7            Range (censored)
      8               Range (event)
      9                   Min - Max
      10 Min - Max (with censoring)

# a_surv_time works with customized arguments

    Code
      res
    Output
      RowsVerticalSection (in_rows) object print method:
      ----------------------------
         row_name formatted_cell indent_mod       row_label
      1 median_ci  13.59 / 37.97          3 median conf int
      2 quantiles   6.65 / 51.09          0 20% and 80%-ile
      3     range    0.1 - 154.1          0       Min - Max

# surv_time works with default arguments

    Code
      res
    Output
                                  ARM A          ARM B          ARM C    
      ———————————————————————————————————————————————————————————————————
      Survival Time (Months)                                             
        Median                     32.0           23.9           20.8    
          95% CI               (22.5, 49.3)   (18.3, 32.9)   (12.9, 26.0)
        25% and 75%-ile         17.4, 65.3     9.8, 42.0      7.3, 37.1  
        Range                  0.3 to 155.5   0.1 to 154.1   0.6 to 80.7 

# surv_time works with customized arguments

    Code
      res
    Output
                                                        ARM A                          ARM B                          ARM C           
      ————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————
      ASIAN                                                                                                                           
        SEX                                                                                                                           
          F                                                                                                                           
            Responders                                12 (54.5%)                     19 (79.2%)                    15 (100.0%)        
            95% CI (Wald, with correction)           (31.5, 77.6)                   (60.8, 97.5)                  (96.7, 100.0)       
          M                                                                                                                           
            Responders                                8 (50.0%)                      12 (63.2%)                     8 (57.1%)         
            95% CI (Wald, with correction)           (22.4, 77.6)                   (38.8, 87.5)                  (27.6, 86.6)        
        Survival Time (Months)                                                                                                        
          Median                                         49.3                           24.0                          14.0            
            90% CI                           (33.389672888, 57.819064351)   (18.258783466, 32.859451176)   (9.937914758, 25.857362780)
          Median (90% CI)                       49.31 (33.39 - 57.82)          24.04 (18.26 - 32.86)          13.98 (9.94 - 25.86)    
          40% and 60%-ile                            33.4 - 53.4                    18.3 - 28.2                    10.1 - 24.9        
          40%-ile (90% CI)                      33.39 (31.68 - 54.69)           18.26 (9.82 - 24.16)          10.10 (5.65 - 24.87)    
          60%-ile (90% CI)                        53.40 (46.51 - NA)           28.22 (23.75 - 42.69)          24.87 (13.98 - 39.27)   
          Range (censored)                           0.8 to 63.5                    6.2 to 78.9                    4.1 to 40.0        
          Range (event)                              0.7 to 155.5                   0.1 to 154.1                   0.6 to 80.7        
          Range                                      0.7 - 155.5                    0.1 - 154.1                    0.6 - 80.7         
          Min - Max (with censoring)                 0.7 to 155.5                   0.1 to 154.1                   0.6 to 80.7        
      WHITE                                                                                                                           
        SEX                                                                                                                           
          F                                                                                                                           
            Responders                                5 (83.3%)                      4 (80.0%)                      3 (75.0%)         
            95% CI (Wald, with correction)          (45.2, 100.0)                  (34.9, 100.0)                  (20.1, 100.0)       
          M                                                                                                                           
            Responders                                4 (80.0%)                      7 (100.0%)                     5 (71.4%)         
            95% CI (Wald, with correction)          (34.9, 100.0)                  (92.9, 100.0)                  (30.8, 100.0)       
        Survival Time (Months)                                                                                                        
          Median                                         26.2                           19.4                          24.8            
            90% CI                             (16.84313612,        NA)      (13.59123986, 67.58305271)      (4.95981395,        NA)  
          Median (90% CI)                         26.18 (16.84 - NA)           19.37 (13.59 - 67.58)            24.76 (4.96 - NA)     
          40% and 60%-ile                            19.8 - 31.3                    16.7 - 38.0                    12.9 - 24.8        
          40%-ile (90% CI)                        19.84 (5.54 - NA)            16.69 (12.37 - 41.98)          12.91 (2.67 - 32.89)    
          60%-ile (90% CI)                        31.35 (19.84 - NA)             37.97 (16.69 - NA)            24.76 (12.91 - NA)     
          Range (censored)                           31.7 to 47.7                    8.3 to 8.3                   12.0 to 52.4        
          Range (event)                              0.7 to 65.3                    2.9 to 75.2                    1.0 to 32.9        
          Range                                       0.7 - 65.3                     2.9 - 75.2                  1.0 - 52.4 {1}       
          Min - Max (with censoring)                 0.7 to 65.3                    2.9 to 75.2                    1 to 52.4+         
      ————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————
      
      {1} - Censored observation: range maximum
      ————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————————
      

# surv_time works with referential footnotes

    Code
      res
    Output
                               ARM A              ARM B              ARM C              All       
      ————————————————————————————————————————————————————————————————————————————————————————————
      Time to Event                                                                               
        Median                  32.0               23.9              20.8               24.9      
          95% CI            (22.6, 53.4)       (18.3, 32.9)      (12.9, 26.0)       (21.5, 31.7)  
        25% and 75%-ile      17.4, 65.3         9.8, 42.7          7.3, 37.1         11.5, 49.3   
        Range             0.3 to 155.5 {1}   0.1 to 154.1 {2}   0.6 to 80.7 {3}   0.1 to 155.5 {1}
      ————————————————————————————————————————————————————————————————————————————————————————————
      
      {1} - Censored observation: range minimum
      {2} - Censored observations: range minimum & maximum
      {3} - Censored observation: range maximum
      ————————————————————————————————————————————————————————————————————————————————————————————
      

