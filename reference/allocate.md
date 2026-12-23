# Sample allocation

Compute the proportional, power, Neyman, and optimal sample allocations.

## Usage

``` r
allocate(
  allocation,
  N.h,
  n.samp = NULL,
  S.h = NULL,
  c.h = NULL,
  cost = NULL,
  variance = NULL,
  power = NULL,
  lbound = 2,
  outputs = "rounded"
)
```

## Arguments

- allocation:

  type of allocation, must be one of `"proportional"`, `"power"`,
  `"neyman"`, or `"optimal"`.

- N.h:

  vector of population stratum sizes (\\N_h\\, all positive values), for
  example `c(150, 600, 250)`.  
    
  required for all allocation types.

- n.samp:

  total sample size to be allocated (positive integer of length 1).  
    
  required for the following allocation types: proportional, power, and
  Neyman, and `NULL` otherwise.

- S.h:

  vector of stratum unit standard deviations (positive values same
  length as `N.h`) (\\S_h\\).  
    
  required for the following allocation types: Neyman, and optimal, and
  `NULL` otherwise.

- c.h:

  vector of cost per unit in stratum h (positive values same length as
  `N.h`) (\\c_h\\).  
    
  required for the optimal allocation only, and `NULL` otherwise.

- cost:

  total variable cost (positive value) \\(C - c_0)\\.  
    
  required for the cost-constrained optimal allocation only, and `NULL`
  otherwise.

- variance:

  fixed variance target for estimated mean (positive value) (\\V_0\\).  
    
  required for the precision-constrained optimal allocation only, and
  `NULL` otherwise.

- power:

  power value for power allocation (\\0 \le \alpha \le 1\\).  
    
  required for the power allocation only, and `NULL` otherwise.

- lbound:

  minimum stratum-level sample size (positive integer of length 1).
  Default value is 2. If N.h \< lbound for a stratum, the sample size
  will be limited to N.h.

- outputs:

  character vector representing whether to output:  

  1.  the raw allocations before accounting for N.h, lbound, and n.samp
      if needed \[`"raw"`\],

  2.  the continuous version after accounting for the above
      \[`"adjusted"`\], and/or

  3.  the rounded version of the above \[`"rounded"`\]

  Default is to only return the final rounded version \[`"rounded"`\].  
  If one version is requested, the result will be a numeric vector.
  Otherwise, the result will be a named list matching the requested
  outputs.

## Value

If one output type is requested, a numeric vector of allocations. If
multiple output types are requested, a named list containing the
requested allocation vectors.

## Method

The *allocate* function allocates a sample size *n* on *H* strata using
one of the following allocation methods:

1.  Proportional allocation
    \[`n.samp, N.h, allocation = "proportional"`\] \$\$n_h = n \times
    \frac{N_h}{\sum\limits\_{h=1}^H N_h}\$\$ where  
    \\n\\: total sample size to be allocated (function input is
    `n.samp`), and  
    \\N_h\\: population size of stratum *h* (function input is `N.h`).

2.  Power allocation \[`n.samp, N.h, power, allocation = "power"`\]
    \$\$n_h = n \times \frac{N_h^\alpha}{\sum\limits\_{h=1}^H
    N_h^\alpha}\$\$ where  
    \\\alpha\\: a power value to control over-under-sampling with \\0
    \le \alpha \le 1\\ (function input is `power`).

3.  Neyman allocation \[`n.samp, N.h, S.h, allocation = "neyman"`\]
    \$\$n_h = n \times \frac{N_h S_h}{\sum\limits\_{h=1}^H N_h S_h}\$\$
    where  
    \\S_h\\: standard deviation of stratum *h* (function input is
    `S.h`).

4.  Optimal allocation

    - cost-constrained \[`N.h, S.h, c.h, cost, allocation = "optimal"`\]
      \$\$n_h = (C - c_0) \times \frac{N_h S_h /
      \sqrt{c_h}}{\sum\limits\_{h=1}^H N_h S_h \sqrt{c_h}}\$\$ where  
      \\c_h\\: cost per unit in stratum *h* (function input is `c.h`),
      and  
      \\(C - c_0)\\: total variable cost (function input is `cost`)

    - precision-constrained
      \[`N.h, S.h, c.h, variance, allocation = "optimal"`\] \$\$n_h =
      N_h S_h / \sqrt{c_h} \times \frac{\sum\limits\_{h=1}^H N_h S_h
      \sqrt{c_h}}{V_0 \left(\sum\limits\_{h=1}^H N_h \right)^2 +
      \sum\limits\_{h=1}^H N_h S_h^2}\$\$ where  
      \\V_0\\: fixed variance target for estimated mean (function input
      is `variance`)

The table below presents the relevant inputs for each type; when
irrelevant inputs are entered, an error message will be displayed.

|  |  |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|
| **allocation** | **N.h** | **n.samp** | **S.h** | **c.h** | **cost** | **variance** | **lbound** | **power** |
| proportional | X | X |  |  |  |  | X |  |
| power | X | X |  |  |  |  | X | X |
| neyman | X | X | X |  |  |  | X |  |
| optimal: cost-constrained | X |  | X | X | X |  | X |  |
| optimal: precision-constrained | X |  | X | X |  | X | X |  |

## Examples

``` r
# The first step is getting a frame summary
#  Summarize the IPEDS dataset by OBEREG
# - N: number of universities per region
# - SD_ENRTOT: standard deviation of total enrollment per region
# - Filter out rows with missing ENRTOT to ensure accurate variance estimates

enrolled <- ipeds[!is.na(ipeds$ENRTOT), ]
enrollment <- split(enrolled$ENRTOT, enrolled$OBEREG, drop = TRUE)
ipeds_summary <- data.frame(
  OBEREG = names(enrollment),
  N = lengths(enrollment),
  SD_ENRTOT = vapply(enrollment, stats::sd, numeric(1))
)

# Example of proportional allocation
ipeds_summary |>
  transform(n = allocate("proportional", N.h = N, n.samp = 500))
#> Sample allocation of 500 using proportional with the relevant inputs:
#>   N.h = 7, 299, 971, 851, 468, 1467, 633, 216, 870, 132
#> 
#> Output:
#>  rounded = 2, 25, 82, 72, 40, 124, 53, 18, 73, 11
#>                                                                                                                OBEREG
#> U.S. Service schools                                                                             U.S. Service schools
#> New England (CT, ME, MA, NH, RI, VT)                                             New England (CT, ME, MA, NH, RI, VT)
#> Mid East (DE, DC, MD, NJ, NY, PA)                                                   Mid East (DE, DC, MD, NJ, NY, PA)
#> Great Lakes (IL, IN, MI, OH, WI)                                                     Great Lakes (IL, IN, MI, OH, WI)
#> Plains (IA, KS, MN, MO, NE, ND, SD)                                               Plains (IA, KS, MN, MO, NE, ND, SD)
#> Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV) Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV)
#> Southwest (AZ, NM, OK, TX)                                                                 Southwest (AZ, NM, OK, TX)
#> Rocky Mountains (CO, ID, MT, UT, WY)                                             Rocky Mountains (CO, ID, MT, UT, WY)
#> Far West (AK, CA, HI, NV, OR, WA)                                                   Far West (AK, CA, HI, NV, OR, WA)
#> Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)   Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)
#>                                                               N SD_ENRTOT   n
#> U.S. Service schools                                          7  1680.114   2
#> New England (CT, ME, MA, NH, RI, VT)                        299 11800.299  25
#> Mid East (DE, DC, MD, NJ, NY, PA)                           971  5956.320  82
#> Great Lakes (IL, IN, MI, OH, WI)                            851  7536.599  72
#> Plains (IA, KS, MN, MO, NE, ND, SD)                         468  5830.009  40
#> Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV) 1467  7293.449 124
#> Southwest (AZ, NM, OK, TX)                                  633 11149.007  53
#> Rocky Mountains (CO, ID, MT, UT, WY)                        216 14783.837  18
#> Far West (AK, CA, HI, NV, OR, WA)                           870  7641.364  73
#> Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)   132  2981.449  11

# Example of power allocation
ipeds_summary |>
  transform(n = allocate("power", N.h = N, power = 0.5, n.samp = 500))
#> Sample allocation of 500 using power with the relevant inputs:
#>   N.h = 7, 299, 971, 851, 468, 1467, 633, 216, 870, 132
#>   power = 0.5
#> 
#> Output:
#>  rounded = 6, 39, 70, 66, 49, 87, 57, 33, 67, 26
#>                                                                                                                OBEREG
#> U.S. Service schools                                                                             U.S. Service schools
#> New England (CT, ME, MA, NH, RI, VT)                                             New England (CT, ME, MA, NH, RI, VT)
#> Mid East (DE, DC, MD, NJ, NY, PA)                                                   Mid East (DE, DC, MD, NJ, NY, PA)
#> Great Lakes (IL, IN, MI, OH, WI)                                                     Great Lakes (IL, IN, MI, OH, WI)
#> Plains (IA, KS, MN, MO, NE, ND, SD)                                               Plains (IA, KS, MN, MO, NE, ND, SD)
#> Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV) Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV)
#> Southwest (AZ, NM, OK, TX)                                                                 Southwest (AZ, NM, OK, TX)
#> Rocky Mountains (CO, ID, MT, UT, WY)                                             Rocky Mountains (CO, ID, MT, UT, WY)
#> Far West (AK, CA, HI, NV, OR, WA)                                                   Far West (AK, CA, HI, NV, OR, WA)
#> Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)   Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)
#>                                                               N SD_ENRTOT  n
#> U.S. Service schools                                          7  1680.114  6
#> New England (CT, ME, MA, NH, RI, VT)                        299 11800.299 39
#> Mid East (DE, DC, MD, NJ, NY, PA)                           971  5956.320 70
#> Great Lakes (IL, IN, MI, OH, WI)                            851  7536.599 66
#> Plains (IA, KS, MN, MO, NE, ND, SD)                         468  5830.009 49
#> Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV) 1467  7293.449 87
#> Southwest (AZ, NM, OK, TX)                                  633 11149.007 57
#> Rocky Mountains (CO, ID, MT, UT, WY)                        216 14783.837 33
#> Far West (AK, CA, HI, NV, OR, WA)                           870  7641.364 67
#> Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)   132  2981.449 26

# Example of Neyman allocation
ipeds_summary |>
  transform(n = allocate("neyman", N.h = N, n.samp = 500, S.h = SD_ENRTOT))
#> Sample allocation of 500 using neyman with the relevant inputs:
#>   N.h = 7, 299, 971, 851, 468, 1467, 633, 216, 870, 132
#>   S.h = 1680.11385668608, 11800.2993217881, 5956.31998862919, 7536.59885863143, 5830.00927558341, 7293.44943657165, 11149.0070418081, 14783.8369003426, 7641.36426053871, 2981.44889034106
#> 
#> Output:
#>  rounded = 2, 38, 62, 69, 29, 115, 76, 34, 71, 4
#>                                                                                                                OBEREG
#> U.S. Service schools                                                                             U.S. Service schools
#> New England (CT, ME, MA, NH, RI, VT)                                             New England (CT, ME, MA, NH, RI, VT)
#> Mid East (DE, DC, MD, NJ, NY, PA)                                                   Mid East (DE, DC, MD, NJ, NY, PA)
#> Great Lakes (IL, IN, MI, OH, WI)                                                     Great Lakes (IL, IN, MI, OH, WI)
#> Plains (IA, KS, MN, MO, NE, ND, SD)                                               Plains (IA, KS, MN, MO, NE, ND, SD)
#> Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV) Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV)
#> Southwest (AZ, NM, OK, TX)                                                                 Southwest (AZ, NM, OK, TX)
#> Rocky Mountains (CO, ID, MT, UT, WY)                                             Rocky Mountains (CO, ID, MT, UT, WY)
#> Far West (AK, CA, HI, NV, OR, WA)                                                   Far West (AK, CA, HI, NV, OR, WA)
#> Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)   Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)
#>                                                               N SD_ENRTOT   n
#> U.S. Service schools                                          7  1680.114   2
#> New England (CT, ME, MA, NH, RI, VT)                        299 11800.299  38
#> Mid East (DE, DC, MD, NJ, NY, PA)                           971  5956.320  62
#> Great Lakes (IL, IN, MI, OH, WI)                            851  7536.599  69
#> Plains (IA, KS, MN, MO, NE, ND, SD)                         468  5830.009  29
#> Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV) 1467  7293.449 115
#> Southwest (AZ, NM, OK, TX)                                  633 11149.007  76
#> Rocky Mountains (CO, ID, MT, UT, WY)                        216 14783.837  34
#> Far West (AK, CA, HI, NV, OR, WA)                           870  7641.364  71
#> Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)   132  2981.449   4

# Example of Neyman allocation with a lower bound of 5
ipeds_summary |>
  transform(
    n = allocate(
      "neyman",
      N.h = N,
      n.samp = 500,
      S.h = SD_ENRTOT,
      lbound = 5
    )
  )
#> Sample allocation of 500 using neyman with the relevant inputs:
#>   N.h = 7, 299, 971, 851, 468, 1467, 633, 216, 870, 132
#>   S.h = 1680.11385668608, 11800.2993217881, 5956.31998862919, 7536.59885863143, 5830.00927558341, 7293.44943657165, 11149.0070418081, 14783.8369003426, 7641.36426053871, 2981.44889034106
#> 
#> Output:
#>  rounded = 5, 38, 61, 68, 29, 114, 75, 34, 71, 5
#>                                                                                                                OBEREG
#> U.S. Service schools                                                                             U.S. Service schools
#> New England (CT, ME, MA, NH, RI, VT)                                             New England (CT, ME, MA, NH, RI, VT)
#> Mid East (DE, DC, MD, NJ, NY, PA)                                                   Mid East (DE, DC, MD, NJ, NY, PA)
#> Great Lakes (IL, IN, MI, OH, WI)                                                     Great Lakes (IL, IN, MI, OH, WI)
#> Plains (IA, KS, MN, MO, NE, ND, SD)                                               Plains (IA, KS, MN, MO, NE, ND, SD)
#> Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV) Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV)
#> Southwest (AZ, NM, OK, TX)                                                                 Southwest (AZ, NM, OK, TX)
#> Rocky Mountains (CO, ID, MT, UT, WY)                                             Rocky Mountains (CO, ID, MT, UT, WY)
#> Far West (AK, CA, HI, NV, OR, WA)                                                   Far West (AK, CA, HI, NV, OR, WA)
#> Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)   Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)
#>                                                               N SD_ENRTOT   n
#> U.S. Service schools                                          7  1680.114   5
#> New England (CT, ME, MA, NH, RI, VT)                        299 11800.299  38
#> Mid East (DE, DC, MD, NJ, NY, PA)                           971  5956.320  61
#> Great Lakes (IL, IN, MI, OH, WI)                            851  7536.599  68
#> Plains (IA, KS, MN, MO, NE, ND, SD)                         468  5830.009  29
#> Southeast (AL, AR, FL, GA, KY, LA, MS, NC, SC, TN, VA, WV) 1467  7293.449 114
#> Southwest (AZ, NM, OK, TX)                                  633 11149.007  75
#> Rocky Mountains (CO, ID, MT, UT, WY)                        216 14783.837  34
#> Far West (AK, CA, HI, NV, OR, WA)                           870  7641.364  71
#> Other U.S. jurisdictions (AS, FM, GU, MH, MP, PR, PW, VI)   132  2981.449   5
```
