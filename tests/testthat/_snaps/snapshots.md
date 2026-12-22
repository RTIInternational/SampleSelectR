# srs() selects the same units for a fixed seed

    Code
      set.seed(20261222)
      snap_show(srs(snap_frame, n = 5))
    Message
      Frame size: 30
      Sample size: 5
    Output
       region id SelectionProbability SamplingWeight
         East  2            0.1666667              6
         East  7            0.1666667              6
        North 14            0.1666667              6
        North 17            0.1666667              6
         West 23            0.1666667              6
    Code
      snap_show(srs(snap_frame, n = 5, outall = TRUE))
    Message
      Frame size: 30
      Sample size: 5
    Output
       region id SelectionIndicator SelectionProbability SamplingWeight
         East  1               TRUE            0.1666667              6
         East  2              FALSE            0.1666667             NA
         East  3              FALSE            0.1666667             NA
         East  4              FALSE            0.1666667             NA
         East  5              FALSE            0.1666667             NA
         East  6              FALSE            0.1666667             NA
         East  7              FALSE            0.1666667             NA
         East  8              FALSE            0.1666667             NA
         East  9               TRUE            0.1666667              6
         East 10               TRUE            0.1666667              6
         East 11              FALSE            0.1666667             NA
         East 12              FALSE            0.1666667             NA
        North 13              FALSE            0.1666667             NA
        North 14              FALSE            0.1666667             NA
        North 15              FALSE            0.1666667             NA
        North 16              FALSE            0.1666667             NA
        North 17              FALSE            0.1666667             NA
        North 18              FALSE            0.1666667             NA
        North 19              FALSE            0.1666667             NA
        North 20               TRUE            0.1666667              6
        North 21              FALSE            0.1666667             NA
        North 22              FALSE            0.1666667             NA
         West 23              FALSE            0.1666667             NA
         West 24              FALSE            0.1666667             NA
         West 25              FALSE            0.1666667             NA
         West 26              FALSE            0.1666667             NA
         West 27               TRUE            0.1666667              6
         West 28              FALSE            0.1666667             NA
         West 29              FALSE            0.1666667             NA
         West 30              FALSE            0.1666667             NA

# sys() selects the same units for a fixed seed

    Code
      set.seed(20261222)
      snap_show(sys(snap_frame, n = 6))
    Message
      Frame size: 30
      Sample size: 6
      Sampling interval (k): 5
      Random start (r): 1.68703455966897
    Output
       region id SelectionProbability SamplingWeight
         East  1                  0.2              5
         East  6                  0.2              5
         East 11                  0.2              5
        North 16                  0.2              5
        North 21                  0.2              5
         West 26                  0.2              5
    Code
      snap_show(sys(snap_frame, n = 7, outall = TRUE))
    Message
      Frame size: 30
      Sample size: 7
      Sampling interval (k): 4.28571428571429
      Random start (r): 5.03149314723643
    Output
       region id SelectionIndicator SelectionProbability SamplingWeight
         East  1              FALSE            0.2333333             NA
         East  2              FALSE            0.2333333             NA
         East  3              FALSE            0.2333333             NA
         East  4              FALSE            0.2333333             NA
         East  5               TRUE            0.2333333       4.285714
         East  6              FALSE            0.2333333             NA
         East  7              FALSE            0.2333333             NA
         East  8              FALSE            0.2333333             NA
         East  9               TRUE            0.2333333       4.285714
         East 10              FALSE            0.2333333             NA
         East 11              FALSE            0.2333333             NA
         East 12              FALSE            0.2333333             NA
        North 13               TRUE            0.2333333       4.285714
        North 14              FALSE            0.2333333             NA
        North 15              FALSE            0.2333333             NA
        North 16              FALSE            0.2333333             NA
        North 17               TRUE            0.2333333       4.285714
        North 18              FALSE            0.2333333             NA
        North 19              FALSE            0.2333333             NA
        North 20              FALSE            0.2333333             NA
        North 21              FALSE            0.2333333             NA
        North 22               TRUE            0.2333333       4.285714
         West 23              FALSE            0.2333333             NA
         West 24              FALSE            0.2333333             NA
         West 25              FALSE            0.2333333             NA
         West 26               TRUE            0.2333333       4.285714
         West 27              FALSE            0.2333333             NA
         West 28              FALSE            0.2333333             NA
         West 29              FALSE            0.2333333             NA
         West 30               TRUE            0.2333333       4.285714

# sys_pps() selects the same units for a fixed seed

    Code
      set.seed(20261222)
      snap_show(sys_pps(snap_frame, n = 6, mos = "mos"))
    Message
      Frame size: 30
      Sample size: 6
      Sampling interval (k): 137
      Random start (r): 18.8247469349299
    Output
       region id SamplingWeight NumberHits ExpectedHits
         East  1      1.1416667          1   0.87591241
         East  6      3.4250000          1   0.29197080
         East 12      1.9571429          1   0.51094891
        North 16      0.4566667          2   2.18978102
         West 24     27.4000000          1   0.03649635
    Code
      snap_show(sys_pps(snap_frame, n = 4, mos = "mos", outall = TRUE))
    Message
      Frame size: 30
      Sample size: 4
      Sampling interval (k): 205.5
      Random start (r): 193.310096409987
    Output
       region id SelectionIndicator SamplingWeight NumberHits ExpectedHits
         East  1              FALSE             NA          0   0.58394161
         East  2              FALSE             NA          0   0.01459854
         East  3              FALSE             NA          0   0.03892944
         East  4              FALSE             NA          0   0.07299270
         East  5              FALSE             NA          0   0.00973236
         East  6              FALSE             NA          0   0.19464720
         East  7               TRUE         34.250          1   0.02919708
         East  8              FALSE             NA          0   0.04379562
         East  9              FALSE             NA          0   0.00486618
         East 10              FALSE             NA          0   0.10705596
         East 11              FALSE             NA          0   0.02433090
         East 12              FALSE             NA          0   0.34063260
        North 13              FALSE             NA          0   0.05352798
        North 14              FALSE             NA          0   0.01946472
        North 15              FALSE             NA          0   0.04379562
        North 16               TRUE          0.685          2   1.45985401
        North 17              FALSE             NA          0   0.03406326
        North 18              FALSE             NA          0   0.00973236
        North 19              FALSE             NA          0   0.06326034
        North 20              FALSE             NA          0   0.02919708
        North 21              FALSE             NA          0   0.12165450
        North 22              FALSE             NA          0   0.01459854
         West 23              FALSE             NA          0   0.08759124
         West 24              FALSE             NA          0   0.02433090
         West 25              FALSE             NA          0   0.29197080
         West 26              FALSE             NA          0   0.03892944
         West 27              FALSE             NA          0   0.00973236
         West 28              FALSE             NA          0   0.06812652
         West 29               TRUE          6.850          1   0.14598540
         West 30              FALSE             NA          0   0.01946472

# chromy_pps() selects the same units for a fixed seed

    Code
      set.seed(20261222)
      snap_show(chromy_pps(snap_frame, n = 6, mos = "mos"))
    Message
      Frame size: 30
      Sample size: 6
    Output
       region id SamplingWeight NumberHits ExpectedHits
         East  1      1.1416667          1    0.8759124
         East 12      1.9571429          1    0.5109489
        North 16      0.4566667          3    2.1897810
         West 28      9.7857143          1    0.1021898
    Code
      snap_show(chromy_pps(snap_frame[-c(1, 16), ], n = 4, mos = "mos", outall = TRUE))
    Message
      Frame size: 28
      Sample size: 4
    Output
       region id SelectionIndicator SamplingWeight NumberHits ExpectedHits
         East  2              FALSE             NA          0  0.029850746
         East  3               TRUE      12.562500          1  0.079601990
         East  4              FALSE             NA          0  0.149253731
         East  5              FALSE             NA          0  0.019900498
         East  6              FALSE             NA          0  0.398009950
         East  7              FALSE             NA          0  0.059701493
         East  8              FALSE             NA          0  0.089552239
         East  9              FALSE             NA          0  0.009950249
         East 10              FALSE             NA          0  0.218905473
         East 11              FALSE             NA          0  0.049751244
         East 12               TRUE       1.435714          1  0.696517413
        North 13              FALSE             NA          0  0.109452736
        North 14              FALSE             NA          0  0.039800995
        North 15              FALSE             NA          0  0.089552239
        North 17               TRUE      14.357143          1  0.069651741
        North 18              FALSE             NA          0  0.019900498
        North 19              FALSE             NA          0  0.129353234
        North 20              FALSE             NA          0  0.059701493
        North 21              FALSE             NA          0  0.248756219
        North 22              FALSE             NA          0  0.029850746
         West 23              FALSE             NA          0  0.179104478
         West 24              FALSE             NA          0  0.049751244
         West 25              FALSE             NA          0  0.597014925
         West 26              FALSE             NA          0  0.079601990
         West 27              FALSE             NA          0  0.019900498
         West 28               TRUE       7.178571          1  0.139303483
         West 29              FALSE             NA          0  0.298507463
         West 30              FALSE             NA          0  0.039800995

# select_sample() selects the same units for a fixed seed

    Code
      set.seed(20261222)
      snap_show(select_sample(snap_frame, "srs", n = n_region, strata = "region"))
    Message
      Stratum: region = East
      --Frame size: 12
      --Sample size: 4
      Stratum: region = North
      --Frame size: 10
      --Sample size: 3
      Stratum: region = West
      --Frame size: 8
      --Sample size: 2
    Output
       region id SelectionProbability SamplingWeight
         East  1            0.3333333       3.000000
         East  2            0.3333333       3.000000
         East  7            0.3333333       3.000000
         East 10            0.3333333       3.000000
        North 13            0.3000000       3.333333
        North 16            0.3000000       3.333333
        North 21            0.3000000       3.333333
         West 24            0.2500000       4.000000
         West 29            0.2500000       4.000000
    Code
      snap_show(select_sample(snap_frame, "sys_eq", n = n_region, strata = "region",
        sort_vars = c("type", "size"), sort_method = "nest"))
    Message
      Stratum: region = East
      --Frame size: 12
      --Sample size: 4
      --Sampling interval (k): 3
      --Random start (r): 1.49686128203757
      Stratum: region = North
      --Frame size: 10
      --Sample size: 3
      --Sampling interval (k): 3.33333333333333
      --Random start (r): 3.33616020375242
      Stratum: region = West
      --Frame size: 8
      --Sample size: 2
      --Sampling interval (k): 4
      --Random start (r): 4.22807359322906
    Output
       region id SelectionProbability SamplingWeight
         East  9            0.3333333       3.000000
         East  3            0.3333333       3.000000
         East  5            0.3333333       3.000000
         East  4            0.3333333       3.000000
        North 21            0.3000000       3.333333
        North 17            0.3000000       3.333333
        North 16            0.3000000       3.333333
         West 29            0.2500000       4.000000
         West 28            0.2500000       4.000000
    Code
      snap_show(select_sample(snap_frame, "sys_pps", n = n_region, strata = "region",
        mos = "mos", sort_vars = c("type", "size"), sort_method = "serpentine"))
    Message
      Stratum: region = East
      --Frame size: 12
      --Sample size: 4
      --Sampling interval (k): 75.25
      --Random start (r): 29.6226848901715
      Stratum: region = North
      --Frame size: 10
      --Sample size: 3
      --Sampling interval (k): 126.666666666667
      --Random start (r): 10.5595348852997
      Stratum: region = West
      --Frame size: 8
      --Sample size: 2
      --Sampling interval (k): 70.5
      --Random start (r): 40.9995175909717
    Output
       region id SamplingWeight NumberHits ExpectedHits
         East  6      1.8812500          1   0.53156146
         East 12      1.0750000          1   0.93023256
         East  1      0.6270833          2   1.59468439
        North 15     14.0740741          1   0.07105263
        North 16      0.4222222          2   2.36842105
         West 29      2.3500000          1   0.42553191
         West 25      1.1750000          1   0.85106383
    Code
      snap_show(select_sample(snap_frame, "chromy_pps", n = n_region, strata = "region",
        mos = "mos", sort_vars = "size", sort_method = "serpentine"))
    Message
      Stratum: region = East
      --Frame size: 12
      --Sample size: 4
      Stratum: region = North
      --Frame size: 10
      --Sample size: 3
      Stratum: region = West
      --Frame size: 8
      --Sample size: 2
    Output
       region id SamplingWeight NumberHits ExpectedHits
         East  7     12.5416667          1   0.07973422
         East  1      0.6270833          2   1.59468439
         East 12      1.0750000          1   0.93023256
        North 15     14.0740741          1   0.07105263
        North 16      0.4222222          2   2.36842105
         West 29      2.3500000          1   0.42553191
         West 25      1.1750000          1   0.85106383
    Code
      snap_show(select_sample(snap_frame, "sys_eq", n = 8, outall = TRUE))
    Message
      No sorting variables are provided so frame is assumed to be already sorted for systematic sampling.
      Frame size: 30
      Sample size: 8
      Sampling interval (k): 3.75
      Random start (r): 1.01918333611684
    Output
       region id SelectionIndicator SelectionProbability SamplingWeight
         East  1               TRUE            0.2666667           3.75
         East  2              FALSE            0.2666667             NA
         East  3              FALSE            0.2666667             NA
         East  4               TRUE            0.2666667           3.75
         East  5              FALSE            0.2666667             NA
         East  6              FALSE            0.2666667             NA
         East  7              FALSE            0.2666667             NA
         East  8               TRUE            0.2666667           3.75
         East  9              FALSE            0.2666667             NA
         East 10              FALSE            0.2666667             NA
         East 11              FALSE            0.2666667             NA
         East 12               TRUE            0.2666667           3.75
        North 13              FALSE            0.2666667             NA
        North 14              FALSE            0.2666667             NA
        North 15              FALSE            0.2666667             NA
        North 16               TRUE            0.2666667           3.75
        North 17              FALSE            0.2666667             NA
        North 18              FALSE            0.2666667             NA
        North 19               TRUE            0.2666667           3.75
        North 20              FALSE            0.2666667             NA
        North 21              FALSE            0.2666667             NA
        North 22              FALSE            0.2666667             NA
         West 23               TRUE            0.2666667           3.75
         West 24              FALSE            0.2666667             NA
         West 25              FALSE            0.2666667             NA
         West 26              FALSE            0.2666667             NA
         West 27               TRUE            0.2666667           3.75
         West 28              FALSE            0.2666667             NA
         West 29              FALSE            0.2666667             NA
         West 30              FALSE            0.2666667             NA

# serp_sort() gives the same order

    Code
      print(serp_sort(snap_frame, "region", "type", "size")[c("id", "region", "type",
        "size")], row.names = FALSE)
    Output
       id region    type size
        9   East   Other    3
        6   East   Other    4
       12   East   Other    4
        3   East   Other   NA
        5   East Private    5
       11   East Private    5
        8   East Private    2
        2   East Private    1
        7   East  Public    1
        4   East  Public    2
        1   East  Public    3
       10   East  Public   NA
       16  North  Public    4
       13  North  Public    2
       22  North  Public    2
       19  North  Public    1
       14  North Private    1
       20  North Private    3
       17  North Private    5
       21  North   Other    4
       15  North   Other    3
       18  North   Other    2
       24   West   Other    1
       30   West   Other    3
       27   West   Other    4
       23   West Private    5
       26   West Private    2
       29   West Private    1
       25   West  Public    3
       28   West  Public    5
    Code
      print(serp_sort(snap_frame, "type", "size", naorder = FALSE, sortID = TRUE),
      row.names = FALSE)
    Output
       id region    type size mos sortSerp1 sortSerp2
        3   East   Other   NA   8         1         1
       24   West   Other    1   5         1         2
       18  North   Other    2   2         1         3
        9   East   Other    3   1         1         4
       15  North   Other    3   9         1         4
       30   West   Other    3   4         1         4
        6   East   Other    4  40         1         5
       12   East   Other    4  70         1         5
       21  North   Other    4  25         1         5
       27   West   Other    4   2         1         5
        5   East Private    5   2         2         6
       11   East Private    5   5         2         6
       17  North Private    5   7         2         6
       23   West Private    5  18         2         6
       20  North Private    3   6         2         7
        8   East Private    2   9         2         8
       26   West Private    2   8         2         8
        2   East Private    1   3         2         9
       14  North Private    1   4         2         9
       29   West Private    1  30         2         9
       10   East  Public   NA  22         3        10
        7   East  Public    1   6         3        11
       19  North  Public    1  13         3        11
        4   East  Public    2  15         3        12
       13  North  Public    2  11         3        12
       22  North  Public    2   3         3        12
        1   East  Public    3 120         3        13
       25   West  Public    3  60         3        13
       16  North  Public    4 300         3        14
       28   West  Public    5  14         3        15

# identify_setaside_certainty() sets aside the same units

    Code
      setaside <- identify_setaside_certainty(snap_frame, n = n_region, mos = "mos",
        strata = "region")
    Message
      Stratum: East
      --Certainty units set aside: 2; remaining sample size: 2
      Stratum: North
      --Certainty units set aside: 1; remaining sample size: 2
      Stratum: West
      --Certainty units set aside: 0; remaining sample size: 2
    Code
      print(setaside$frame[c("id", "region", "mos", "Certainty", "CertaintyMOS",
        "CertaintyStratum")], row.names = FALSE)
    Output
       id region mos Certainty CertaintyMOS CertaintyStratum
        1   East 120      TRUE            1        Certainty
        2   East   3     FALSE            3             East
        3   East   8     FALSE            8             East
        4   East  15     FALSE           15             East
        5   East   2     FALSE            2             East
        6   East  40     FALSE           40             East
        7   East   6     FALSE            6             East
        8   East   9     FALSE            9             East
        9   East   1     FALSE            1             East
       10   East  22     FALSE           22             East
       11   East   5     FALSE            5             East
       12   East  70      TRUE            1        Certainty
       13  North  11     FALSE           11            North
       14  North   4     FALSE            4            North
       15  North   9     FALSE            9            North
       16  North 300      TRUE            1        Certainty
       17  North   7     FALSE            7            North
       18  North   2     FALSE            2            North
       19  North  13     FALSE           13            North
       20  North   6     FALSE            6            North
       21  North  25     FALSE           25            North
       22  North   3     FALSE            3            North
       23   West  18     FALSE           18             West
       24   West   5     FALSE            5             West
       25   West  60     FALSE           60             West
       26   West   8     FALSE            8             West
       27   West   2     FALSE            2             West
       28   West  14     FALSE           14             West
       29   West  30     FALSE           30             West
       30   West   4     FALSE            4             West
    Code
      print(setaside$n, row.names = FALSE)
    Output
       CertaintyStratum sample_size
              Certainty           3
                   East           2
                  North           2
                   West           2
    Code
      set.seed(20261222)
      snap_show(select_sample(setaside$frame, "sys_pps", n = setaside$n, strata = "CertaintyStratum",
      mos = "CertaintyMOS"))
    Message
      No sorting variables are provided so frame is assumed to be already sorted for systematic sampling.
      You are sampling 3 observations from a frame with 3 rows in stratum CertaintyStratum = Certainty
      Stratum: CertaintyStratum = Certainty
      --Frame size: 3
      --Sample size: 3
      --Sampling interval (k): 1
      --Random start (r): 0.137406911933795
      Stratum: CertaintyStratum = East
      --Frame size: 10
      --Sample size: 2
      --Sampling interval (k): 55.5
      --Random start (r): 52.2078362567117
      Stratum: CertaintyStratum = North
      --Frame size: 9
      --Sample size: 2
      --Sampling interval (k): 40
      --Random start (r): 16.6219627950341
      Stratum: CertaintyStratum = West
      --Frame size: 8
      --Sample size: 2
      --Sampling interval (k): 70.5
      --Random start (r): 3.13980493170675
    Output
       region id SamplingWeight NumberHits ExpectedHits
         East  1       1.000000          1   1.00000000
         East 12       1.000000          1   1.00000000
        North 16       1.000000          1   1.00000000
         East  6       1.387500          1   0.72072072
         East 11      11.100000          1   0.09009009
        North 15       4.444444          1   0.22500000
        North 21       1.600000          1   0.62500000
         West 23       3.916667          1   0.25531915
         West 25       1.175000          1   0.85106383

