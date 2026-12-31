# Find points within radius around one or more centre coordinates

This function selects rows from a data frame whose coordinates fall
within a given radius (in meters) from one or more specified centre
points. It also calculates the distance of each point to the centre.

## Usage

``` r
points_within_radius(
  data,
  x_center,
  y_center,
  x = "lon",
  y = "lat",
  radius = 200,
  sort = TRUE,
  crs = 4326,
  lon_center = lifecycle::deprecated(),
  lat_center = lifecycle::deprecated(),
  lon = lifecycle::deprecated(),
  lat = lifecycle::deprecated()
)
```

## Arguments

- data:

  A data.frame with two coordinate columns, or an `sf` object with
  non-empty, two-dimensional POINT geometries.

- x_center:

  Numeric scalar or vector, first coordinate(s) of the circle centre(s)
  (longitude or projected x), in the same `crs` as `data`.

- y_center:

  Numeric scalar or vector, second coordinate(s) of the circle centre(s)
  (latitude or projected y), in the same `crs` as `data`.

- x:

  A string with the name of the first coordinate column in `data`
  (longitude or projected x), interpreted in `crs`. Ignored for `sf`
  input, which uses its geometry.

- y:

  A string with the name of the second coordinate column in `data`
  (latitude or projected y), interpreted in `crs`. Ignored for `sf`
  input.

- radius:

  Numeric, circle radius in meters. Default is 200.

- sort:

  Logical, if \`TRUE\` results are sorted by distance within each
  centre.

- crs:

  Input CRS shared by the records and centre coordinates, as an EPSG
  code, character CRS definition, or
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
  object. Default is `4326` for plain data frames. For `sf` input the
  stored geometry CRS is used automatically; an explicitly supplied
  conflicting CRS is an error. Centre coordinates must use that same
  input CRS.

- lon_center, lat_center:

  Deprecated aliases for `x_center` and `y_center`.

- lon, lat:

  Deprecated aliases for `x` and `y`. Supplying conflicting names for
  the same coordinate is an error.

## Value

A data frame subset of \`data\` with an extra column \`distance_m\` and
if multiple centres are provided, also a column \`center_index\`.
Original record coordinates and column names are preserved in the input
CRS. `sf` input returns an `sf` subset with its geometry and CRS intact.

## Details

Geographic coordinates use the existing Haversine calculation. Projected
coordinates use Euclidean distances directly, with known linear units
converted to meters. Choose a projected CRS appropriate for local
distance calculations; projection distortion is not corrected. Points
exactly on the radius are excluded, as in the original geographic API.
Output names `distance_m` and, for multiple centres, `center_index` must
not already be attributes of `sf` input.

## Author

Martin Haringa

## Examples

``` r
nearby <- points_within_radius(
  Groningen,
  x_center = 6.52,
  y_center = 53.24,
  radius = 200
)
head(nearby)
#> # A tibble: 6 × 10
#>   street    number letter suffix postal_code city    lon   lat amount distance_m
#>   <chr>      <int> <chr>  <chr>  <chr>       <chr> <dbl> <dbl>  <dbl>      <dbl>
#> 1 Rechteind     12 NA     NA     9746RV      Gron…  6.52  53.2     12       110.
#> 2 Barwerd       22 NA     NA     9746CT      Gron…  6.52  53.2     22       111.
#> 3 Rechteind      7 NA     NA     9746RV      Gron…  6.52  53.2      7       113.
#> 4 Barwerd       21 NA     NA     9746CT      Gron…  6.52  53.2     21       115.
#> 5 Rechteind      9 NA     NA     9746RV      Gron…  6.52  53.2      9       127.
#> 6 Barwerd       18 NA     NA     9746CT      Gron…  6.52  53.2     18       127.
sum(nearby$amount)
#> [1] 366

# Query two centres; center_index identifies the corresponding centre.
nearby_centres <- points_within_radius(
  Groningen,
  x_center = c(6.52, 6.55),
  y_center = c(53.24, 53.23),
  radius = 200
)
head(nearby_centres[, c("center_index", "amount", "distance_m")])
#> # A tibble: 6 × 3
#>   center_index amount distance_m
#>          <int>  <dbl>      <dbl>
#> 1            1     12       110.
#> 2            1     22       111.
#> 3            1      7       113.
#> 4            1     21       115.
#> 5            1      9       127.
#> 6            1     18       127.

# Supply projected coordinates directly; the output keeps x and y unchanged.
projected <- convert_crs_df(Groningen, 4326, 28992,
  x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
points_within_radius(projected, projected$x[1], projected$y[1],
  x = "x", y = "y", crs = 28992)
#>              street number letter suffix postal_code      city amount        x
#> 1       Poelestraat     24      c   <NA>      9712KB Groningen     24 234020.5
#> 2       Poelestraat     24      b   <NA>      9712KB Groningen     24 234021.1
#> 3       Poelestraat     22      a   <NA>      9712KA Groningen     22 234013.1
#> 4      Naberpassage     18   <NA>   <NA>      9712JW Groningen     18 234002.4
#> 5      Nieuwe Markt     15      f   <NA>      9712KN Groningen     15 234015.8
#> 6       Poelestraat     21   <NA>   <NA>      9711PH Groningen     21 234021.5
#> 7      Naberpassage     14   <NA>   <NA>      9712JW Groningen     14 233999.9
#> 8      Nieuwe Markt     15   <NA>   <NA>      9712KN Groningen     15 234013.2
#> 9       Poelestraat     23      a   <NA>      9711PH Groningen     23 234028.4
#> 10     Nieuwe Markt     13      d   <NA>      9712KN Groningen     13 234002.9
#> 11     Nieuwe Markt     13   <NA>   <NA>      9712KN Groningen     13 234002.7
#> 12      Poelestraat      9      a   <NA>      9711PG Groningen      9 233982.7
#> 13      Poelestraat     38      c      2      9712KB Groningen     38 234064.5
#> 14      Peperstraat      7   <NA>   <NA>      9711PC Groningen      7 234042.5
#> 15      Poelestraat     38      c      3      9712KB Groningen     38 234068.3
#> 16      Poelestraat     38      b      5      9712KB Groningen     38 234070.5
#> 17      Poelestraat     12      a   <NA>      9712KA Groningen     12 233969.7
#> 18      Poelestraat      7   <NA>   <NA>      9711PG Groningen      7 233974.7
#> 19     Schoolstraat      2      b      3      9712JS Groningen     24 234073.3
#> 20      Poelestraat     12   <NA>   <NA>      9712KA Groningen     12 233966.4
#> 21      Poelestraat     31      a   <NA>      9711PH Groningen     31 234069.7
#> 22     Schoolstraat      6      b      4      9712JS Groningen      6 234071.4
#> 23     Schoolstraat      6      c      3      9712JS Groningen      6 234070.9
#> 24      Poelestraat     10   <NA>   <NA>      9712KA Groningen     10 233959.8
#> 25      Peperstraat     11   <NA>   <NA>      9711PC Groningen     11 234048.9
#> 26      Poelestraat     31      h   <NA>      9711PH Groningen     31 234072.4
#> 27      Poelestraat      8      a   <NA>      9712KA Groningen      8 233955.0
#> 28      Poelestraat     33      a     12      9711PH Groningen     33 234083.2
#> 29     Schoolstraat     11   <NA>      5      9712JP Groningen     11 234078.4
#> 30     Oosterstraat     12   <NA>   <NA>      9711NT Groningen     12 233966.8
#> 31     Schoolstraat     11   <NA>     10      9712JP Groningen     11 234080.3
#> 32     Schoolstraat     11   <NA>     13      9712JP Groningen     11 234082.6
#> 33     Schoolstraat     11   <NA>     14      9712JP Groningen     11 234082.3
#> 34     Oosterstraat     10      a   <NA>      9711NT Groningen     10 233962.8
#> 35     Schoolstraat     11   <NA>     17      9712JP Groningen     11 234084.6
#> 36      Poelestraat     40      a   <NA>      9712KC Groningen     40 234101.8
#> 37      Poelestraat     35   <NA>     13      9711PJ Groningen     35 234077.0
#> 38     Schoolstraat     11   <NA>     22      9712JP Groningen     11 234086.0
#> 39     Schoolstraat     11   <NA>     34      9712JP Groningen     11 234090.1
#> 40     Schoolstraat     11   <NA>     31      9712JP Groningen     11 234089.0
#> 41        Papengang     64   <NA>   <NA>      9711PA Groningen     64 234024.8
#> 42        Papengang     60   <NA>   <NA>      9711PA Groningen     60 234031.4
#> 43     Schoolstraat     11   <NA>     38      9712JP Groningen     11 234091.7
#> 44      Poelestraat     35   <NA>     24      9711PJ Groningen     35 234082.5
#> 45      Peperstraat     12      d   <NA>      9711PD Groningen     12 234074.2
#> 46      Poelestraat     42   <NA>      1      9712KC Groningen     42 234107.9
#> 47        Papengang     52   <NA>   <NA>      9711PA Groningen     52 234023.6
#> 48      Peperstraat     12      f   <NA>      9711PD Groningen     12 234076.5
#> 49     Oosterstraat     20   <NA>   <NA>      9711NT Groningen     20 233974.9
#> 50   Achter de Muur     32   <NA>   <NA>      9711PR Groningen     32 234101.2
#> 51     Oosterstraat      9   <NA>   <NA>      9711NN Groningen      9 233942.3
#> 52     Oosterstraat     20      a   <NA>      9711NT Groningen     20 233976.0
#> 53        Papengang     30   <NA>   <NA>      9711PA Groningen     30 234033.7
#> 54   Achter de Muur     26   <NA>   <NA>      9711PR Groningen     26 234104.0
#> 55     Oosterstraat     11   <NA>   <NA>      9711NN Groningen     11 233945.6
#> 56      Poelestraat     35   <NA>     26      9711PJ Groningen     35 234087.4
#> 57        Papengang     24   <NA>   <NA>      9711PA Groningen     24 234027.8
#> 58   Achter de Muur     44   <NA>   <NA>      9711PS Groningen     44 234103.0
#> 59      Poelestraat     44   <NA>   <NA>      9712KC Groningen     44 234115.2
#> 60   Achter de Muur     28   <NA>   <NA>      9711PR Groningen     28 234105.4
#> 61     Schoolstraat     19      a   <NA>      9712JP Groningen     19 234073.6
#> 62   Achter de Muur     20   <NA>   <NA>      9711PR Groningen     20 234106.5
#> 63      Peperstraat     19   <NA>   <NA>      9711PC Groningen     19 234062.1
#> 64     Oosterstraat     13   <NA>   <NA>      9711NN Groningen     13 233948.9
#> 65      Peperstraat     14   <NA>   <NA>      9711PD Groningen     14 234074.1
#> 66     Oosterstraat     24   <NA>   <NA>      9711NV Groningen     24 233981.0
#> 67     Schoolstraat     21      a   <NA>      9712JR Groningen     21 234071.8
#> 68  Sint Jansstraat      3   <NA>     10      9712JM Groningen     36 234000.5
#> 69      Poelestraat     39      c   <NA>      9711PK Groningen     39 234118.2
#> 70  Sint Jansstraat      3   <NA>      9      9712JM Groningen     36 233997.7
#> 71  Sint Jansstraat      3   <NA>      6      9712JM Groningen     36 234000.1
#> 72  Sint Jansstraat      3   <NA>      5      9712JM Groningen     36 233997.4
#> 73      Poelestraat     35   <NA>    3e2      9711PJ Groningen     35 234089.6
#> 74     Schoolstraat     25      b   <NA>      9712JR Groningen     25 234069.2
#> 75      Poelestraat     35   <NA>    3e3      9711PJ Groningen     35 234090.6
#> 76      Peperstraat     16      a   <NA>      9711PD Groningen     16 234080.9
#> 77     Oosterstraat     23      a   <NA>      9711NN Groningen     23 233965.2
#> 78     Schoolstraat     27      a   <NA>      9712JR Groningen     27 234067.1
#> 79      Poelestraat     35   <NA>     4e      9711PJ Groningen     35 234097.6
#> 80   Martinikerkhof      8      a   <NA>      9712JG Groningen      8 233931.5
#> 81        Papengang      5   <NA>   <NA>      9711PA Groningen      5 234043.1
#> 82      Poelestraat     35   <NA>     4c      9711PJ Groningen     35 234100.8
#> 83     Schoolstraat     29      b   <NA>      9712JR Groningen     29 234065.7
#> 84     Oosterstraat     23      c   <NA>      9711NN Groningen     23 233960.6
#> 85     Oosterstraat     19      a     21      9711NN Groningen     19 233945.8
#> 86      Poelestraat     35   <NA>     4a      9711PJ Groningen     35 234105.0
#> 87      Peperstraat     18      a   <NA>      9711PD Groningen     18 234082.4
#> 88        Papengang      1   <NA>      2      9711PA Groningen     12 234020.1
#> 89      Poelestraat     49   <NA>   <NA>      9711PK Groningen     49 234140.5
#> 90        Papengang      1   <NA>      1      9711PA Groningen     12 234017.8
#> 91     Oosterstraat     27   <NA>      1      9711NP Groningen     27 233973.3
#> 92     Oosterstraat     19      a     11      9711NN Groningen     19 233932.3
#> 93     Oosterstraat     19      a     13      9711NN Groningen     19 233933.9
#> 94     Oosterstraat     27      b   <NA>      9711NP Groningen     27 233968.1
#> 95  Sint Jansstraat      2      c   <NA>      9712JN Groningen     24 234017.0
#> 96      Poelestraat     54   <NA>   <NA>      9712KC Groningen     54 234149.1
#> 97  Sint Jansstraat      2      e   <NA>      9712JN Groningen     24 234022.5
#> 98     Schuitendiep     21      a   <NA>      9712KE Groningen     21 234137.2
#> 99      Grote Markt     27   <NA>   <NA>      9712HS Groningen     27 233897.6
#> 100    Oosterstraat     19      a     20      9711NN Groningen     19 233932.0
#> 101    Oosterstraat     36      a   <NA>      9711NV Groningen     36 234000.5
#> 102    Schuitendiep     15   <NA>      1      9712KD Groningen     15 234125.8
#> 103    Schuitendiep     25      c   <NA>      9712KE Groningen     25 234150.8
#> 104    Schuitendiep     25   <NA>     1a      9712KE Groningen     25 234153.5
#> 105     Peperstraat     29   <NA>   <NA>      9711PC Groningen     29 234075.7
#> 106     Poelestraat     56      a   <NA>      9712KC Groningen     56 234158.7
#> 107    Schuitendiep     17   <NA>      1      9712KD Groningen     17 234135.9
#> 108    Oosterstraat     33   <NA>   <NA>      9711NP Groningen     33 233983.0
#> 109 Sint Jansstraat     17   <NA>   <NA>      9712JM Groningen     17 234080.3
#> 110    Oosterstraat     40      a   <NA>      9711NV Groningen     40 234005.6
#> 111    Schuitendiep     13   <NA>   <NA>      9712KD Groningen     13 234130.7
#> 112    Oosterstraat     35   <NA>   <NA>      9711NP Groningen     35 233987.7
#> 113 Sint Jansstraat     19      b   <NA>      9712JM Groningen     19 234092.7
#> 114  Gelkingestraat     18      c   <NA>      9711NC Groningen     18 233901.3
#> 115     Peperstraat     22   <NA>      4      9711PE Groningen     22 234099.6
#> 116  Gelkingestraat     14      b   <NA>      9711NC Groningen     14 233893.9
#> 117    Oosterstraat     37      a   <NA>      9711NP Groningen     37 233990.3
#> 118     Grote Markt     39   <NA>   <NA>      9711LV Groningen     39 233871.1
#> 119    Schuitendiep     27      a   <NA>      9711RA Groningen     27 234171.0
#> 120     Peperstraat     33   <NA>   <NA>      9711PC Groningen     33 234081.3
#> 121    Schuitendiep   1007   <NA>   <NA>      9712KD Groningen   1007 234153.4
#> 122  Gelkingestraat     12      a   <NA>      9711NC Groningen     12 233887.3
#> 123  Gelkingestraat     14      a   <NA>      9711NC Groningen     14 233889.0
#> 124     Peperstraat     22   <NA>     22      9711PE Groningen     22 234114.2
#> 125    Schuitendiep     29   <NA>   <NA>      9711RA Groningen     29 234173.8
#> 126    Oosterstraat     39      a   <NA>      9711NP Groningen     39 233992.7
#> 127     Peperstraat     22   <NA>      9      9711PE Groningen     22 234102.1
#> 128     Peperstraat     35   <NA>   <NA>      9711PC Groningen     35 234082.8
#> 129    Schuitendiep      3      a   <NA>      9712KD Groningen     36 234119.0
#> 130    Schuitendiep     31   <NA>   <NA>      9711RA Groningen     31 234179.1
#> 131     Donkersgang      6      a   <NA>      9711NM Groningen      6 233939.5
#> 132 Sint Jansstraat     23      b   <NA>      9712JM Groningen     23 234104.9
#> 133  Gelkingestraat      5   <NA>   <NA>      9711NA Groningen      5 233873.6
#> 134    Schuitendiep      1      b   <NA>      9712KD Groningen     12 234113.6
#> 135 Sint Jansstraat     25   <NA>   <NA>      9712JM Groningen     25 234107.9
#> 136    Schuitendiep   1012   <NA>   <NA>      9711RJ Groningen   1012 234184.4
#> 137    Oosterstraat     46   <NA>   <NA>      9711NW Groningen     46 234019.8
#> 138    Oosterstraat     43      a   <NA>      9711NR Groningen     43 233998.1
#> 139  Gelkingestraat      7   <NA>   <NA>      9711NA Groningen      7 233874.9
#> 140  Gelkingestraat     32   <NA>   <NA>      9711ND Groningen     32 233914.4
#> 141    Oosterstraat     48   <NA>   <NA>      9711NW Groningen     48 234021.1
#> 142     Donkersgang      2      e   <NA>      9711NM Groningen     24 233943.7
#> 143  Gelkingestraat      5   <NA>      3      9711NA Groningen      5 233871.2
#> 144  Gelkingestraat     11   <NA>   <NA>      9711NA Groningen     11 233879.9
#> 145  Gelkingestraat      5   <NA>      6      9711NA Groningen      5 233871.7
#> 146  Gelkingestraat     34   <NA>   <NA>      9711ND Groningen     34 233918.2
#> 147  Gelkingestraat     13   <NA>   <NA>      9711NA Groningen     13 233881.4
#> 148    Schuitendiep     35   <NA>   <NA>      9711RA Groningen     35 234186.6
#> 149    Schuitendiep   1001   <NA>   <NA>      9712KD Groningen   1001 234133.4
#> 150  Gelkingestraat      5   <NA>     14      9711NA Groningen      5 233871.6
#> 151  Gelkingestraat      5   <NA>      1      9711NA Groningen      5 233867.8
#> 152  Gelkingestraat      5   <NA>      4      9711NA Groningen      5 233868.3
#> 153  Gelkingestraat     15   <NA>      1      9711NA Groningen     15 233884.7
#> 154  Gelkingestraat     15   <NA>      3      9711NA Groningen     15 233885.9
#> 155    Schuitendiep   1004   <NA>   <NA>      9711RJ Groningen   1004 234151.9
#> 156  Gelkingestraat     15   <NA>      5      9711NA Groningen     15 233887.3
#> 157    Oosterstraat     47   <NA>   <NA>      9711NR Groningen     47 234003.2
#> 158      Mussengang      2   <NA>   <NA>      9711RP Groningen     24 234179.6
#> 159    Schuitendiep     28      b   <NA>      9711RC Groningen     28 234176.1
#> 160    Oosterstraat     49   <NA>   <NA>      9711NR Groningen     49 234005.3
#> 161    Oosterstraat     52      a   <NA>      9711NW Groningen     52 234030.5
#> 162    Schuitendiep     42   <NA>   <NA>      9711RD Groningen     42 234196.8
#> 163  Gelkingestraat     46      d   <NA>      9711NE Groningen     46 233948.2
#> 164  Gelkingestraat      3   <NA>      2      9711NA Groningen     36 233859.6
#> 165  Gelkingestraat     42   <NA>   <NA>      9711ND Groningen     42 233930.1
#> 166    Oosterstraat     52      d   <NA>      9711NW Groningen     52 234036.2
#> 167  Gelkingestraat      3   <NA>      8      9711NA Groningen     36 233860.8
#> 168    Schuitendiep     28   <NA>      1      9711RC Groningen     28 234178.1
#> 169  Gelkingestraat      3      e   <NA>      9711NA Groningen     36 233855.3
#> 170  Gelkingestraat      3      a   <NA>      9711NA Groningen     36 233853.0
#> 171     Grote Markt     43      c   <NA>      9711LW Groningen     43 233840.7
#> 172  Gelkingestraat      3      g   <NA>      9711NA Groningen     36 233854.1
#> 173  Gelkingestraat     21   <NA>   <NA>      9711NA Groningen     21 233905.5
#> 174  Gelkingestraat     13      a   <NA>      9711NA Groningen     13 233865.3
#> 175  Gelkingestraat      5   <NA>     16      9711NA Groningen      5 233852.9
#> 176     Grote Markt     23   <NA>   <NA>      9712HR Groningen     23 233845.3
#> 177  Gelkingestraat     25   <NA>   <NA>      9711NA Groningen     25 233911.3
#> 178     Grote Markt     44      a   <NA>      9711LW Groningen     44 233831.6
#> 179    Schuitendiep     43      a   <NA>      9711RB Groningen     43 234198.4
#> 180      Hoogstraat      9   <NA>   <NA>      9711LN Groningen      9 233896.4
#> 181     Grote Markt     24   <NA>      1      9712HV Groningen     24 233842.4
#> 182      Tuinstraat      6      d   <NA>      9711VD Groningen      6 234208.1
#> 183  Gelkingestraat     27   <NA>   <NA>      9711NB Groningen     27 233913.8
#> 184    Schuitendiep     45      a      b      9711RB Groningen     45 234198.6
#> 185    Schuitendiep     52      b   <NA>      9711RD Groningen     52 234219.3
#> 186    Schuitendiep     54      a   <NA>      9711RD Groningen     54 234220.2
#>            y distance_m
#> 1   581965.1   0.000000
#> 2   581963.0   2.194472
#> 3   581962.3   7.880401
#> 4   581958.8  19.107417
#> 5   581984.6  20.120185
#> 6   581943.2  21.900302
#> 7   581954.7  23.031618
#> 8   581987.2  23.274019
#> 9   581943.0  23.489603
#> 10  581982.8  24.973693
#> 11  581984.7  26.558292
#> 12  581941.8  44.370089
#> 13  581977.4  45.701194
#> 14  581923.8  46.742139
#> 15  581978.1  49.514056
#> 16  581968.8  50.141777
#> 17  581960.4  51.030293
#> 18  581941.9  51.336271
#> 19  581973.1  53.399629
#> 20  581959.8  54.379825
#> 21  581939.4  55.507115
#> 22  581989.2  56.373219
#> 23  581997.2  59.779782
#> 24  581959.1  61.028540
#> 25  581907.8  63.895638
#> 26  581927.0  64.353462
#> 27  581958.7  65.754395
#> 28  581922.9  75.567866
#> 29  582017.3  77.947240
#> 30  581906.7  79.342019
#> 31  582017.7  79.631974
#> 32  582015.2  79.840912
#> 33  582016.7  80.593011
#> 34  581908.5  80.807305
#> 35  582014.4  80.882402
#> 36  581967.0  81.369939
#> 37  581903.3  83.705267
#> 38  582017.6  83.918917
#> 39  582015.7  86.072252
#> 40  582019.8  87.661590
#> 41  581877.4  87.787604
#> 42  581877.6  88.184975
#> 43  582017.2  88.247251
#> 44  581901.7  88.611635
#> 45  581893.4  89.559000
#> 46  581986.2  89.893755
#> 47  581875.1  90.040072
#> 48  581894.3  90.250307
#> 49  581886.3  90.986369
#> 50  581920.1  92.361925
#> 51  581915.4  92.680028
#> 52  581883.7  92.730628
#> 53  581873.0  93.033192
#> 54  581922.0  93.951632
#> 55  581907.9  94.232810
#> 56  581898.7  94.266520
#> 57  581870.9  94.471009
#> 58  581918.8  94.574277
#> 59  581970.3  94.882613
#> 60  581922.3  95.102567
#> 61  582044.2  95.301407
#> 62  581924.0  95.347668
#> 63  581877.1  97.280826
#> 64  581897.9  98.173274
#> 65  581882.7  98.275447
#> 66  581874.4  98.867518
#> 67  582049.7  98.999646
#> 68  582063.5 100.468835
#> 69  581940.8 100.719311
#> 70  582063.2 100.746068
#> 71  582065.5 102.420428
#> 72  582065.2 102.797598
#> 73  581888.4 103.266849
#> 74  582058.7 105.496755
#> 75  581886.0 105.681385
#> 76  581874.2 109.138183
#> 77  581869.2 110.733099
#> 78  582065.6 110.827623
#> 79  581883.8 112.021302
#> 80  582035.7 113.588605
#> 81  581853.7 113.619335
#> 82  581884.7 113.634892
#> 83  582069.4 113.695268
#> 84  581867.0 114.899167
#> 85  581875.1 116.961365
#> 86  581882.7 117.986065
#> 87  581864.6 118.062667
#> 88  581845.6 119.475670
#> 89  581958.5 120.233230
#> 90  581844.6 120.498681
#> 91  581851.5 122.940888
#> 92  581876.8 124.819906
#> 93  581872.1 127.067827
#> 94  581848.7 127.578366
#> 95  582093.6 128.615260
#> 96  581978.4 129.333122
#> 97  582094.5 129.412641
#> 98  582024.4 130.945977
#> 99  582013.9 132.254534
#> 100 581865.8 133.023834
#> 101 581833.1 133.467066
#> 102 582048.1 134.068314
#> 103 582002.2 135.476536
#> 104 581993.6 136.079241
#> 105 581839.8 136.849186
#> 106 581980.6 139.100585
#> 107 582043.4 139.518859
#> 108 581828.8 141.303362
#> 109 582095.3 143.318035
#> 110 581821.2 144.658168
#> 111 582058.9 144.749633
#> 112 581823.3 145.511889
#> 113 582094.7 148.373376
#> 114 581874.8 149.549997
#> 115 581838.0 149.658177
#> 116 581884.6 150.059932
#> 117 581816.8 151.354457
#> 118 581938.5 151.767670
#> 119 581944.5 151.892748
#> 120 581825.1 152.581208
#> 121 582043.0 154.074157
#> 122 581887.0 154.384324
#> 123 581882.6 155.240421
#> 124 581841.0 155.476423
#> 125 581936.6 155.876105
#> 126 581811.6 155.996943
#> 127 581830.7 157.184345
#> 128 581820.5 157.461184
#> 129 582089.3 158.540385
#> 130 581928.5 162.755795
#> 131 581823.1 163.489126
#> 132 582106.3 164.528952
#> 133 581889.9 165.011493
#> 134 582101.4 165.101809
#> 135 582106.9 166.577567
#> 136 581997.5 167.111920
#> 137 581797.1 167.932484
#> 138 581798.4 168.130763
#> 139 581878.8 169.226997
#> 140 581832.7 169.637099
#> 141 581794.4 170.668992
#> 142 581812.4 170.891153
#> 143 581880.6 171.552513
#> 144 581866.3 171.811923
#> 145 581878.7 172.002372
#> 146 581826.2 172.472965
#> 147 581860.9 173.729435
#> 148 581911.9 174.387604
#> 149 582098.4 174.710459
#> 150 581873.4 174.859932
#> 151 581878.9 175.362584
#> 152 581877.2 175.740863
#> 153 581853.5 175.783661
#> 154 581850.6 176.708777
#> 155 582083.5 176.915193
#> 156 581847.7 177.545158
#> 157 581787.6 178.352851
#> 158 582051.4 181.024111
#> 159 582059.6 182.066810
#> 160 581783.2 182.522691
#> 161 581782.6 182.778802
#> 162 582015.6 183.383121
#> 163 581795.5 184.304084
#> 164 581874.9 184.464301
#> 165 581804.0 184.681026
#> 166 581780.8 184.910610
#> 167 581871.9 184.920955
#> 168 582061.9 185.005107
#> 169 581881.7 185.065121
#> 170 581882.5 186.740962
#> 171 581913.7 187.033442
#> 172 581879.2 187.249374
#> 173 581814.1 189.758164
#> 174 581852.7 191.572763
#> 175 581870.2 192.576426
#> 176 582050.2 194.729561
#> 177 581803.7 194.844709
#> 178 581915.4 195.330037
#> 179 581883.7 195.624155
#> 180 581810.6 198.140964
#> 181 582052.5 198.408227
#> 182 582030.3 198.592237
#> 183 581797.4 198.795715
#> 184 581875.4 199.401683
#> 185 581985.1 199.857533
#> 186 581975.6 199.936967

points_sf <- sf::st_as_sf(projected, coords = c("x", "y"), crs = 28992)
points_within_radius(points_sf, projected$x[1], projected$y[1])
#> Simple feature collection with 186 features and 8 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 233831.6 ymin: 581780.8 xmax: 234220.2 ymax: 582106.9
#> Projected CRS: Amersfoort / RD New
#> First 10 features:
#>          street number letter suffix postal_code      city amount
#> 1   Poelestraat     24      c   <NA>      9712KB Groningen     24
#> 2   Poelestraat     24      b   <NA>      9712KB Groningen     24
#> 3   Poelestraat     22      a   <NA>      9712KA Groningen     22
#> 4  Naberpassage     18   <NA>   <NA>      9712JW Groningen     18
#> 5  Nieuwe Markt     15      f   <NA>      9712KN Groningen     15
#> 6   Poelestraat     21   <NA>   <NA>      9711PH Groningen     21
#> 7  Naberpassage     14   <NA>   <NA>      9712JW Groningen     14
#> 8  Nieuwe Markt     15   <NA>   <NA>      9712KN Groningen     15
#> 9   Poelestraat     23      a   <NA>      9711PH Groningen     23
#> 10 Nieuwe Markt     13      d   <NA>      9712KN Groningen     13
#>                     geometry distance_m
#> 1  POINT (234020.5 581965.1)   0.000000
#> 2    POINT (234021.1 581963)   2.194472
#> 3  POINT (234013.1 581962.3)   7.880401
#> 4  POINT (234002.4 581958.8)  19.107417
#> 5  POINT (234015.8 581984.6)  20.120185
#> 6  POINT (234021.5 581943.2)  21.900302
#> 7  POINT (233999.9 581954.7)  23.031618
#> 8  POINT (234013.2 581987.2)  23.274019
#> 9    POINT (234028.4 581943)  23.489603
#> 10 POINT (234002.9 581982.8)  24.973693
```
