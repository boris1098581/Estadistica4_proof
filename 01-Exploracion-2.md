Basic Example
================
Boris Miranda
2025-14-01

# Librerias

``` r
library(ggplot2)
library(dplyr)
```

    ## 
    ## Attaching package: 'dplyr'

    ## The following objects are masked from 'package:stats':
    ## 
    ##     filter, lag

    ## The following objects are masked from 'package:base':
    ## 
    ##     intersect, setdiff, setequal, union

# Letura de datos

``` r
data_path <- file.path("D://Estadistica4_proof")
data_file <- file.path(data_path, "vgsales.csv")
data.vg.raw <- read.csv(data_file,
                 stringsAsFactors = F,na.strings = ".",header = T,sep=";")
head(data.vg.raw)
```

    ##   Rank                     Name Platform Year        Genre Publisher NA_Sales
    ## 1    1               Wii Sports      Wii 2006       Sports  Nintendo    41.49
    ## 2    2        Super Mario Bros.      NES 1985     Platform  Nintendo    29.08
    ## 3    3           Mario Kart Wii      Wii 2008       Racing  Nintendo    15.85
    ## 4    4        Wii Sports Resort      Wii 2009       Sports  Nintendo    15.75
    ## 5    5 Pokemon Red/Pokemon Blue       GB 1996 Role-Playing  Nintendo    11.27
    ## 6    6                   Tetris       GB 1989       Puzzle  Nintendo    23.20
    ##   EU_Sales JP_Sales Other_Sales Global_Sales
    ## 1    29.02     3.77        8.46        82.74
    ## 2     3.58     6.81        0.77        40.24
    ## 3    12.88     3.79        3.31        35.82
    ## 4    11.01     3.28        2.96        33.00
    ## 5     8.89    10.22        1.00        31.37
    ## 6     2.26     4.22        0.58        30.26

``` r
str(data.vg.raw)
```

    ## 'data.frame':    16598 obs. of  11 variables:
    ##  $ Rank        : int  1 2 3 4 5 6 7 8 9 10 ...
    ##  $ Name        : chr  "Wii Sports" "Super Mario Bros." "Mario Kart Wii" "Wii Sports Resort" ...
    ##  $ Platform    : chr  "Wii" "NES" "Wii" "Wii" ...
    ##  $ Year        : chr  "2006" "1985" "2008" "2009" ...
    ##  $ Genre       : chr  "Sports" "Platform" "Racing" "Sports" ...
    ##  $ Publisher   : chr  "Nintendo" "Nintendo" "Nintendo" "Nintendo" ...
    ##  $ NA_Sales    : num  41.5 29.1 15.8 15.8 11.3 ...
    ##  $ EU_Sales    : num  29.02 3.58 12.88 11.01 8.89 ...
    ##  $ JP_Sales    : num  3.77 6.81 3.79 3.28 10.22 ...
    ##  $ Other_Sales : num  8.46 0.77 3.31 2.96 1 0.58 2.9 2.85 2.26 0.47 ...
    ##  $ Global_Sales: num  82.7 40.2 35.8 33 31.4 ...

``` r
summary(data.vg.raw)
```

    ##       Rank           Name             Platform             Year          
    ##  Min.   :    1   Length:16598       Length:16598       Length:16598      
    ##  1st Qu.: 4151   Class :character   Class :character   Class :character  
    ##  Median : 8300   Mode  :character   Mode  :character   Mode  :character  
    ##  Mean   : 8301                                                           
    ##  3rd Qu.:12450                                                           
    ##  Max.   :16600                                                           
    ##                                                                          
    ##     Genre            Publisher            NA_Sales          EU_Sales      
    ##  Length:16598       Length:16598       Min.   : 0.0000   Min.   : 0.0000  
    ##  Class :character   Class :character   1st Qu.: 0.0000   1st Qu.: 0.0000  
    ##  Mode  :character   Mode  :character   Median : 0.0800   Median : 0.0200  
    ##                                        Mean   : 0.2651   Mean   : 0.1469  
    ##                                        3rd Qu.: 0.2400   3rd Qu.: 0.1100  
    ##                                        Max.   :41.4900   Max.   :29.0200  
    ##                                        NA's   :26        NA's   :26       
    ##     JP_Sales         Other_Sales        Global_Sales    
    ##  Min.   : 0.00000   Min.   : 0.00000   Min.   : 0.0100  
    ##  1st Qu.: 0.00000   1st Qu.: 0.00000   1st Qu.: 0.0600  
    ##  Median : 0.00000   Median : 0.01000   Median : 0.1700  
    ##  Mean   : 0.07784   Mean   : 0.04813   Mean   : 0.5382  
    ##  3rd Qu.: 0.04000   3rd Qu.: 0.04000   3rd Qu.: 0.4800  
    ##  Max.   :10.22000   Max.   :10.57000   Max.   :82.7400  
    ##  NA's   :26         NA's   :26         NA's   :26

# Limpieza de datos

``` r
data.vg <- data.vg.raw 
data.vg$Platform <- factor(data.vg$Platform)
data.vg$Year <- as.numeric(data.vg$Year)
```

    ## Warning: NAs introduced by coercion

``` r
summary(data.vg)
```

    ##       Rank           Name              Platform         Year     
    ##  Min.   :    1   Length:16598       DS     :2163   Min.   :1980  
    ##  1st Qu.: 4151   Class :character   PS2    :2160   1st Qu.:2003  
    ##  Median : 8300   Mode  :character   Wii    :1325   Median :2007  
    ##  Mean   : 8301                      PS3    :1323   Mean   :2006  
    ##  3rd Qu.:12450                      X360   :1259   3rd Qu.:2010  
    ##  Max.   :16600                      PSP    :1209   Max.   :2020  
    ##                                     (Other):7159   NA's   :297   
    ##     Genre            Publisher            NA_Sales          EU_Sales      
    ##  Length:16598       Length:16598       Min.   : 0.0000   Min.   : 0.0000  
    ##  Class :character   Class :character   1st Qu.: 0.0000   1st Qu.: 0.0000  
    ##  Mode  :character   Mode  :character   Median : 0.0800   Median : 0.0200  
    ##                                        Mean   : 0.2651   Mean   : 0.1469  
    ##                                        3rd Qu.: 0.2400   3rd Qu.: 0.1100  
    ##                                        Max.   :41.4900   Max.   :29.0200  
    ##                                        NA's   :26        NA's   :26       
    ##     JP_Sales         Other_Sales        Global_Sales    
    ##  Min.   : 0.00000   Min.   : 0.00000   Min.   : 0.0100  
    ##  1st Qu.: 0.00000   1st Qu.: 0.00000   1st Qu.: 0.0600  
    ##  Median : 0.00000   Median : 0.01000   Median : 0.1700  
    ##  Mean   : 0.07784   Mean   : 0.04813   Mean   : 0.5382  
    ##  3rd Qu.: 0.04000   3rd Qu.: 0.04000   3rd Qu.: 0.4800  
    ##  Max.   :10.22000   Max.   :10.57000   Max.   :82.7400  
    ##  NA's   :26         NA's   :26         NA's   :26

``` r
str(data.vg.raw)
```

    ## 'data.frame':    16598 obs. of  11 variables:
    ##  $ Rank        : int  1 2 3 4 5 6 7 8 9 10 ...
    ##  $ Name        : chr  "Wii Sports" "Super Mario Bros." "Mario Kart Wii" "Wii Sports Resort" ...
    ##  $ Platform    : chr  "Wii" "NES" "Wii" "Wii" ...
    ##  $ Year        : chr  "2006" "1985" "2008" "2009" ...
    ##  $ Genre       : chr  "Sports" "Platform" "Racing" "Sports" ...
    ##  $ Publisher   : chr  "Nintendo" "Nintendo" "Nintendo" "Nintendo" ...
    ##  $ NA_Sales    : num  41.5 29.1 15.8 15.8 11.3 ...
    ##  $ EU_Sales    : num  29.02 3.58 12.88 11.01 8.89 ...
    ##  $ JP_Sales    : num  3.77 6.81 3.79 3.28 10.22 ...
    ##  $ Other_Sales : num  8.46 0.77 3.31 2.96 1 0.58 2.9 2.85 2.26 0.47 ...
    ##  $ Global_Sales: num  82.7 40.2 35.8 33 31.4 ...

``` r
unique(data.vg.raw$Year)
```

    ##  [1] "2006" "1985" "2008" "2009" "1996" "1989" "1984" "2005" "1999" "2007"
    ## [11] "2010" "2013" "2004" "1990" "1988" "2002" "2001" "2011" "1998" "2015"
    ## [21] "2012" "2014" "1992" "1997" "1993" "1994" "1982" "2003" "1986" "2000"
    ## [31] "N/A"  "1995" "2016" "1991" "1981" "1987" "1980" "1983" "2020" ""    
    ## [41] "2017"

``` r
head(filter(data.vg.raw, Year=="N/A"))
```

    ##   Rank                       Name Platform Year    Genre
    ## 1  180            Madden NFL 2004      PS2  N/A   Sports
    ## 2  378           FIFA Soccer 2004      PS2  N/A   Sports
    ## 3  432 LEGO Batman: The Videogame      Wii  N/A   Action
    ## 4  471 wwe Smackdown vs. Raw 2006      PS2  N/A Fighting
    ## 5  608             Space Invaders     2600  N/A  Shooter
    ## 6  625                  Rock Band     X360  N/A     Misc
    ##                                Publisher NA_Sales EU_Sales JP_Sales Other_Sales
    ## 1                        Electronic Arts     4.26     0.26     0.01        0.71
    ## 2                        Electronic Arts     0.59     2.36     0.04        0.51
    ## 3 Warner Bros. Interactive Entertainment     1.86     1.02     0.00        0.29
    ## 4                                    N/A     1.57     1.02     0.00        0.41
    ## 5                                  Atari     2.36     0.14     0.00        0.03
    ## 6                        Electronic Arts     1.93     0.34     0.00        0.21
    ##   Global_Sales
    ## 1         5.23
    ## 2         3.49
    ## 3         3.17
    ## 4         3.00
    ## 5         2.53
    ## 6         2.48

``` r
unique(data.vg$Platform)
```

    ##  [1] Wii  NES  GB   DS   X360 PS3  PS2  SNES GBA  3DS  PS4  N64  PS   XB   PC  
    ## [16] 2600 PSP  XOne GC   WiiU GEN  DC   PSV  SAT  SCD  WS   NG        TG16 3DO 
    ## [31] GG   PCFX
    ## 32 Levels:  2600 3DO 3DS DC DS GB GBA GC GEN GG N64 NES NG PC PCFX PS ... XOne

``` r
filter(data.vg, Name=="FIFA 15")
```

    ##   Rank    Name Platform Year  Genre       Publisher NA_Sales EU_Sales JP_Sales
    ## 1  125 FIFA 15      PS4 2014 Sports Electronic Arts     0.79     4.29     0.05
    ## 2  220 FIFA 15      PS3 2014 Sports Electronic Arts     0.57     3.14     0.04
    ## 3  450 FIFA 15     X360 2014 Sports Electronic Arts     0.78     2.02     0.00
    ## 4  762 FIFA 15     XOne 2014 Sports Electronic Arts     0.60     1.41     0.00
    ## 5 2477 FIFA 15      PSV 2014 Sports Electronic Arts     0.13     0.48     0.04
    ## 6 2718 FIFA 15      Wii 2014 Sports Electronic Arts     0.24     0.46     0.00
    ## 7 4370 FIFA 15      3DS 2014 Sports Electronic Arts     0.09     0.33     0.00
    ## 8 5913 FIFA 15       PC 2014 Sports Electronic Arts     0.00     0.27     0.00
    ##   Other_Sales Global_Sales
    ## 1        1.47         6.59
    ## 2        1.07         4.82
    ## 3        0.30         3.11
    ## 4        0.14         2.15
    ## 5        0.19         0.84
    ## 6        0.06         0.76
    ## 7        0.03         0.45
    ## 8        0.03         0.30

``` r
hist(data.vg$NA_Sales )
```

![](01-Exploracion-2_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

Calculemos la proporcion de los datos missings Esto nos ayudará a
decidir la estrategia (borrar vs. llenar)

``` r
# Contar NA por columna
na_por_columna <- colSums(is.na(data.vg))
print("NA por columna:")
```

    ## [1] "NA por columna:"

``` r
print(na_por_columna)
```

    ##         Rank         Name     Platform         Year        Genre    Publisher 
    ##            0            0            0          297            0            0 
    ##     NA_Sales     EU_Sales     JP_Sales  Other_Sales Global_Sales 
    ##           26           26           26           26           26

``` r
# Porcentaje de NA por columna
porcentaje_na <- colMeans(is.na(data.vg)) * 100
print("Porcentaje de NA por columna:")
```

    ## [1] "Porcentaje de NA por columna:"

``` r
print(round(porcentaje_na, 2))
```

    ##         Rank         Name     Platform         Year        Genre    Publisher 
    ##         0.00         0.00         0.00         1.79         0.00         0.00 
    ##     NA_Sales     EU_Sales     JP_Sales  Other_Sales Global_Sales 
    ##         0.16         0.16         0.16         0.16         0.16

``` r
length(unique(data.vg$Publisher))
```

    ## [1] 580

``` r
filter(data.vg, Publisher==" ")
```

    ##  [1] Rank         Name         Platform     Year         Genre       
    ##  [6] Publisher    NA_Sales     EU_Sales     JP_Sales     Other_Sales 
    ## [11] Global_Sales
    ## <0 rows> (or 0-length row.names)

A año le faltan 271 valores (aprox 1,63%). Dado que este porcentajee es
muy pequeño, la estrategia más segura y sencilla es eliminar estas
filas. Intentar ‘adivinar’ (imputar) el año o la editorial podría
generar interferencias y llevar a conclusiones incorrectas. Queremos que
nuestro análisis se base en datos completos y precisos. Usaremos
.dropna() para eliminar las filas que contienen valores NaN en las
columnas especificadas.

Este reporte lo veré en GITHUB

``` r
# DataFrame de ejemplo con missing values

print("DataFrame original:")
```

    ## [1] "DataFrame original:"

``` r
print(head(data.vg))
```

    ##   Rank                     Name Platform Year        Genre Publisher NA_Sales
    ## 1    1               Wii Sports      Wii 2006       Sports  Nintendo    41.49
    ## 2    2        Super Mario Bros.      NES 1985     Platform  Nintendo    29.08
    ## 3    3           Mario Kart Wii      Wii 2008       Racing  Nintendo    15.85
    ## 4    4        Wii Sports Resort      Wii 2009       Sports  Nintendo    15.75
    ## 5    5 Pokemon Red/Pokemon Blue       GB 1996 Role-Playing  Nintendo    11.27
    ## 6    6                   Tetris       GB 1989       Puzzle  Nintendo    23.20
    ##   EU_Sales JP_Sales Other_Sales Global_Sales
    ## 1    29.02     3.77        8.46        82.74
    ## 2     3.58     6.81        0.77        40.24
    ## 3    12.88     3.79        3.31        35.82
    ## 4    11.01     3.28        2.96        33.00
    ## 5     8.89    10.22        1.00        31.37
    ## 6     2.26     4.22        0.58        30.26

``` r
cat("Filas originales:", nrow(data.vg), "\n\n")
```

    ## Filas originales: 16598

``` r
# Método 1: na.omit() - Elimina filas con cualquier NA
df_sin_na <- na.omit(data.vg)
print("Con na.omit():")
```

    ## [1] "Con na.omit():"

``` r
print(head(df_sin_na))
```

    ##   Rank                     Name Platform Year        Genre Publisher NA_Sales
    ## 1    1               Wii Sports      Wii 2006       Sports  Nintendo    41.49
    ## 2    2        Super Mario Bros.      NES 1985     Platform  Nintendo    29.08
    ## 3    3           Mario Kart Wii      Wii 2008       Racing  Nintendo    15.85
    ## 4    4        Wii Sports Resort      Wii 2009       Sports  Nintendo    15.75
    ## 5    5 Pokemon Red/Pokemon Blue       GB 1996 Role-Playing  Nintendo    11.27
    ## 6    6                   Tetris       GB 1989       Puzzle  Nintendo    23.20
    ##   EU_Sales JP_Sales Other_Sales Global_Sales
    ## 1    29.02     3.77        8.46        82.74
    ## 2     3.58     6.81        0.77        40.24
    ## 3    12.88     3.79        3.31        35.82
    ## 4    11.01     3.28        2.96        33.00
    ## 5     8.89    10.22        1.00        31.37
    ## 6     2.26     4.22        0.58        30.26

``` r
cat("Filas después de na.omit():", nrow(df_sin_na), "\n\n")
```

    ## Filas después de na.omit(): 16301

``` r
# Método 2: complete.cases() - Más control
df_completo <- data.vg[complete.cases(data.vg), ]
print("Con complete.cases():")
```

    ## [1] "Con complete.cases():"

``` r
print(head(df_completo))
```

    ##   Rank                     Name Platform Year        Genre Publisher NA_Sales
    ## 1    1               Wii Sports      Wii 2006       Sports  Nintendo    41.49
    ## 2    2        Super Mario Bros.      NES 1985     Platform  Nintendo    29.08
    ## 3    3           Mario Kart Wii      Wii 2008       Racing  Nintendo    15.85
    ## 4    4        Wii Sports Resort      Wii 2009       Sports  Nintendo    15.75
    ## 5    5 Pokemon Red/Pokemon Blue       GB 1996 Role-Playing  Nintendo    11.27
    ## 6    6                   Tetris       GB 1989       Puzzle  Nintendo    23.20
    ##   EU_Sales JP_Sales Other_Sales Global_Sales
    ## 1    29.02     3.77        8.46        82.74
    ## 2     3.58     6.81        0.77        40.24
    ## 3    12.88     3.79        3.31        35.82
    ## 4    11.01     3.28        2.96        33.00
    ## 5     8.89    10.22        1.00        31.37
    ## 6     2.26     4.22        0.58        30.26

``` r
cat("Filas después de complete.cases():", nrow(df_completo), "\n")
```

    ## Filas después de complete.cases(): 16301

``` r
data.vg  <- data.vg[complete.cases(data.vg), ]
dim(data.vg)
```

    ## [1] 16301    11

# Tendencia Central

``` r
summary(data.vg$Global_Sales)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   0.010   0.060   0.170   0.541   0.480  82.740

``` r
hist(data.vg$Global_Sales)
```

![](01-Exploracion-2_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

``` r
hist(filter(data.vg,Global_Sales < 5)$Global_Sales)
```

![](01-Exploracion-2_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

``` r
set.seed(13)
N <- dim(data.vg)[1]
indices_muestra <- sample(1:N,200,replace = TRUE)
data.muestra<-data.vg[indices_muestra, ]
summary(data.muestra$Global_Sales)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   0.010   0.070   0.185   0.386   0.365   6.430

``` r
summary(data.vg$Global_Sales)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   0.010   0.060   0.170   0.541   0.480  82.740

``` r
dim(filter(data.vg, Global_Sales<2))
```

    ## [1] 15460    11

``` r
dim(data.vg)
```

    ## [1] 16301    11

``` r
dim( filter(data.vg, Global_Sales<2) )[1]  /  dim(data.vg)[1]
```

    ## [1] 0.9484081

``` r
data.vg.pobint <- filter(data.vg, Global_Sales<2)
summary(data.vg.pobint$Global_Sales)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##  0.0100  0.0600  0.1600  0.3129  0.4100  1.9900

``` r
set.seed(10)
N <- dim(data.vg.pobint)[1]
indices_muestra <- sample(1:N,200,replace = TRUE)
data.muestra<-data.vg.pobint[indices_muestra, ]
summary(data.muestra$Global_Sales)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##  0.0100  0.0600  0.1600  0.3146  0.3950  1.9400

Graficos

``` r
df1 <- data.vg.pobint

# Histograma agrupado por categoría
ggplot(df1 , aes(x = Global_Sales) ) + 
  geom_histogram(alpha = 0.4, bins = 20) + 
  labs(title = "Histograma de Ventas Globales de la poblacion de interes",
       x = "Ventas globales",
       y = "Frecuencia") +
  theme_minimal()
```

![](01-Exploracion-2_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

``` r
df2 <- data.muestra

# Histograma agrupado por categoría
ggplot(df2 , aes(x = Global_Sales) ) + 
  geom_histogram(alpha = 0.4, bins = 20) + 
  labs(title = "Histograma de Ventas Globales de la muestra",
       x = "Ventas globales",
       y = "Frecuencia") +
  theme_minimal()
```

![](01-Exploracion-2_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

Población:

``` r
summary(df1)
```

    ##       Rank           Name              Platform         Year     
    ##  Min.   :  853   Length:15460       DS     :2071   Min.   :1980  
    ##  1st Qu.: 4772   Class :character   PS2    :1996   1st Qu.:2003  
    ##  Median : 8712   Mode  :character   Wii    :1227   Median :2007  
    ##  Mean   : 8713                      PS3    :1194   Mean   :2006  
    ##  3rd Qu.:12646                      PSP    :1173   3rd Qu.:2010  
    ##  Max.   :16600                      PS     :1123   Max.   :2020  
    ##                                     (Other):6676                 
    ##     Genre            Publisher            NA_Sales         EU_Sales      
    ##  Length:15460       Length:15460       Min.   :0.0000   Min.   :0.00000  
    ##  Class :character   Class :character   1st Qu.:0.0000   1st Qu.:0.00000  
    ##  Mode  :character   Mode  :character   Median :0.0700   Median :0.02000  
    ##                                        Mean   :0.1561   Mean   :0.07996  
    ##                                        3rd Qu.:0.2000   3rd Qu.:0.09000  
    ##                                        Max.   :1.9400   Max.   :1.58000  
    ##                                                                          
    ##     JP_Sales        Other_Sales       Global_Sales   
    ##  Min.   :0.00000   Min.   :0.00000   Min.   :0.0100  
    ##  1st Qu.:0.00000   1st Qu.:0.00000   1st Qu.:0.0600  
    ##  Median :0.00000   Median :0.01000   Median :0.1600  
    ##  Mean   :0.04976   Mean   :0.02679   Mean   :0.3129  
    ##  3rd Qu.:0.03000   3rd Qu.:0.03000   3rd Qu.:0.4100  
    ##  Max.   :1.71000   Max.   :1.33000   Max.   :1.9900  
    ## 

Muestreo:

``` r
set.seed(123)
indices_muestra <- sample(1:5,2,replace = FALSE)
df2[indices_muestra,]
```

    ##        Rank                           Name Platform Year  Genre
    ## 11594 12645 Jewel Master: Cradle of Persia       DS 2012 Puzzle
    ## 3721   4626  Jikkyou Powerful Pro Yakyuu 6      N64 1999 Sports
    ##                          Publisher NA_Sales EU_Sales JP_Sales Other_Sales
    ## 11594            Rising Star Games        0     0.05     0.00        0.01
    ## 3721  Konami Digital Entertainment        0     0.00     0.39        0.03
    ##       Global_Sales
    ## 11594         0.06
    ## 3721          0.42

``` r
# 1. Calcular la suma total de las ventas globales
total_ventas <- sum(df1$Global_Sales)

# 2. Calcular la frecuencia relativa (o proporción)
#    Dividiendo cada valor por la suma total
df1$Frecuencia_Relativa <- df1$Global_Sales / total_ventas

# O, en una sola línea:
# df1$Frecuencia_Relativa <- df1$Global_Sales / sum(df1$Global_Sales)

# 3. Mostrar las últimas filas del data frame para verificar la nueva columna
tail(df1)
```

    ##        Rank                                             Name Platform Year
    ## 15455 16595                                         Plushees       DS 2008
    ## 15456 16596               Woody Woodpecker in Crazy Castle 5      GBA 2002
    ## 15457 16597                    Men in Black II: Alien Escape       GC 2003
    ## 15458 16598 SCORE International Baja 1000: The Official Game      PS2 2008
    ## 15459 16599                                       Know How 2       DS 2010
    ## 15460 16600                                 Spirits & Spells      GBA 2003
    ##            Genre  Publisher NA_Sales EU_Sales JP_Sales Other_Sales Global_Sales
    ## 15455 Simulation  Destineer     0.01     0.00        0           0         0.01
    ## 15456   Platform      Kemco     0.01     0.00        0           0         0.01
    ## 15457    Shooter Infogrames     0.01     0.00        0           0         0.01
    ## 15458     Racing Activision     0.00     0.00        0           0         0.01
    ## 15459     Puzzle   7G//AMES     0.00     0.01        0           0         0.01
    ## 15460   Platform    Wanadoo     0.01     0.00        0           0         0.01
    ##       Frecuencia_Relativa
    ## 15455        2.067461e-06
    ## 15456        2.067461e-06
    ## 15457        2.067461e-06
    ## 15458        2.067461e-06
    ## 15459        2.067461e-06
    ## 15460        2.067461e-06

``` r
# 1. Calcular la suma total de las ventas globales
total_ventas <- sum(df2$Global_Sales)

# 2. Calcular la frecuencia relativa (o proporción)
#    Dividiendo cada valor por la suma total
df2$Frecuencia_Relativa <- df2$Global_Sales / total_ventas

# O, en una sola línea:
# df1$Frecuencia_Relativa <- df1$Global_Sales / sum(df1$Global_Sales)

# 3. Mostrar las últimas filas del data frame para verificar la nueva columna
tail(df2)
```

    ##        Rank                                       Name Platform Year     Genre
    ## 11148 12189                 The King of Fighters 02/03      PS2 2005  Fighting
    ## 763    1622                      Kirby Tilt 'n' Tumble       GB 2000    Puzzle
    ## 872    1733                            Cool Boarders 4       PS 1998    Sports
    ## 8860   9861 Wallace & Gromit: Curse of the Were-Rabbit      PS2 2005 Adventure
    ## 13982 15084                        X3: Terran War Pack       PC 2012      Misc
    ## 11182 12224                    C: The Contra Adventure       PS 1998   Shooter
    ##                          Publisher NA_Sales EU_Sales JP_Sales Other_Sales
    ## 11148                          SNK     0.03     0.03     0.00        0.01
    ## 763                       Nintendo     0.29     0.17     0.75        0.02
    ## 872                    989 Studios     0.65     0.44     0.00        0.08
    ## 8860  Konami Digital Entertainment     0.06     0.05     0.00        0.02
    ## 13982                  Deep Silver     0.00     0.02     0.00        0.00
    ## 11182 Konami Digital Entertainment     0.04     0.02     0.00        0.00
    ##       Global_Sales Frecuencia_Relativa
    ## 11148         0.07        0.0011123471
    ## 763           1.23        0.0195455268
    ## 872           1.17        0.0185920864
    ## 8860          0.12        0.0019068807
    ## 13982         0.02        0.0003178134
    ## 11182         0.07        0.0011123471

``` r
# 1. Crear la columna de origen para cada data frame
df1_prep <- df1 %>%
  select(Frecuencia_Relativa) %>%
  mutate(Source = "DF1")

df2_prep <- df2 %>%
  select(Frecuencia_Relativa) %>%
  mutate(Source = "DF2")

# 2. Combinar los data frames en uno solo ('long format')
data_combined <- bind_rows(df1_prep, df2_prep)


# Crear el histograma superpuesto
ggplot(data_combined, aes(x = Frecuencia_Relativa, fill = Source)) +
  geom_histogram(
    aes(y = after_stat(density)), # Usa densidad para una comparación justa
    bins = 30,                     # Número de 'bins' (barras)
    alpha = 0.6,                   # Transparencia para ver la superposición
    position = "identity",         # Permite la superposición
    color = "black"                # Contorno de las barras
  ) +
  labs(
    title = "Distribución de la Frecuencia Relativa (DF1 vs DF2)",
    x = "Frecuencia Relativa (Proporción de Ventas)",
    y = "Densidad",
    fill = "Data Frame"
  ) +
  theme_minimal() + # Un tema limpio para la visualización
  scale_fill_manual(values = c("DF1" = "blue", "DF2" = "red")) # Colores personalizados
```

![](01-Exploracion-2_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->
