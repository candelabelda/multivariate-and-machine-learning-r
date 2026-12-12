Análisis Discriminante
================
María Candelaria Belda Rodríguez
2025-05-08

### Ejercicio 1

Los datos del fichero Wisconsin18.RData proceden de un estudio sobre
diagnóstico del cáncer de mama por imagen. Mediante una punción con
aguja fina se extrae una muestra del tejido sospechoso de la paciente.
La muestra se tiñe para resaltar los núcleos de las células y se
determinan los límites exactos de los núcleos.

El fichero contiene un data.frame, llamado Wisconsin cuyas variables
son: • Las 10 variables explicativas medidas en pacientes cuyos tumores
fueron diagnosticados posteriormente. • La variable tipo que contiene el
tipo de tumor (benigno o maligno).

Toda la información de los datos está en enlace.

Se pide realizar un análisis de discriminante y realizar una predicción
para dos valores elegidos por el investigador.

En primer lugar nos descargamos y cargamos los siguientes paquetes para
pasar a realizar el análisis.

``` r
library(tidyverse)
```

    ## Warning: package 'tidyverse' was built under R version 4.5.3

    ## Warning: package 'ggplot2' was built under R version 4.5.3

    ## Warning: package 'readr' was built under R version 4.5.3

    ## Warning: package 'purrr' was built under R version 4.5.3

    ## Warning: package 'dplyr' was built under R version 4.5.3

    ## Warning: package 'forcats' was built under R version 4.5.3

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.3     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(MASS)
```

    ## 
    ## Adjuntando el paquete: 'MASS'
    ## 
    ## The following object is masked from 'package:dplyr':
    ## 
    ##     select

``` r
library(psych)
```

    ## Warning: package 'psych' was built under R version 4.5.3

    ## 
    ## Adjuntando el paquete: 'psych'
    ## 
    ## The following objects are masked from 'package:ggplot2':
    ## 
    ##     %+%, alpha

``` r
library(ggplot2)
```

Seguidamente cargamos los datos:

``` r
load("Wisconsin18.RData")
datos<-Wisconsin
```

Como siempre debemos realizar una pequeña visualización de los datos:

``` r
str(datos)
```

    ## 'data.frame':    569 obs. of  11 variables:
    ##  $ radius       : num  13.5 13.1 9.5 13 8.2 ...
    ##  $ texture      : num  14.4 15.7 12.4 18.4 16.8 ...
    ##  $ perimeter    : num  87.5 85.6 60.3 82.6 51.7 ...
    ##  $ area         : num  566 520 274 524 202 ...
    ##  $ smoothness   : num  0.0978 0.1075 0.1024 0.0898 0.086 ...
    ##  $ compactness  : num  0.0813 0.127 0.0649 0.0377 0.0594 ...
    ##  $ concavity    : num  0.0666 0.0457 0.0296 0.0256 0.0159 ...
    ##  $ concavepoints: num  0.04781 0.0311 0.02076 0.02923 0.00592 ...
    ##  $ symmetry     : num  0.188 0.197 0.181 0.147 0.177 ...
    ##  $ fractal      : num  0.0577 0.0681 0.069 0.0586 0.065 ...
    ##  $ tipo         : Factor w/ 2 levels "benigno","maligno": 1 1 1 1 1 1 1 1 1 1 ...

``` r
summary(datos)
```

    ##      radius          texture        perimeter           area       
    ##  Min.   : 6.981   Min.   : 9.71   Min.   : 43.79   Min.   : 143.5  
    ##  1st Qu.:11.700   1st Qu.:16.17   1st Qu.: 75.17   1st Qu.: 420.3  
    ##  Median :13.370   Median :18.84   Median : 86.24   Median : 551.1  
    ##  Mean   :14.127   Mean   :19.29   Mean   : 91.97   Mean   : 654.9  
    ##  3rd Qu.:15.780   3rd Qu.:21.80   3rd Qu.:104.10   3rd Qu.: 782.7  
    ##  Max.   :28.110   Max.   :39.28   Max.   :188.50   Max.   :2501.0  
    ##    smoothness       compactness        concavity       concavepoints    
    ##  Min.   :0.05263   Min.   :0.01938   Min.   :0.00000   Min.   :0.00000  
    ##  1st Qu.:0.08637   1st Qu.:0.06492   1st Qu.:0.02956   1st Qu.:0.02031  
    ##  Median :0.09587   Median :0.09263   Median :0.06154   Median :0.03350  
    ##  Mean   :0.09636   Mean   :0.10434   Mean   :0.08880   Mean   :0.04892  
    ##  3rd Qu.:0.10530   3rd Qu.:0.13040   3rd Qu.:0.13070   3rd Qu.:0.07400  
    ##  Max.   :0.16340   Max.   :0.34540   Max.   :0.42680   Max.   :0.20120  
    ##     symmetry         fractal             tipo    
    ##  Min.   :0.1060   Min.   :0.04996   benigno:357  
    ##  1st Qu.:0.1619   1st Qu.:0.05770   maligno:212  
    ##  Median :0.1792   Median :0.06154                
    ##  Mean   :0.1812   Mean   :0.06280                
    ##  3rd Qu.:0.1957   3rd Qu.:0.06612                
    ##  Max.   :0.3040   Max.   :0.09744

Podemos observar como tenemos 10 variables numéricas y la última
variable de factor con 2 niveles: benigno y maligno.

``` r
library(car)
```

    ## Cargando paquete requerido: carData

    ## 
    ## Adjuntando el paquete: 'car'

    ## The following object is masked from 'package:psych':
    ## 
    ##     logit

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     recode

    ## The following object is masked from 'package:purrr':
    ## 
    ##     some

``` r
library(carData)
scatterplotMatrix(datos[1:10])
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
pairs.panels(datos[1:10], gap=0, bg=c("red", "blue")[datos$tipo], pch=21)
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

Podemos ver como claramente hay diferentes agrupaciones de las variables
dependiendo del tipo. Por lo tanto vamos a buscar las funciones que
puedan clasificar a cada individuo en diferentes grupos.

Si analizamos si siguen una distribución normal, tendremos:

``` r
library(pastecs)
```

    ## Warning: package 'pastecs' was built under R version 4.5.3

    ## 
    ## Adjuntando el paquete: 'pastecs'

    ## The following objects are masked from 'package:dplyr':
    ## 
    ##     first, last

    ## The following object is masked from 'package:tidyr':
    ## 
    ##     extract

``` r
stat.desc(datos[, -11], basic=FALSE, norm=TRUE)
```

    ##                    radius      texture    perimeter         area   smoothness
    ## median       1.337000e+01 1.884000e+01 8.624000e+01 5.511000e+02 9.587000e-02
    ## mean         1.412729e+01 1.928965e+01 9.196903e+01 6.548891e+02 9.636028e-02
    ## SE.mean      1.477358e-01 1.803088e-01 1.018666e+00 1.475301e+01 5.895989e-04
    ## CI.mean.0.95 2.901752e-01 3.541534e-01 2.000813e+00 2.897711e+01 1.158060e-03
    ## var          1.241892e+01 1.849891e+01 5.904405e+02 1.238436e+05 1.977997e-04
    ## std.dev      3.524049e+00 4.301036e+00 2.429898e+01 3.519141e+02 1.406413e-02
    ## coef.var     2.494497e-01 2.229712e-01 2.642083e-01 5.373645e-01 1.459536e-01
    ## skewness     9.374168e-01 6.470241e-01 9.854334e-01 1.637065e+00 4.539207e-01
    ## skew.2SE     4.576398e+00 3.158723e+00 4.810812e+00 7.992029e+00 2.216006e+00
    ## kurtosis     8.141418e-01 7.280071e-01 9.392821e-01 3.586549e+00 8.244671e-01
    ## kurt.2SE     1.990736e+00 1.780120e+00 2.296729e+00 8.769814e+00 2.015983e+00
    ## normtest.W   9.410691e-01 9.767206e-01 9.361825e-01 8.584013e-01 9.874875e-01
    ## normtest.p   3.105644e-14 7.283581e-08 7.011402e-15 3.196264e-22 8.600833e-05
    ##               compactness    concavity concavepoints     symmetry      fractal
    ## median       9.263000e-02 6.154000e-02  3.350000e-02 1.792000e-01 6.154000e-02
    ## mean         1.043410e-01 8.879932e-02  4.891915e-02 1.811619e-01 6.279761e-02
    ## SE.mean      2.214026e-03 3.342028e-03  1.626700e-03 1.149266e-03 2.959858e-04
    ## CI.mean.0.95 4.348678e-03 6.564242e-03  3.195081e-03 2.257331e-03 5.813603e-04
    ## var          2.789187e-03 6.355248e-03  1.505661e-03 7.515428e-04 4.984872e-05
    ## std.dev      5.281276e-02 7.971981e-02  3.880284e-02 2.741428e-02 7.060363e-03
    ## coef.var     5.061555e-01 8.977525e-01  7.932036e-01 1.513248e-01 1.124304e-01
    ## skewness     1.183856e+00 1.393801e+00  1.165012e+00 7.217877e-01 1.297619e+00
    ## skew.2SE     5.779493e+00 6.804430e+00  5.687502e+00 3.523713e+00 6.334878e+00
    ## kurtosis     1.608897e+00 1.953136e+00  1.032469e+00 1.251135e+00 2.948055e+00
    ## kurt.2SE     3.934067e+00 4.775799e+00  2.524588e+00 3.059270e+00 7.208570e+00
    ## normtest.W   9.169777e-01 8.668309e-01  8.916503e-01 9.725887e-01 9.232839e-01
    ## normtest.p   3.967204e-17 1.338571e-21  1.404556e-19 7.884773e-09 1.956575e-16

Este ejemplo no se cumple la normalidad al igual que el ejemplo iris
Fisher.

A pesar de ello, al igual que hizo Fisher seguiremos con el ejercicio.

Para el Análisis Discriminante eso se usa la función lda:

``` r
discriminante<-lda(tipo~., data=datos)
```

En primer lugar vemos como las probabilidades de pertenencia a cada
grupo son a benigno 62.74% mientras que a maligno 37.25%.

En segundo lugar vemos las medias por grupos. Podemos ver como
aparentemente son muy diferentes por grupos, por ejemplo el area para
benigno es 462.79 mientras que para maligno es 978.376.

Se puede contrastar que las medias son diferentes con un MANOVA.

``` r
anova<-manova(cbind(datos$radius, datos$texture, datos$perimeter, datos$area, datos$smoothness, datos$compactness, datos$concavity, datos$concavepoints, datos$symmetry) ~ datos$tipo, datos=datos)
```

    ## Warning: In lm.fit(x, y, offset = offset, singular.ok = singular.ok, ...) :
    ##  extra argument 'datos' will be disregarded

``` r
summary(anova)
```

    ##             Df  Pillai approx F num Df den Df    Pr(>F)    
    ## datos$tipo   1 0.68276   133.68      9    559 < 2.2e-16 ***
    ## Residuals  567                                             
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

Finalmente tenemos los coeficientes de las funciones discriminantes,
como tenemos 2 grupos habrá 1 funcion discriminante.

LD1=
$2.1738 \times radius + 0.0974 \times texture - 0.2438 \times perimeter -0.004\times area+8.6102\times smoothness + 0.4314\times compactness +3.5923 \times concavity + 28.5297 \times concavepoints+4.4890\times symmetry-0.5292\times fractal$

Finalmente tenemos lo que se explica (clasifica, discrimina) la función
discriminante que como solo hay una, en este caso será el 100%.

Dentro de las opciones gráficas tenemos:

``` r
plot(discriminante, col=as.integer(datos$tipo))
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

``` r
plot(discriminante, dimen=1, type="b")
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

Vemos como en esta función habrá dos grupos claro, valores negativos
(entre -4 u 0) para benigno, y entre (0 y 4) para maligno.

``` r
discriminante.predicciones <- predict(discriminante) 
ldahist(data = discriminante.predicciones$x[,1], g=datos$tipo)
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->
Si hubieran más de una función discriminante podríamos usar la orden
pairs:

La siguiente orden muestra una matriz de gráficos para cada combinación
de dos variables.Las regiones coloreadas delimitan cada área de
clasificación.Cualquier observación que se encuentre dentro de una
región pertenece a una especie.También nos proporciona la tasa de error
aparente.

``` r
library(klaR)
```

    ## Warning: package 'klaR' was built under R version 4.5.3

``` r
partimat(tipo ~ radius +texture +perimeter +area+smoothness, data=datos, method="lda")
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

La matriz de confusión es la tabla de aciertos de donde se genera la
tasa de error aparente. Esta tabla es:

``` r
table(predict(discriminante)$class, datos$tipo)
```

    ##          
    ##           benigno maligno
    ##   benigno     351      29
    ##   maligno       6     183

En esta tabla vemos que nuestra función discriminante falla solo en 35
individuos, es decir hay 35 individuos que no los clasifica bien.

``` r
(1-sum(predict(discriminante)$class== datos$tipo)/ discriminante$N)*100
```

    ## [1] 6.151142

Esto significa que nos hemos equivocado en un 6.15% de las
observaciones. También se puede hacer como

``` r
tabla<-table(predict(discriminante)$class, datos$tipo)
sum(diag(tabla))/sum(tabla)
```

    ## [1] 0.9384886

Siendo el porcentaje de aciertos del 93.84%.

Si quisiéramos predecir el valor de un nuevo individuo tendríamos que
realizar:

``` r
nuevas.obs<-data.frame(rbind(c(13,14,88,535,0.12,0.033,0.021,0.01,0.13,0.04), c(15,10,79,426,0.7,0.15,0.12,0.07,0.16,0.02)))
names(nuevas.obs)<-names(datos[1:10])
predict(discriminante, nuevas.obs)$class
```

    ## [1] benigno maligno
    ## Levels: benigno maligno

``` r
predict(discriminante, nuevas.obs)$posterior
```

    ##        benigno     maligno
    ## 1 9.999708e-01 2.92046e-05
    ## 2 1.937842e-14 1.00000e+00

Siendo el primer valor predicho de tipo benigno con probabilidad 0.99 y
la segunda maligna con probabilidad 1.

Análisis cuadrático

Para poder hacer el análisis discriminante lineal se debe cumplir que
las matrices de varianzas por grupos sean iguales, Al igual que para la
hipótesis de normalidad Fisher incumplió las propias hipótesis que
planteaba. Si hacemos el test de igualdad de matrices de varianzas vemos
que se rechaza la hipótesis nula de igualdad de matrices de varianzas
covarianzas.

``` r
library("biotools")
```

    ## Warning: package 'biotools' was built under R version 4.5.3

    ## ---
    ## biotools version 4.3

``` r
boxM(datos[,-11], datos$tipo)
```

    ## 
    ##  Box's M-test for Homogeneity of Covariance Matrices
    ## 
    ## data:  datos[, -11]
    ## Chi-Sq (approx.) = 1738.8, df = 55, p-value < 2.2e-16

De todas formas seguiremos haciendo el método. El análisis, por lo
demás, es igual pero usando la función qda.

``` r
cuadratico <- qda(tipo ~ radius +texture +perimeter +area+smoothness+compactness+concavity+concavepoints+symmetry+fractal, datos) 
cuadratico
```

    ## Call:
    ## qda(tipo ~ radius + texture + perimeter + area + smoothness + 
    ##     compactness + concavity + concavepoints + symmetry + fractal, 
    ##     data = datos)
    ## 
    ## Prior probabilities of groups:
    ##   benigno   maligno 
    ## 0.6274165 0.3725835 
    ## 
    ## Group means:
    ##           radius  texture perimeter     area smoothness compactness  concavity
    ## benigno 12.14652 17.91476  78.07541 462.7902 0.09247765  0.08008462 0.04605762
    ## maligno 17.46283 21.60491 115.36538 978.3764 0.10289849  0.14518778 0.16077472
    ##         concavepoints symmetry    fractal
    ## benigno    0.02571741 0.174186 0.06286739
    ## maligno    0.08799000 0.192909 0.06268009

Si vemos los gráficos parciales vemos la gran diferencia entre un método
y otro ya que podemos ver como las regiones no son lineales:

``` r
partimat(tipo ~radius +texture +perimeter +area+smoothness, data=datos, method="qda")
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-21-1.png)<!-- -->

### Ejercicio 2

El fichero de datos (discriminante.txt) contiene para 37 individuos los
datos correspondientes a 13 variables denominadas X1, X2, . . . , X13 y
una última variable que clasifica a las observaciones en tres grupos.
Realizar un análisis discriminante completo.

En primer lugar :

``` r
datos<-read.table("discriminante.txt", head=T)
```

Como siempre debemos realizar una pequeña visualización de los datos:

``` r
str(datos)
```

    ## 'data.frame':    37 obs. of  14 variables:
    ##  $ X1           : num  5.7 5.5 6.6 5.7 5.6 6 5.3 5.4 5.4 5.6 ...
    ##  $ X2           : num  4.67 4.67 2.7 3.49 3.49 3.49 4.84 4.84 4.84 4.48 ...
    ##  $ X3           : num  17.6 13.4 20.3 22.3 20.5 18.5 12.1 12 10.1 14.7 ...
    ##  $ X4           : num  1.5 1.65 0.9 1.75 1.4 1.2 1.9 1.65 2.3 2.35 ...
    ##  $ X5           : num  0.104 0.245 0.097 0.174 0.21 0.275 0.17 0.164 0.275 0.21 ...
    ##  $ X6           : num  1.5 1.32 0.89 1.5 1.19 1.03 1.87 1.68 2.08 2.55 ...
    ##  $ X7           : num  1.88 2.24 1.28 2.24 2 1.84 2.4 3 2.68 3 ...
    ##  $ X8           : num  5.15 5.75 4.35 7.55 8.5 ...
    ##  $ X9           : num  8.4 4.5 1.2 2.75 3.3 2 2.6 2.72 2.4 7 ...
    ##  $ X10          : num  7.5 7.1 2.3 4 2 2 16.8 14.5 0.9 2 ...
    ##  $ X11          : num  0.14 0.11 0.1 0.12 0.12 0.12 0.14 0.14 0.2 0.21 ...
    ##  $ X12          : int  205 160 480 230 235 215 215 190 190 175 ...
    ##  $ X13          : int  24 32 17 30 30 27 25 30 28 24 ...
    ##  $ discriminante: int  1 1 1 1 1 1 1 1 1 1 ...

``` r
summary(datos)
```

    ##        X1              X2              X3              X4       
    ##  Min.   :5.200   Min.   :1.260   Min.   :10.10   Min.   :0.550  
    ##  1st Qu.:5.400   1st Qu.:2.570   1st Qu.:14.10   1st Qu.:1.200  
    ##  Median :5.500   Median :3.240   Median :16.90   Median :1.650  
    ##  Mean   :5.535   Mean   :3.198   Mean   :16.76   Mean   :1.731  
    ##  3rd Qu.:5.600   3rd Qu.:4.460   3rd Qu.:19.20   3rd Qu.:2.200  
    ##  Max.   :6.600   Max.   :4.840   Max.   :23.70   Max.   :3.650  
    ##        X5               X6              X7              X8       
    ##  Min.   :0.0300   Min.   :0.800   Min.   :0.640   Min.   : 1.55  
    ##  1st Qu.:0.0940   1st Qu.:1.190   1st Qu.:1.600   1st Qu.: 4.25  
    ##  Median :0.1550   Median :1.580   Median :2.040   Median : 5.30  
    ##  Mean   :0.1555   Mean   :1.637   Mean   :2.166   Mean   : 5.52  
    ##  3rd Qu.:0.2100   3rd Qu.:1.850   3rd Qu.:2.680   3rd Qu.: 6.55  
    ##  Max.   :0.4220   Max.   :3.180   Max.   :3.840   Max.   :10.25  
    ##        X9             X10              X11              X12       
    ##  Min.   :0.720   Min.   : 0.200   Min.   :0.0700   Min.   :145.0  
    ##  1st Qu.:2.300   1st Qu.: 3.300   1st Qu.:0.1200   1st Qu.:195.0  
    ##  Median :2.600   Median : 6.300   Median :0.1400   Median :235.0  
    ##  Mean   :3.108   Mean   : 6.989   Mean   :0.1514   Mean   :277.3  
    ##  3rd Qu.:3.500   3rd Qu.:10.200   3rd Qu.:0.1800   3rd Qu.:350.0  
    ##  Max.   :8.400   Max.   :18.300   Max.   :0.3000   Max.   :490.0  
    ##       X13        discriminante  
    ##  Min.   :10.00   Min.   :1.000  
    ##  1st Qu.:21.00   1st Qu.:1.000  
    ##  Median :26.00   Median :2.000  
    ##  Mean   :25.46   Mean   :1.973  
    ##  3rd Qu.:31.00   3rd Qu.:3.000  
    ##  Max.   :35.00   Max.   :3.000

``` r
datos$discriminante<-as.factor(datos$discriminante)
str(datos)
```

    ## 'data.frame':    37 obs. of  14 variables:
    ##  $ X1           : num  5.7 5.5 6.6 5.7 5.6 6 5.3 5.4 5.4 5.6 ...
    ##  $ X2           : num  4.67 4.67 2.7 3.49 3.49 3.49 4.84 4.84 4.84 4.48 ...
    ##  $ X3           : num  17.6 13.4 20.3 22.3 20.5 18.5 12.1 12 10.1 14.7 ...
    ##  $ X4           : num  1.5 1.65 0.9 1.75 1.4 1.2 1.9 1.65 2.3 2.35 ...
    ##  $ X5           : num  0.104 0.245 0.097 0.174 0.21 0.275 0.17 0.164 0.275 0.21 ...
    ##  $ X6           : num  1.5 1.32 0.89 1.5 1.19 1.03 1.87 1.68 2.08 2.55 ...
    ##  $ X7           : num  1.88 2.24 1.28 2.24 2 1.84 2.4 3 2.68 3 ...
    ##  $ X8           : num  5.15 5.75 4.35 7.55 8.5 ...
    ##  $ X9           : num  8.4 4.5 1.2 2.75 3.3 2 2.6 2.72 2.4 7 ...
    ##  $ X10          : num  7.5 7.1 2.3 4 2 2 16.8 14.5 0.9 2 ...
    ##  $ X11          : num  0.14 0.11 0.1 0.12 0.12 0.12 0.14 0.14 0.2 0.21 ...
    ##  $ X12          : int  205 160 480 230 235 215 215 190 190 175 ...
    ##  $ X13          : int  24 32 17 30 30 27 25 30 28 24 ...
    ##  $ discriminante: Factor w/ 3 levels "1","2","3": 1 1 1 1 1 1 1 1 1 1 ...

Podemos observar como tenemos 13 variables numéricas y la última
variable de factor con 3 niveles: 1,2 y 3.

``` r
library(car)
library(carData)
scatterplotMatrix(datos[1:13])
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-24-1.png)<!-- -->

``` r
pairs.panels(datos[1:13], gap=0, bg=c("red", "blue", "green")[datos$discriminante], pch=21)
```

![](Análisis-Discriminante_files/figure-gfm/unnamed-chunk-25-1.png)<!-- -->

Podemos ver como claramente hay diferentes agrupaciones de las variables
dependiendo del tipo. Por lo tanto vamos a buscar las funciones que
puedan clasificar a cada individuo en diferentes grupos.

Si analizamos si siguen una distribución normal, tendremos:

``` r
library(pastecs)
stat.desc(datos[, -14], basic=FALSE, norm=TRUE)
```

    ##                        X1           X2         X3         X4          X5
    ## median       5.5000000000  3.240000000 16.9000000 1.65000000 0.155000000
    ## mean         5.5351351351  3.197567568 16.7567568 1.73108108 0.155459459
    ## SE.mean      0.0452248663  0.175126898  0.6090723 0.12475729 0.013805687
    ## CI.mean.0.95 0.0917202800  0.355173810  1.2352559 0.25301952 0.027999231
    ## var          0.0756756757  1.134768919 13.7258559 0.57588213 0.007052089
    ## std.dev      0.2750921222  1.065255330  3.7048422 0.75886898 0.083976715
    ## coef.var     0.0496992604  0.333145526  0.2210954 0.43837865 0.540184012
    ## skewness     1.6283333162 -0.001927448  0.1270512 0.79059370 0.712279150
    ## skew.2SE     2.1005904739 -0.002486456  0.1638992 1.01988553 0.918857818
    ## kurtosis     3.9450218020 -0.989849964 -1.0978458 0.15494912 0.752153292
    ## kurt.2SE     2.5997916820 -0.652316725 -0.7234866 0.10211235 0.495673274
    ## normtest.W   0.8491082899  0.926062062  0.9691846 0.93463561 0.948805204
    ## normtest.p   0.0001500388  0.016955308  0.3866809 0.03123212 0.088313974
    ##                      X6         X7         X8           X9         X10
    ## median       1.58000000  2.0400000  5.3000000 2.600000e+00  6.30000000
    ## mean         1.63729730  2.1659459  5.5202703 3.107838e+00  6.98918919
    ## SE.mean      0.09440158  0.1219188  0.3368422 2.693979e-01  0.81643023
    ## CI.mean.0.95 0.19145529  0.2472627  0.6831477 5.463643e-01  1.65579724
    ## var          0.32973138  0.5499748  4.1981194 2.685284e+00 24.66265766
    ## std.dev      0.57422241  0.7416028  2.0489313 1.638684e+00  4.96615119
    ## coef.var     0.35071359  0.3423921  0.3711650 5.272745e-01  0.71054754
    ## skewness     0.83447465  0.1181920  0.4251627 1.805256e+00  0.52476361
    ## skew.2SE     1.07649305  0.1524707  0.5484704 2.328825e+00  0.67695811
    ## kurtosis     0.05521045 -0.7678809 -0.3017031 3.210819e+00 -0.81978433
    ## kurt.2SE     0.03638400 -0.5060378 -0.1988240 2.115948e+00 -0.54024251
    ## normtest.W   0.92980096  0.9810000  0.9754922 7.898946e-01  0.94227453
    ## normtest.p   0.02208651  0.7657384  0.5760174 8.213877e-06  0.05450259
    ##                      X11           X12        X13
    ## median       0.140000000  2.350000e+02 26.0000000
    ## mean         0.151351351  2.772973e+02 25.4594595
    ## SE.mean      0.007712575  1.769846e+01  1.0182970
    ## CI.mean.0.95 0.015641826  3.589414e+01  2.0652021
    ## var          0.002200901  1.158971e+04 38.3663664
    ## std.dev      0.046913760  1.076555e+02  6.1940590
    ## coef.var     0.309965916  3.882315e-01  0.2432911
    ## skewness     0.883087030  7.339398e-01 -0.5111437
    ## skew.2SE     1.139204231  9.468006e-01 -0.6593881
    ## kurtosis     0.677050079 -8.912476e-01 -0.6573925
    ## kurt.2SE     0.446179832 -5.873372e-01 -0.4332254
    ## normtest.W   0.919030282  8.758501e-01  0.9550559
    ## normtest.p   0.010404870  6.714539e-04  0.1404126

Este ejemplo no se cumple la normalidad al igual que el ejemplo iris
Fisher.

A pesar de ello, al igual que hizo Fisher seguiremos con el ejercicio.

Para el Análisis Discriminante eso se usa la función lda:

``` r
discriminante<-lda(discriminante~., data=datos)
discriminante
```

    ## Call:
    ## lda(discriminante ~ ., data = datos)
    ## 
    ## Prior probabilities of groups:
    ##         1         2         3 
    ## 0.3243243 0.3783784 0.2972973 
    ## 
    ## Group means:
    ##         X1       X2       X3       X4        X5       X6       X7       X8
    ## 1 5.666667 4.205833 15.89167 1.787500 0.1764167 1.609167 2.353333 6.012500
    ## 2 5.450000 3.097143 17.82143 1.564286 0.1464286 1.620000 1.977143 5.214286
    ## 3 5.500000 2.225455 16.34545 1.881818 0.1440909 1.690000 2.201818 5.372727
    ##         X9      X10       X11      X12      X13
    ## 1 4.072500 5.275000 0.1416667 216.2500 26.66667
    ## 2 2.685714 7.450000 0.1585714 285.7143 23.42857
    ## 3 2.592727 8.272727 0.1527273 333.1818 26.72727
    ## 
    ## Coefficients of linear discriminants:
    ##              LD1          LD2
    ## X1  -0.474811756  2.788426841
    ## X2  -2.316345656 -0.289436394
    ## X3  -0.056629198 -0.202313574
    ## X4   0.938461401 -0.894462897
    ## X5   3.862044444 -2.056654723
    ## X6  -1.396147710 -0.930173050
    ## X7  -0.086911721  0.853978894
    ## X8  -0.441686092 -0.433212438
    ## X9  -0.089471937  0.266628131
    ## X10  0.159598198 -0.049454743
    ## X11  3.317398333 -0.462524014
    ## X12 -0.001072541  0.004004432
    ## X13  0.152668823  0.293623859
    ## 
    ## Proportion of trace:
    ##    LD1    LD2 
    ## 0.8846 0.1154

En primer lugar vemos como las probabilidades de pertenencia a cada
grupo son al grupo 1 32.43% al grupo 2 37.83 mientras que al grupo 3
29.72%.

En segundo lugar vemos las medias por grupos. Podemos ver como
aparentemente son muy diferentes por grupos, por ejemplo la variable 12
para el grupo 1 es 216.25 mientras que para el grupo 3 es 333.18.

Se puede contrastar que las medias son diferentes con un MANOVA.

``` r
anova<-manova(cbind(datos$X1, datos$X2, datos$X3, datos$X4, datos$X5, datos$X6, datos$X7, datos$X8, datos$X9, datos$X10, datos$X11, datos$X12,datos$X13) ~ datos$discriminante, datos=datos)
```

    ## Warning: In lm.fit(x, y, offset = offset, singular.ok = singular.ok, ...) :
    ##  extra argument 'datos' will be disregarded

``` r
summary(anova)
```

    ##                     Df Pillai approx F num Df den Df   Pr(>F)   
    ## datos$discriminante  2 1.2107   2.7139     26     46 0.001511 **
    ## Residuals           34                                          
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

Finalmente tenemos los coeficientes de las funciones discriminantes,
como tenemos 3 grupos habrá 2 funciones discriminante.

$$\text{LD1} = -0.4748 \cdot X_1 - 2.3163 \cdot X_2 - 0.0566 \cdot X_3 + 0.9386 \cdot X_4 + 3.8620 \cdot X_5 - 1.3961 \cdot X_6 - 0.0869 \cdot X_7 - 0.4417 \cdot X_8 - 0.0895 \cdot X_9 + 0.1596 \cdot X_{10} + 3.3174 \cdot X_{11} - 0.0011 \cdot X_{12} + 0.1527 \cdot X_{13}$$

$$\text{LD2} = 2.7884 \cdot X_1 - 0.2894 \cdot X_2 - 0.2021 \cdot X_3 - 0.8945 \cdot X_4 - 2.0567 \cdot X_5 - 0.9302 \cdot X_6 + 0.8539 \cdot X_7 - 0.4332 \cdot X_8 + 0.2666 \cdot X_9 - 0.0495 \cdot X_{10} - 0.4625 \cdot X_{11} + 0.0040 \cdot X_{12} + 0.2936 \cdot X_{13}$$

Finalmente tenemos lo que se explica (clasifica, discrimina) la función
discriminante que la función 1 es 88.46% y la funcion 2 es 11.54%. Por
lo que vemos que la primera funcion es mucho mas importante.
