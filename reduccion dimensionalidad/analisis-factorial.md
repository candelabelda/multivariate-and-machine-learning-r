Analisis Factorial
================
María Candelaria Belda Rodríguez y Aridian Cabrera Santana
2025-03-25

PRIMER EJERCICIO

El fichero iq.xls contiene los datos para 152 participantes de una 4
test habilidad verbal y otros 4 de capacidad no verbal. Se pide realizar
un Análisis Factorial sobre esas variables.

``` r
library(readxl)
```

    ## Warning: package 'readxl' was built under R version 4.5.3

``` r
datos<-read_excel("ej1.xls")
head(datos)
```

    ## # A tibble: 6 × 8
    ##   vocab1 designs1 similar1 matrix1 veranal2 vocab2 matrix2 designs2
    ##    <dbl>    <dbl>    <dbl>   <dbl>    <dbl>  <dbl>   <dbl>    <dbl>
    ## 1    113      124      118     122      116    115     127      105
    ## 2    100       95      115      97      121    102     106      112
    ## 3    124      115      122     116      117    109     119      118
    ## 4    125      110      124     130      114    115     126      127
    ## 5    103       89      109      91      106    102     101       97
    ## 6     88      113       89     110       96     88     109      111

``` r
summary(datos)
```

    ##      vocab1         designs1         similar1        matrix1      
    ##  Min.   : 55.0   Min.   : 58.00   Min.   : 55.0   Min.   : 55.00  
    ##  1st Qu.: 88.0   1st Qu.: 89.00   1st Qu.: 94.0   1st Qu.: 89.00  
    ##  Median : 98.0   Median : 97.00   Median :104.0   Median :102.00  
    ##  Mean   : 97.5   Mean   : 97.65   Mean   :103.6   Mean   : 99.53  
    ##  3rd Qu.:109.0   3rd Qu.:107.50   3rd Qu.:115.2   3rd Qu.:112.00  
    ##  Max.   :137.0   Max.   :130.00   Max.   :145.0   Max.   :134.00  
    ##     veranal2         vocab2         matrix2          designs2     
    ##  Min.   : 57.0   Min.   : 37.0   Min.   : 49.00   Min.   : 45.00  
    ##  1st Qu.: 94.0   1st Qu.: 92.0   1st Qu.: 91.75   1st Qu.: 93.75  
    ##  Median :104.0   Median :102.0   Median :103.00   Median :102.00  
    ##  Mean   :101.5   Mean   :100.6   Mean   :101.45   Mean   :100.64  
    ##  3rd Qu.:111.0   3rd Qu.:111.0   3rd Qu.:112.00   3rd Qu.:110.00  
    ##  Max.   :134.0   Max.   :144.0   Max.   :137.00   Max.   :137.00

Antes de todo, contrastáremos la correlación, normalidad y linealidad.
En primer lugar contrastaremos la normalidad tanto de forma univariante
como multivariante.

``` r
library(mvnormtest)
library(nortest)
library(MVN)
```

    ## Warning: package 'MVN' was built under R version 4.5.3

    ## Registered S3 method overwritten by 'lme4':
    ##   method           from
    ##   na.action.merMod car

``` r
lapply(datos,lillie.test)
```

    ## $vocab1
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.074803, p-value = 0.03697
    ## 
    ## 
    ## $designs1
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.061648, p-value = 0.1693
    ## 
    ## 
    ## $similar1
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.055383, p-value = 0.3048
    ## 
    ## 
    ## $matrix1
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.082694, p-value = 0.01286
    ## 
    ## 
    ## $veranal2
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.10474, p-value = 0.0003286
    ## 
    ## 
    ## $vocab2
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.081058, p-value = 0.01619
    ## 
    ## 
    ## $matrix2
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.065487, p-value = 0.1143
    ## 
    ## 
    ## $designs2
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.066585, p-value = 0.09617

Las variables que tienen un pvalor mayor que 0.05 y que por tanto pueden
ser normales son designs1, similar1, matrix2 y designs2.

``` r
mvn(datos,univariate_test = "Lillie")
```

    ## $multivariate_normality
    ##            Test Statistic p.value     Method      MVN
    ## 1 Henze-Zirkler     0.982   0.171 asymptotic ✓ Normal
    ## 
    ## $univariate_normality
    ##              Test Variable Statistic p.value    Normality
    ## 1 Lilliefors (KS)   vocab1     0.075   0.037 ✗ Not normal
    ## 2 Lilliefors (KS) designs1     0.062   0.169     ✓ Normal
    ## 3 Lilliefors (KS) similar1     0.055   0.305     ✓ Normal
    ## 4 Lilliefors (KS)  matrix1     0.083   0.013 ✗ Not normal
    ## 5 Lilliefors (KS) veranal2     0.105  <0.001 ✗ Not normal
    ## 6 Lilliefors (KS)   vocab2     0.081   0.016 ✗ Not normal
    ## 7 Lilliefors (KS)  matrix2     0.065   0.114     ✓ Normal
    ## 8 Lilliefors (KS) designs2     0.067   0.096     ✓ Normal
    ## 
    ## $descriptives
    ##   Variable   n    Mean Std.Dev Median Min Max  25th   75th   Skew Kurtosis
    ## 1   vocab1 152  97.500  17.342     98  55 137 88.00 109.00 -0.315    2.994
    ## 2 designs1 152  97.651  14.473     97  58 130 89.00 107.50 -0.213    2.981
    ## 3 similar1 152 103.592  17.256    104  55 145 94.00 115.25 -0.453    3.308
    ## 4  matrix1 152  99.533  16.606    102  55 134 89.00 112.00 -0.524    3.114
    ## 5 veranal2 152 101.507  14.769    104  57 134 94.00 111.00 -0.623    3.388
    ## 6   vocab2 152 100.632  16.416    102  37 144 92.00 111.00 -0.812    4.788
    ## 7  matrix2 152 101.447  16.172    103  49 137 91.75 112.00 -0.574    3.832
    ## 8 designs2 152 100.645  13.922    102  45 137 93.75 110.00 -0.454    4.358
    ## 
    ## $data
    ## # A tibble: 152 × 8
    ##    vocab1 designs1 similar1 matrix1 veranal2 vocab2 matrix2 designs2
    ##     <dbl>    <dbl>    <dbl>   <dbl>    <dbl>  <dbl>   <dbl>    <dbl>
    ##  1    113      124      118     122      116    115     127      105
    ##  2    100       95      115      97      121    102     106      112
    ##  3    124      115      122     116      117    109     119      118
    ##  4    125      110      124     130      114    115     126      127
    ##  5    103       89      109      91      106    102     101       97
    ##  6     88      113       89     110       96     88     109      111
    ##  7    100      101      101      95      104    106      99       99
    ##  8    121      119      127     113      119    122     109      115
    ##  9    101       85       95      89      104    100      90       83
    ## 10    125      122      122     127      122    124     132      111
    ## # ℹ 142 more rows
    ## 
    ## $subset
    ## NULL
    ## 
    ## $outlierMethod
    ## [1] "none"
    ## 
    ## attr(,"class")
    ## [1] "mvn"

El resultado de aplicar este test es el mismo que anteriormente. La
mitad de las varibales no siguen una distribución normal.

Ahora vamos a analzar la correlación entre variables.

``` r
R2<-cor(datos,method="pearson")
R2
```

    ##             vocab1  designs1  similar1   matrix1  veranal2    vocab2   matrix2
    ## vocab1   1.0000000 0.5761746 0.7885174 0.6178617 0.6891966 0.8241553 0.5637402
    ## designs1 0.5761746 1.0000000 0.5697090 0.6499500 0.5086292 0.5389671 0.5862438
    ## similar1 0.7885174 0.5697090 1.0000000 0.5984887 0.7015425 0.7352893 0.5817558
    ## matrix1  0.6178617 0.6499500 0.5984887 1.0000000 0.5328058 0.5659428 0.7146091
    ## veranal2 0.6891966 0.5086292 0.7015425 0.5328058 1.0000000 0.7059415 0.6480372
    ## vocab2   0.8241553 0.5389671 0.7352893 0.5659428 0.7059415 1.0000000 0.5773067
    ## matrix2  0.5637402 0.5862438 0.5817558 0.7146091 0.6480372 0.5773067 1.0000000
    ## designs2 0.5073953 0.6615614 0.5504737 0.6189612 0.5137270 0.5302894 0.6244216
    ##           designs2
    ## vocab1   0.5073953
    ## designs1 0.6615614
    ## similar1 0.5504737
    ## matrix1  0.6189612
    ## veranal2 0.5137270
    ## vocab2   0.5302894
    ## matrix2  0.6244216
    ## designs2 1.0000000

Apreciamos que vocab1 y vocab2 tienen una correlación muy fuerte, lo
cuál es lógico porque ambas miden vocabulario. En general, las variables
vocab1, vocab2, similar1 y veranal2 tienen una alta correlación.

Veamos mediante métodos gráficos.

``` r
library(corrplot)
```

    ## corrplot 0.95 loaded

``` r
corrplot(R2,sig.level=0.05,typ="lower")
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
library(ggcorrplot)
```

    ## Warning: package 'ggcorrplot' was built under R version 4.5.3

    ## Cargando paquete requerido: ggplot2

    ## Warning: package 'ggplot2' was built under R version 4.5.3

``` r
ggcorrplot(R2,type="lower",hc.order = T)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-5-2.png)<!-- -->
Visto queda que las correlaciones son bastantes altas.

Ahora calculamos el determinante de la matriz de correlaciones:

``` r
det(R2)
```

    ## [1] 0.002444148

Es un valor bajo, pero mayor que cero, lo que indica que hay correlación
entre las variables, lo cual es bueno para hacer análisis factorial y
que la matriz no es singular, por lo que podemos continuar.

Realizaremos el test de esfericidad de Bartlett

``` r
library(psych)
```

    ## Warning: package 'psych' was built under R version 4.5.3

    ## 
    ## Adjuntando el paquete: 'psych'

    ## The following objects are masked from 'package:ggplot2':
    ## 
    ##     %+%, alpha

    ## The following object is masked from 'package:MVN':
    ## 
    ##     mardia

``` r
cortest.bartlett(R2,n=nrow(datos))
```

    ## $chisq
    ## [1] 887.0736
    ## 
    ## $p.value
    ## [1] 1.007166e-168
    ## 
    ## $df
    ## [1] 28

Como el pvalor es menor que 0.05, se rechaza Ho. Esto indica que sí
existe correlación suficiente entre las variables como para justificar
un Análisis Factorial.

Antes de comenzar con la extracción de factores se debe calcular el
estadístico de Kayser-Meyer-Olkin.

``` r
library(psych)
KMO(datos)
```

    ## Kaiser-Meyer-Olkin factor adequacy
    ## Call: KMO(r = datos)
    ## Overall MSA =  0.9
    ## MSA for each item = 
    ##   vocab1 designs1 similar1  matrix1 veranal2   vocab2  matrix2 designs2 
    ##     0.87     0.92     0.93     0.90     0.92     0.90     0.89     0.91

Observamos que todos los valores son bastante altos y que el estadístico
global vale 0.9, por lo que la adecuación de la muestra será bastante
buena al análisis factorial.

DETERMINACIÓN DEL NÚMERO DE FACTORES A EXTRAER: Calculamos los
autovalores de la matriz de correlaciones:

``` r
eigen(R2)$values
```

    ## [1] 5.3280352 0.8370123 0.4743501 0.3989081 0.3203761 0.2683994 0.2193804
    ## [8] 0.1535386

Sabemos que cuanto mayor sea el autovalor, más importante es ese factor.
Solo el primer autovalor cumple el criterio de ser mayor que 1, lo que
indica que debemos quedarnos con 1 solo factor según Kayser.

Estudiamos el porcentaje de varianza que este factor aportará :

``` r
eigen(R2)$values/nrow(R2)*100
```

    ## [1] 66.600439 10.462654  5.929376  4.986351  4.004701  3.354992  2.742255
    ## [8]  1.919232

y de forma acumulada

``` r
cumsum(eigen(R2)$values/nrow(R2)*100)
```

    ## [1]  66.60044  77.06309  82.99247  87.97882  91.98352  95.33851  98.08077
    ## [8] 100.00000

Si realizamos otros métodos para determinar el número de factores
tenemos:

``` r
scree(R2, pc=T)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

``` r
fa.parallel(R2,n.obs=nrow(datos),fa="fa",fm="ml")
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-12-2.png)<!-- -->

    ## Parallel analysis suggests that the number of factors =  2  and the number of components =  NA

``` r
library(psych)
library(nFactors)
```

    ## Warning: package 'nFactors' was built under R version 4.5.3

``` r
ac2<-parallel(subject=nrow(datos),var=ncol(datos),rep=1000,cent=.05)
nS2 <- nScree(x=eigen(R2)$values, aparallel=ac2$eigen$qevpea)
plotnScree(nS2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-12-3.png)<!-- -->

Gracias a los gráficos llegamos a la conclusión de que será más óptimo
quedarnos con 2 factores.

``` r
facCP2<-prcomp(datos,scale.=TRUE,tol=NULL)
summary(facCP2)
```

    ## Importance of components:
    ##                          PC1    PC2     PC3     PC4     PC5     PC6     PC7
    ## Standard deviation     2.308 0.9149 0.68873 0.63159 0.56602 0.51807 0.46838
    ## Proportion of Variance 0.666 0.1046 0.05929 0.04986 0.04005 0.03355 0.02742
    ## Cumulative Proportion  0.666 0.7706 0.82992 0.87979 0.91984 0.95339 0.98081
    ##                            PC8
    ## Standard deviation     0.39184
    ## Proportion of Variance 0.01919
    ## Cumulative Proportion  1.00000

Ahora tenemos que obtener las cargas factoriales, multiplicando cada
columna por la raíz cuadrada del autovalor correspondiente.

``` r
cargasCP2<-matrix(0,8,2)  #pongo 2 porque he elegido extraer 2 factores

for (i in 1:2) cargasCP2[,i]<-facCP2$rotation[,i]*facCP2$sdev[i]
cargasCP2
```

    ##            [,1]       [,2]
    ## [1,] -0.8589096  0.3404496
    ## [2,] -0.7747246 -0.3545584
    ## [3,] -0.8514118  0.2734360
    ## [4,] -0.8097354 -0.3055045
    ## [5,] -0.8146508  0.2669614
    ## [6,] -0.8445152  0.3496807
    ## [7,] -0.8092464 -0.2473950
    ## [8,] -0.7601291 -0.4153855

Cada uno de estos valores es la correlación que va a tener cada variable
con cada uno de los 2 factores hemos seleccionado. Se puede apreciar que
todas las variables están muy fuertemente relacionadas con el primer
factor. Mientras que el factor 2 tiene cargas mucho más pequeñas.

De manera gráfica:

``` r
fa.diagram(cargasCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

Todas las variables están conectadas fuertemente a F1 y F2 no tiene
ninguna conexión.

Podemos seguir con las comunalidades. Estas se definen como la parte de
explicación de cada variable. La comunalidad es el cuadrado de la suma
de las cargas para los factores seleccionados.

``` r
comunalidadCP<-matrix(0,8,2)
for (i in 1:8)
{for (j in 1:2)
{comunalidadCP[i,1]=comunalidadCP[i,1]+cargasCP2[i,j]^2
comunalidadCP[i,2]=1-comunalidadCP[i,1]}}
comunalidadCP
```

    ##           [,1]      [,2]
    ## [1,] 0.8536317 0.1463683
    ## [2,] 0.7259098 0.2740902
    ## [3,] 0.7996693 0.2003307
    ## [4,] 0.7490044 0.2509956
    ## [5,] 0.7349243 0.2650757
    ## [6,] 0.8354825 0.1645175
    ## [7,] 0.7160840 0.2839160
    ## [8,] 0.7503415 0.2496585

Los valores de la primera columna son altos en general (están entre 0.72
y 0.85), por lo que vemos que las variables están bien explicadas. Las
unicidades,lo que queda sin explicar (2ª columna) son muy bajas, lo que
confirma que el modelo de 2 factores es muy adecuado.

Representaciones gráficas

``` r
biplot(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

``` r
library(factoextra)
```

    ## Warning: package 'factoextra' was built under R version 4.5.3

    ## Welcome to factoextra!

    ## Want to learn more? See two factoextra-related books at https://www.datanovia.com/library/principal-component-methods

``` r
fviz_pca_biplot(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-17-2.png)<!-- -->

``` r
fviz_pca_var(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-17-3.png)<!-- -->

``` r
#No se pueden apreciar bien porque la muestra es grande
```

Seguimos con las rotaciones

``` r
rotacionCP<-varimax(cargasCP2,normalize=T)$loadings
print(rotacionCP,cutoff=0.3)
```

    ## 
    ## Loadings:
    ##      [,1]   [,2]  
    ## [1,] -0.856 -0.348
    ## [2,] -0.315 -0.792
    ## [3,] -0.804 -0.391
    ## [4,] -0.374 -0.781
    ## [5,] -0.773 -0.370
    ## [6,] -0.852 -0.331
    ## [7,] -0.414 -0.738
    ## [8,]        -0.826
    ## 
    ##                 [,1]  [,2]
    ## SS loadings    3.182 2.983
    ## Proportion Var 0.398 0.373
    ## Cumulative Var 0.398 0.771

Las variables V1, V3, V5 y V6 están claramente agrupadas en el Factor 1
y las variables V2, V4, V7 y V8 se agrupan en el factor 2.

Graficamente

``` r
fa.diagram(rotacionCP)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

Sobre estos ejes rotados podemos ver como se posicionan las variables o
una ampliación del gráfico anterior:

``` r
plot(rotacionCP[,1],rotacionCP[,2])
text(rotacionCP[,1],rotacionCP[,2],labels=names(datos),cex=.7)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

``` r
fe <- fa.extend(cor(datos), 2,1:8,8)
```

    ## Loading required namespace: GPArotation

    ## Warning in cor.smooth(r): Matrix was not positive definite, smoothing was done

``` r
extension.diagram(fe)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-20-2.png)<!-- -->

Medidas de consistencia Tomaremos para cada grupo de variables la medida
del 𝛼 de Cronbach.

``` r
library(psych)

#Creamos subconjuntos según los factores
datos1 <- datos[, c("vocab1", "similar1", "vocab2", "veranal2")]
datos2 <- datos[, c("designs1", "matrix1", "matrix2", "designs2")]

# Calculamos alfa de Cronbach para cada grupo
alpha(datos1, check.keys = TRUE)
```

    ## Number of categories should be increased  in order to count frequencies.

    ## 
    ## Reliability analysis   
    ## Call: alpha(x = datos1, check.keys = TRUE)
    ## 
    ##   raw_alpha std.alpha G6(smc) average_r S/N   ase mean sd median_r
    ##       0.92      0.92     0.9      0.74  11 0.011  101 15     0.72
    ## 
    ##     95% confidence boundaries 
    ##          lower alpha upper
    ## Feldt      0.9  0.92  0.94
    ## Duhachek   0.9  0.92  0.94
    ## 
    ##  Reliability if an item is dropped:
    ##          raw_alpha std.alpha G6(smc) average_r  S/N alpha se   var.r med.r
    ## vocab1        0.88      0.88    0.83      0.71  7.5    0.017 0.00034  0.71
    ## similar1      0.89      0.90    0.86      0.74  8.5    0.015 0.00541  0.71
    ## vocab2        0.89      0.89    0.85      0.73  8.0    0.015 0.00293  0.70
    ## veranal2      0.92      0.92    0.88      0.78 10.8    0.012 0.00200  0.79
    ## 
    ##  Item statistics 
    ##            n raw.r std.r r.cor r.drop mean sd
    ## vocab1   152  0.92  0.92  0.90   0.86   98 17
    ## similar1 152  0.90  0.90  0.85   0.82  104 17
    ## vocab2   152  0.91  0.91  0.88   0.84  101 16
    ## veranal2 152  0.85  0.86  0.78   0.76  102 15

``` r
alpha(datos2, check.keys = TRUE)
```

    ## Number of categories should be increased  in order to count frequencies.

    ## 
    ## Reliability analysis   
    ## Call: alpha(x = datos2, check.keys = TRUE)
    ## 
    ##   raw_alpha std.alpha G6(smc) average_r S/N   ase mean sd median_r
    ##       0.88      0.88    0.85      0.64 7.2 0.016  100 13     0.64
    ## 
    ##     95% confidence boundaries 
    ##          lower alpha upper
    ## Feldt     0.84  0.88  0.91
    ## Duhachek  0.84  0.88  0.91
    ## 
    ##  Reliability if an item is dropped:
    ##          raw_alpha std.alpha G6(smc) average_r S/N alpha se   var.r med.r
    ## designs1      0.85      0.85    0.79      0.65 5.6    0.021 0.00289  0.62
    ## matrix1       0.83      0.83    0.77      0.62 5.0    0.024 0.00142  0.62
    ## matrix2       0.84      0.84    0.78      0.64 5.4    0.022 0.00048  0.65
    ## designs2      0.85      0.85    0.79      0.65 5.6    0.021 0.00412  0.65
    ## 
    ##  Item statistics 
    ##            n raw.r std.r r.cor r.drop mean sd
    ## designs1 152  0.84  0.85  0.77   0.72   98 14
    ## matrix1  152  0.88  0.87  0.82   0.77  100 17
    ## matrix2  152  0.86  0.85  0.79   0.74  101 16
    ## designs2 152  0.84  0.85  0.77   0.72  101 14

``` r
#Calculamos el estadístico que nos interesa en nuestro estudio 


alpha(datos1,check.keys=TRUE)$total[1]
```

    ## Number of categories should be increased  in order to count frequencies.

    ##  raw_alpha
    ##  0.9191956

``` r
alpha(datos2,check.keys=TRUE)$total[1]
```

    ## Number of categories should be increased  in order to count frequencies.

    ##  raw_alpha
    ##  0.8764991

Ambos estadísticos son valores mayores que 0.7. Concretamente 0.9191956
para el primer grupo y 0.8764991 para el segundo, lo que indica que los
grupos son consistentes.

Puntuaciones factoriales.

``` r
facCP2$x[,1:2]
```

    ##                  PC1         PC2
    ##   [1,] -3.0497624431 -0.52357359
    ##   [2,] -1.0461204974  0.34373342
    ##   [3,] -3.0600735779 -0.26672239
    ##   [4,] -3.7307492416 -0.68839665
    ##   [5,]  0.1052999058  0.86191441
    ##   [6,] -0.0568458603 -1.94495432
    ##   [7,] -0.0674027067  0.27905103
    ##   [8,] -3.1817428023  0.31595981
    ##   [9,]  1.2444682267  1.27824657
    ##  [10,] -4.0462786696 -0.19496634
    ##  [11,]  2.7859132409  0.23505969
    ##  [12,] -2.4187991777  2.15835075
    ##  [13,]  0.3525145270  1.54094038
    ##  [14,] -0.4058700925 -0.33673960
    ##  [15,]  0.6420245459  1.54218829
    ##  [16,] -2.6954088551  0.45881704
    ##  [17,] -0.8928802123  1.10247479
    ##  [18,] -1.2518423091  0.22935425
    ##  [19,]  0.4650036627 -0.29177381
    ##  [20,] -2.6066882220 -0.19782631
    ##  [21,] -1.2583534994 -1.16698063
    ##  [22,] -1.9184270951  1.44339225
    ##  [23,] -2.2106899121  0.57681558
    ##  [24,] -0.9383032783 -0.49862218
    ##  [25,]  0.8734394118  0.34123882
    ##  [26,] -2.2875314735 -0.29879385
    ##  [27,] -0.3576960460 -0.25415532
    ##  [28,] -3.2684932894  2.90802799
    ##  [29,]  1.5713130362 -0.41007891
    ##  [30,] -1.6516956205  0.02894866
    ##  [31,] -1.6771362915  0.35281670
    ##  [32,] -1.5899503149  0.31912694
    ##  [33,] -0.7621814333 -0.99037757
    ##  [34,]  1.0560771478 -0.45020875
    ##  [35,] -0.1577760969  0.62539625
    ##  [36,]  1.2424502121 -1.85949092
    ##  [37,] -2.0660084757  1.62223618
    ##  [38,]  1.5272401525  0.63152575
    ##  [39,]  0.4261249014  0.53484391
    ##  [40,] -1.5313804425 -0.16578834
    ##  [41,] -2.6016960543  0.02124052
    ##  [42,] -3.8097414785 -0.76857554
    ##  [43,]  1.9551940456  1.56266068
    ##  [44,] -5.2250928042 -0.83582823
    ##  [45,]  1.2978130185  0.77082785
    ##  [46,] -0.8699448816  1.87368191
    ##  [47,] -0.8781276189 -0.82043926
    ##  [48,] -1.8764401113  1.82035174
    ##  [49,]  1.7513158577  0.94755054
    ##  [50,] -0.5096094915 -0.19791496
    ##  [51,] -1.0878042984  0.83542918
    ##  [52,] -1.1723725760  0.38956593
    ##  [53,] -1.6013050721  0.94010410
    ##  [54,] -0.4122336484 -0.05928085
    ##  [55,] -0.8722532296  0.94031328
    ##  [56,] -0.4728267171 -0.55874528
    ##  [57,] -1.3856660656  0.64869006
    ##  [58,] -1.3000733569 -0.64796954
    ##  [59,] -1.2383147640 -0.43161027
    ##  [60,] -3.3208413615 -1.14645623
    ##  [61,] -4.3472166390 -0.42586961
    ##  [62,] -3.4665548622  1.15110612
    ##  [63,] -1.5052837811 -0.14446713
    ##  [64,] -0.3957277119  0.32679739
    ##  [65,]  1.0037969216  0.22732727
    ##  [66,]  0.6983225661  0.03857105
    ##  [67,] -0.8047156598 -1.33919922
    ##  [68,]  0.3740224136  0.85998741
    ##  [69,] -2.5720501026  0.51574224
    ##  [70,] -1.9253736222  0.99111042
    ##  [71,]  1.5750203844 -0.09448729
    ##  [72,] -1.9399587163  0.70814900
    ##  [73,]  0.4067936006 -1.30048533
    ##  [74,] -0.1985651865 -0.79036496
    ##  [75,]  0.2558921341  0.48304338
    ##  [76,]  1.3520283189 -0.22596437
    ##  [77,] -0.6771704760 -0.17543066
    ##  [78,] -0.9770103903  0.83738687
    ##  [79,] -0.3679399141  0.74957846
    ##  [80,]  1.5983998297 -0.42082660
    ##  [81,] -0.3373214339  0.34293548
    ##  [82,] -0.8041919051 -0.99199616
    ##  [83,] -1.5391605421 -0.37744110
    ##  [84,] -3.7239112457 -0.34324554
    ##  [85,] -1.5685988839 -0.42691370
    ##  [86,]  0.3966318030  0.03460634
    ##  [87,]  0.3895806319  0.22916758
    ##  [88,] -1.6323743934 -0.34956889
    ##  [89,]  1.2485155575  0.08494014
    ##  [90,]  3.9541936736 -0.71948026
    ##  [91,]  0.5754343689 -1.06058850
    ##  [92,]  1.3456421954 -0.38773300
    ##  [93,] -0.0246179687  0.02684443
    ##  [94,]  6.0365542096 -0.40629475
    ##  [95,]  1.8937608560 -1.44479883
    ##  [96,]  1.7473486195 -0.17493032
    ##  [97,]  0.2903789286  1.51157106
    ##  [98,] -0.5884386486  0.29317397
    ##  [99,] -1.0195289502 -1.98290642
    ## [100,] -1.3920512143 -0.26727426
    ## [101,]  3.4145730621  0.70550904
    ## [102,]  3.8044094155 -0.22416154
    ## [103,]  6.5366787958 -0.27097035
    ## [104,]  0.4774392621 -0.63644109
    ## [105,]  2.1064698012 -0.91972887
    ## [106,]  0.3411616380 -1.69670457
    ## [107,] -0.9265941617  1.14810769
    ## [108,] -0.0452468056  1.10559165
    ## [109,] -1.5778384070 -0.03953137
    ## [110,]  1.3893415974  0.54837292
    ## [111,]  1.8268191408 -0.14224142
    ## [112,] -0.4074655890 -0.53339880
    ## [113,]  7.3574112620 -0.13608409
    ## [114,]  1.1560919533 -0.21833121
    ## [115,] -0.2915366070  0.51528672
    ## [116,]  0.8580906419 -0.19242209
    ## [117,]  0.7983943271 -0.04001596
    ## [118,] -0.7810547541 -2.17042852
    ## [119,] -0.5813125032  0.39157368
    ## [120,]  0.8222174754  0.56763908
    ## [121,]  8.6568862952  0.50399450
    ## [122,] -1.9300882806 -1.81084838
    ## [123,]  2.4487954743  2.00471670
    ## [124,] -0.7651363320 -2.67654489
    ## [125,]  0.1425575384  1.08309737
    ## [126,] -0.0001631922  0.22348004
    ## [127,]  2.2511960224  0.47528007
    ## [128,] -0.6849149800  0.26782391
    ## [129,] -3.9386693008 -1.19426500
    ## [130,]  5.8552400643 -0.53163265
    ## [131,]  4.3577651516  1.05975152
    ## [132,]  5.0839550959  0.36236995
    ## [133,] -1.0249803453  0.62592785
    ## [134,]  5.5460539620 -0.22008541
    ## [135,]  1.0482509657  0.70122549
    ## [136,]  4.8147313636 -0.81911756
    ## [137,]  1.8927059481  0.16403311
    ## [138,]  3.3777938108  0.04376050
    ## [139,]  0.2995017446 -1.67977845
    ## [140,]  2.5402863136  0.60553842
    ## [141,] -0.0002045526 -1.36503633
    ## [142,] -0.7013130977 -0.21034316
    ## [143,]  2.2661471195 -1.18035513
    ## [144,] -0.8935207827 -0.95684146
    ## [145,] -0.4717911844  0.61618116
    ## [146,] -1.9940464372 -0.06065150
    ## [147,] -1.2647872588 -0.95787226
    ## [148,]  0.5137379004 -0.58798827
    ## [149,] -0.1247225617 -1.52295334
    ## [150,]  1.6205384293  0.14152390
    ## [151,] -0.2181815042 -0.55084984
    ## [152,]  3.2080118741 -0.35153912

Graficamente

``` r
plot(facCP2$x[,1],facCP2$x[,2])
text(facCP2$x[,1],facCP2$x[,2],labels=rownames(datos),cex=.7)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->

``` r
fviz_pca_ind(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-23-2.png)<!-- -->

SEGUNDO EJERCICIO

Los datos del fichero sdq.xls contiene los valores para 425 estudiantes
de 30 variables de autopercepción. Los valores van de 1 a 6 (Falso a
verdadero).

``` r
library(readxl)
datos<-read_excel("sdq.xls")
head(datos)
```

    ## # A tibble: 6 × 30
    ##    sdq1  sdq2  sdq3 sdq4r sdq5r  sdq6  sdq7  sdq8 sdq9r sdq10r sdq11r sdq12
    ##   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>  <dbl> <dbl>
    ## 1     3     6     6     3     6     3     4     4     6      6      6     4
    ## 2     2     5     6     1     5     6     2     5     6      4      5     6
    ## 3     1     1     3     1     6     4     1     6     6      1      2     5
    ## 4     5     6     6     5     6     4     4     5     5      6      5     5
    ## 5     4     2     5     1     3     5     2     2     4      5      4     5
    ## 6     6     5     5     6     6     3     5     6     6      6      6     5
    ## # ℹ 18 more variables: sdq13 <dbl>, sdq14 <dbl>, sdq15r <dbl>, sdq16r <dbl>,
    ## #   sdq17r <dbl>, sdq18 <dbl>, sdq19 <dbl>, sdq20 <dbl>, sdq21r <dbl>,
    ## #   sdq22r <dbl>, sdq23r <dbl>, sdq24 <dbl>, sdq25 <dbl>, sdq26 <dbl>,
    ## #   sdq27r <dbl>, sdq28r <dbl>, sdq29r <dbl>, sdq30 <dbl>

``` r
summary(datos)
```

    ##       sdq1            sdq2            sdq3           sdq4r      
    ##  Min.   :1.000   Min.   :1.000   Min.   :1.000   Min.   :1.000  
    ##  1st Qu.:3.000   1st Qu.:4.000   1st Qu.:4.000   1st Qu.:2.000  
    ##  Median :5.000   Median :5.000   Median :5.000   Median :4.000  
    ##  Mean   :4.169   Mean   :4.833   Mean   :4.816   Mean   :3.819  
    ##  3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000  
    ##  Max.   :6.000   Max.   :6.000   Max.   :6.000   Max.   :6.000  
    ##      sdq5r            sdq6            sdq7            sdq8      
    ##  Min.   :1.000   Min.   :1.000   Min.   :1.000   Min.   :1.000  
    ##  1st Qu.:5.000   1st Qu.:3.000   1st Qu.:3.000   1st Qu.:4.000  
    ##  Median :6.000   Median :4.000   Median :4.000   Median :5.000  
    ##  Mean   :5.318   Mean   :4.005   Mean   :4.054   Mean   :4.769  
    ##  3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000  
    ##  Max.   :6.000   Max.   :6.000   Max.   :6.000   Max.   :6.000  
    ##      sdq9r           sdq10r          sdq11r          sdq12      
    ##  Min.   :1.000   Min.   :1.000   Min.   :1.000   Min.   :1.000  
    ##  1st Qu.:4.000   1st Qu.:4.000   1st Qu.:4.000   1st Qu.:4.000  
    ##  Median :6.000   Median :6.000   Median :6.000   Median :5.000  
    ##  Mean   :4.856   Mean   :4.793   Mean   :5.024   Mean   :4.438  
    ##  3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000  
    ##  Max.   :6.000   Max.   :6.000   Max.   :6.000   Max.   :6.000  
    ##      sdq13           sdq14           sdq15r          sdq16r     
    ##  Min.   :1.000   Min.   :1.000   Min.   :1.000   Min.   :1.000  
    ##  1st Qu.:2.000   1st Qu.:4.000   1st Qu.:5.000   1st Qu.:3.000  
    ##  Median :4.000   Median :5.000   Median :6.000   Median :5.000  
    ##  Mean   :3.847   Mean   :4.774   Mean   :5.144   Mean   :4.296  
    ##  3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000  
    ##  Max.   :6.000   Max.   :6.000   Max.   :6.000   Max.   :6.000  
    ##      sdq17r          sdq18           sdq19           sdq20      
    ##  Min.   :1.000   Min.   :1.000   Min.   :1.000   Min.   :1.000  
    ##  1st Qu.:4.000   1st Qu.:3.000   1st Qu.:3.000   1st Qu.:4.000  
    ##  Median :6.000   Median :5.000   Median :5.000   Median :5.000  
    ##  Mean   :4.962   Mean   :4.191   Mean   :4.235   Mean   :4.807  
    ##  3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000  
    ##  Max.   :6.000   Max.   :6.000   Max.   :6.000   Max.   :6.000  
    ##      sdq21r          sdq22r          sdq23r          sdq24      
    ##  Min.   :1.000   Min.   :1.000   Min.   :1.000   Min.   :1.000  
    ##  1st Qu.:5.000   1st Qu.:4.000   1st Qu.:5.000   1st Qu.:4.000  
    ##  Median :6.000   Median :6.000   Median :6.000   Median :5.000  
    ##  Mean   :5.042   Mean   :4.868   Mean   :5.132   Mean   :4.464  
    ##  3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000  
    ##  Max.   :6.000   Max.   :6.000   Max.   :6.000   Max.   :6.000  
    ##      sdq25           sdq26           sdq27r          sdq28r     
    ##  Min.   :1.000   Min.   :1.000   Min.   :1.000   Min.   :1.000  
    ##  1st Qu.:3.000   1st Qu.:5.000   1st Qu.:2.000   1st Qu.:4.000  
    ##  Median :4.000   Median :6.000   Median :4.000   Median :6.000  
    ##  Mean   :3.967   Mean   :5.518   Mean   :3.819   Mean   :4.685  
    ##  3rd Qu.:5.000   3rd Qu.:6.000   3rd Qu.:6.000   3rd Qu.:6.000  
    ##  Max.   :6.000   Max.   :6.000   Max.   :6.000   Max.   :6.000  
    ##      sdq29r          sdq30      
    ##  Min.   :1.000   Min.   :1.000  
    ##  1st Qu.:6.000   1st Qu.:4.000  
    ##  Median :6.000   Median :5.000  
    ##  Mean   :5.576   Mean   :4.711  
    ##  3rd Qu.:6.000   3rd Qu.:6.000  
    ##  Max.   :6.000   Max.   :6.000

Antes de empezar a hacer el análisis, contrastáremos la correlación,
normalidad y linealidad. En primer lugar contrastaremos la normalidad de
forma univariante con Kolmogorov y multivariante con Henze-Zirkler.

``` r
library("mvnormtest")
library(MVN)
library(nortest)

lapply(datos, lillie.test)
```

    ## $sdq1
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.20753, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq2
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.24025, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq3
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.27498, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq4r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.20137, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq5r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.4009, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq6
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.18598, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq7
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.19934, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq8
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.24149, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq9r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.29739, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq10r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.2833, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq11r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.28303, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq12
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.22404, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq13
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.1975, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq14
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.25431, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq15r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.37107, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq16r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.21454, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq17r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.3354, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq18
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.19481, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq19
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.2177, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq20
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.24461, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq21r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.35757, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq22r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.31663, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq23r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.37242, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq24
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.21661, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq25
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.21825, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq26
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.41027, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq27r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.18669, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq28r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.31406, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq29r
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.44908, p-value < 2.2e-16
    ## 
    ## 
    ## $sdq30
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.23531, p-value < 2.2e-16

``` r
  mvn(datos, univariate_test="Lillie")
```

    ## $multivariate_normality
    ##            Test Statistic p.value     Method          MVN
    ## 1 Henze-Zirkler      1.27  <0.001 asymptotic ✗ Not normal
    ## 
    ## $univariate_normality
    ##               Test Variable Statistic p.value    Normality
    ## 1  Lilliefors (KS)     sdq1     0.208  <0.001 ✗ Not normal
    ## 2  Lilliefors (KS)     sdq2     0.240  <0.001 ✗ Not normal
    ## 3  Lilliefors (KS)     sdq3     0.275  <0.001 ✗ Not normal
    ## 4  Lilliefors (KS)    sdq4r     0.201  <0.001 ✗ Not normal
    ## 5  Lilliefors (KS)    sdq5r     0.401  <0.001 ✗ Not normal
    ## 6  Lilliefors (KS)     sdq6     0.186  <0.001 ✗ Not normal
    ## 7  Lilliefors (KS)     sdq7     0.199  <0.001 ✗ Not normal
    ## 8  Lilliefors (KS)     sdq8     0.241  <0.001 ✗ Not normal
    ## 9  Lilliefors (KS)    sdq9r     0.297  <0.001 ✗ Not normal
    ## 10 Lilliefors (KS)   sdq10r     0.283  <0.001 ✗ Not normal
    ## 11 Lilliefors (KS)   sdq11r     0.283  <0.001 ✗ Not normal
    ## 12 Lilliefors (KS)    sdq12     0.224  <0.001 ✗ Not normal
    ## 13 Lilliefors (KS)    sdq13     0.198  <0.001 ✗ Not normal
    ## 14 Lilliefors (KS)    sdq14     0.254  <0.001 ✗ Not normal
    ## 15 Lilliefors (KS)   sdq15r     0.371  <0.001 ✗ Not normal
    ## 16 Lilliefors (KS)   sdq16r     0.215  <0.001 ✗ Not normal
    ## 17 Lilliefors (KS)   sdq17r     0.335  <0.001 ✗ Not normal
    ## 18 Lilliefors (KS)    sdq18     0.195  <0.001 ✗ Not normal
    ## 19 Lilliefors (KS)    sdq19     0.218  <0.001 ✗ Not normal
    ## 20 Lilliefors (KS)    sdq20     0.245  <0.001 ✗ Not normal
    ## 21 Lilliefors (KS)   sdq21r     0.358  <0.001 ✗ Not normal
    ## 22 Lilliefors (KS)   sdq22r     0.317  <0.001 ✗ Not normal
    ## 23 Lilliefors (KS)   sdq23r     0.372  <0.001 ✗ Not normal
    ## 24 Lilliefors (KS)    sdq24     0.217  <0.001 ✗ Not normal
    ## 25 Lilliefors (KS)    sdq25     0.218  <0.001 ✗ Not normal
    ## 26 Lilliefors (KS)    sdq26     0.410  <0.001 ✗ Not normal
    ## 27 Lilliefors (KS)   sdq27r     0.187  <0.001 ✗ Not normal
    ## 28 Lilliefors (KS)   sdq28r     0.314  <0.001 ✗ Not normal
    ## 29 Lilliefors (KS)   sdq29r     0.449  <0.001 ✗ Not normal
    ## 30 Lilliefors (KS)    sdq30     0.235  <0.001 ✗ Not normal
    ## 
    ## $descriptives
    ##    Variable   n  Mean Std.Dev Median Min Max 25th 75th   Skew Kurtosis
    ## 1      sdq1 425 4.169   1.796      5   1   6    3    6 -0.568    1.952
    ## 2      sdq2 425 4.833   1.371      5   1   6    4    6 -1.209    3.722
    ## 3      sdq3 425 4.816   1.422      5   1   6    4    6 -0.964    2.817
    ## 4     sdq4r 425 3.819   1.920      4   1   6    2    6 -0.246    1.514
    ## 5     sdq5r 425 5.318   1.270      6   1   6    5    6 -1.952    5.875
    ## 6      sdq6 425 4.005   1.815      4   1   6    3    6 -0.448    1.832
    ## 7      sdq7 425 4.054   1.799      4   1   6    3    6 -0.483    1.867
    ## 8      sdq8 425 4.769   1.383      5   1   6    4    6 -1.214    3.813
    ## 9     sdq9r 425 4.856   1.578      6   1   6    4    6 -1.273    3.390
    ## 10   sdq10r 425 4.793   1.581      6   1   6    4    6 -1.163    3.137
    ## 11   sdq11r 425 5.024   1.294      6   1   6    4    6 -1.391    4.282
    ## 12    sdq12 425 4.438   1.485      5   1   6    4    6 -0.837    2.786
    ## 13    sdq13 425 3.847   1.866      4   1   6    2    6 -0.311    1.655
    ## 14    sdq14 425 4.774   1.382      5   1   6    4    6 -1.280    4.006
    ## 15   sdq15r 425 5.144   1.457      6   1   6    5    6 -1.661    4.497
    ## 16   sdq16r 425 4.296   1.795      5   1   6    3    6 -0.672    2.044
    ## 17   sdq17r 425 4.962   1.594      6   1   6    4    6 -1.446    3.774
    ## 18    sdq18 425 4.191   1.788      5   1   6    3    6 -0.575    1.965
    ## 19    sdq19 425 4.235   1.694      5   1   6    3    6 -0.625    2.128
    ## 20    sdq20 425 4.807   1.452      5   1   6    4    6 -1.267    3.741
    ## 21   sdq21r 425 5.042   1.532      6   1   6    5    6 -1.525    4.077
    ## 22   sdq22r 425 4.868   1.663      6   1   6    4    6 -1.340    3.414
    ## 23   sdq23r 425 5.132   1.467      6   1   6    5    6 -1.669    4.603
    ## 24    sdq24 425 4.464   1.549      5   1   6    4    6 -0.877    2.771
    ## 25    sdq25 425 3.967   1.777      4   1   6    3    5 -0.467    1.852
    ## 26    sdq26 425 5.518   1.012      6   1   6    5    6 -2.769   11.193
    ## 27   sdq27r 425 3.819   1.882      4   1   6    2    6 -0.175    1.511
    ## 28   sdq28r 425 4.685   1.758      6   1   6    4    6 -1.032    2.598
    ## 29   sdq29r 425 5.576   0.961      6   1   6    6    6 -2.595    9.302
    ## 30    sdq30 425 4.711   1.455      5   1   6    4    6 -1.113    3.375
    ## 
    ## $data
    ## # A tibble: 425 × 30
    ##     sdq1  sdq2  sdq3 sdq4r sdq5r  sdq6  sdq7  sdq8 sdq9r sdq10r sdq11r sdq12
    ##    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>  <dbl> <dbl>
    ##  1     3     6     6     3     6     3     4     4     6      6      6     4
    ##  2     2     5     6     1     5     6     2     5     6      4      5     6
    ##  3     1     1     3     1     6     4     1     6     6      1      2     5
    ##  4     5     6     6     5     6     4     4     5     5      6      5     5
    ##  5     4     2     5     1     3     5     2     2     4      5      4     5
    ##  6     6     5     5     6     6     3     5     6     6      6      6     5
    ##  7     2     6     6     3     6     6     1     6     6      3      6     6
    ##  8     1     6     6     1     6     6     1     6     6      4      6     6
    ##  9     3     2     6     1     6     1     3     3     6      1      2     6
    ## 10     6     6     6     6     6     5     6     6     5      6      6     5
    ## # ℹ 415 more rows
    ## # ℹ 18 more variables: sdq13 <dbl>, sdq14 <dbl>, sdq15r <dbl>, sdq16r <dbl>,
    ## #   sdq17r <dbl>, sdq18 <dbl>, sdq19 <dbl>, sdq20 <dbl>, sdq21r <dbl>,
    ## #   sdq22r <dbl>, sdq23r <dbl>, sdq24 <dbl>, sdq25 <dbl>, sdq26 <dbl>,
    ## #   sdq27r <dbl>, sdq28r <dbl>, sdq29r <dbl>, sdq30 <dbl>
    ## 
    ## $subset
    ## NULL
    ## 
    ## $outlierMethod
    ## [1] "none"
    ## 
    ## attr(,"class")
    ## [1] "mvn"

Los datos no siguen una normal multivariante ni univariante.

En segundo lugar analizamos la correlación entre variables.

``` r
R<-cor(datos, method="pearson")
library(corrplot)
corrplot(R, sig.level=0.05, typ="lower")
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-26-1.png)<!-- -->

``` r
library(ggcorrplot)
ggcorrplot(R, type="lower", hc.order=T)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-26-2.png)<!-- -->

``` r
det(R)
```

    ## [1] 2.400713e-06

Como no lo tenemos claro del todo, contrastamos de forma efectiva el
test de Barlett.

``` r
library(psych)
cortest.bartlett(R, n=nrow(datos))
```

    ## $chisq
    ## [1] 5346.271
    ## 
    ## $p.value
    ## [1] 0
    ## 
    ## $df
    ## [1] 435

Afirmando que podemos rechazar la hipótesis nula y por tanto va a
existir correlación entre las variables.

Como prueba previa se debe calcular el estadístico de
Kayser-Meyer-Olkin.

``` r
library(psych)
KMO(datos)
```

    ## Kaiser-Meyer-Olkin factor adequacy
    ## Call: KMO(r = datos)
    ## Overall MSA =  0.88
    ## MSA for each item = 
    ##   sdq1   sdq2   sdq3  sdq4r  sdq5r   sdq6   sdq7   sdq8  sdq9r sdq10r sdq11r 
    ##   0.91   0.88   0.89   0.92   0.89   0.79   0.89   0.85   0.84   0.91   0.89 
    ##  sdq12  sdq13  sdq14 sdq15r sdq16r sdq17r  sdq18  sdq19  sdq20 sdq21r sdq22r 
    ##   0.87   0.92   0.85   0.83   0.90   0.81   0.85   0.91   0.87   0.82   0.90 
    ## sdq23r  sdq24  sdq25  sdq26 sdq27r sdq28r sdq29r  sdq30 
    ##   0.86   0.89   0.94   0.82   0.85   0.91   0.87   0.88

Se observa un estadístico global de KMO de 0.88 y los parciales todos
superiores a 0.79 por lo que la adecuación de la muestra será bastante
buena al análisis factorial.

En primer lugar determinamos el número de factores a extraer.

``` r
eigen(R)$values
```

    ##  [1] 6.5949496 4.8537169 2.4669326 1.5392805 1.2497182 1.0521436 0.9408342
    ##  [8] 0.8454873 0.8102846 0.7609676 0.7207006 0.7004143 0.6172549 0.5839796
    ## [15] 0.5747319 0.5403894 0.5268530 0.4964674 0.4559921 0.4445354 0.4208006
    ## [22] 0.3839436 0.3715222 0.3593831 0.3277529 0.3087544 0.2938909 0.2796372
    ## [29] 0.2570353 0.2216464

Por lo que al haber 6 autovalores mayores de 1, nos quedaríamos con 6
factores como primera decisión. Si estudiamos el porcentaje que esos 6
factores aportarán tendremos para cada factor:

``` r
cumsum(eigen(R)$values/nrow(R)*100)
```

    ##  [1]  21.98317  38.16222  46.38533  51.51626  55.68199  59.18914  62.32525
    ##  [8]  65.14354  67.84449  70.38105  72.78339  75.11810  77.17562  79.12221
    ## [15]  81.03799  82.83929  84.59546  86.25035  87.77033  89.25211  90.65478
    ## [22]  91.93459  93.17300  94.37094  95.46345  96.49263  97.47227  98.40439
    ## [29]  99.26118 100.00000

Vemos como a partir del 3er factor empiezan a aportar alrededor del 5%
por lo que aunque en una primera impresión decidimos quedarnos con 6,
podriamos pasar a hacerlos con 3.

Si realizamos otros métodos para determinar el numero de factores
tenemos:

``` r
scree(R, pc=T)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-31-1.png)<!-- -->

``` r
fa.parallel(R, n.obs=nrow(datos), fa="fa", fm="ml")
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-31-2.png)<!-- -->

    ## Parallel analysis suggests that the number of factors =  5  and the number of components =  NA

``` r
library(psych) 
library(nFactors)
ac2<-parallel(subject=nrow(datos),var=ncol(datos),rep=1000,cent=.05) 
nS2 <- nScree(x=eigen(R)$values, aparallel=ac2$eigen$qevpea)
plotnScree(nS2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-31-3.png)<!-- -->

Por lo que no hay una decisión clara, por lo que decidiremos trabajar
con 3 factores.

Seguiremos a analizar factorialmente los datos.

Para obtener las cargas factoriales, es decir que es cada factor tenemos
que:

``` r
facCP2<-prcomp(datos, scale.=T, tol=NULL)
cargasCP2<-matrix(0,30,3)
for (i in 1:3) 
cargasCP2[,i]<-facCP2$rotation[,i]*facCP2$sdev[i] 
cargasCP2
```

    ##            [,1]       [,2]        [,3]
    ##  [1,] 0.6810636 -0.4585171  0.17351852
    ##  [2,] 0.4542535  0.3220270 -0.42903240
    ##  [3,] 0.3071464  0.5715391  0.22244845
    ##  [4,] 0.5757455 -0.4088256  0.14194851
    ##  [5,] 0.4630910  0.1910176 -0.35923658
    ##  [6,] 0.1851172  0.4257465  0.31610394
    ##  [7,] 0.5598778 -0.3175068  0.22607818
    ##  [8,] 0.4110213  0.4056962 -0.25207590
    ##  [9,] 0.2734598  0.3713992  0.15014440
    ## [10,] 0.6096210 -0.2569093  0.01179036
    ## [11,] 0.5610652  0.2858218 -0.28174486
    ## [12,] 0.1448961  0.6127552  0.35709741
    ## [13,] 0.6963302 -0.3258406  0.20119046
    ## [14,] 0.4938875  0.3302434 -0.32241419
    ## [15,] 0.2359765  0.3163193  0.05851335
    ## [16,] 0.6335618 -0.4200566  0.16353599
    ## [17,] 0.4080007  0.2251481 -0.50599126
    ## [18,] 0.1073286  0.6488958  0.46843035
    ## [19,] 0.6471858 -0.4407982  0.17620091
    ## [20,] 0.4022981  0.2899427 -0.15456319
    ## [21,] 0.2412560  0.3818849  0.31825899
    ## [22,] 0.6125352 -0.2099958  0.23342159
    ## [23,] 0.4733941  0.2203723 -0.45227220
    ## [24,] 0.2017392  0.6515344  0.36150896
    ## [25,] 0.6019096 -0.3944634  0.17698522
    ## [26,] 0.2867020  0.1864230 -0.18323956
    ## [27,] 0.2600653  0.3954080  0.10235284
    ## [28,] 0.6951034 -0.3704063  0.12953243
    ## [29,] 0.5576270  0.2695519 -0.43582260
    ## [30,] 0.1912910  0.6635583  0.36306775

En este caso al haber más variables ya no es tan fácil de interpretar
estos valores directamente, si usamos la gráficas de las correlaciones
con cada factor.

``` r
fa.diagram(cargasCP2, sort=T, labels=NULL)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-33-1.png)<!-- -->

``` r
fe2<-fa.extend(cor(datos), 3, 1:30, 30, rotate="varimax")
```

    ## Warning in cor.smooth(r): Matrix was not positive definite, smoothing was done

``` r
extension.diagram(fe2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-33-2.png)<!-- -->

Aquí con este gráfico vemos que variables se asocian con los factores, y
cuales no se relacionan con ninguna como sdq15r, mientras que sdq30r se
relaciona con el factor 2 directamente con un peso de 0.8.

Ahora estudiamos las comunalidades, es decir como de bien está
representada cada variable:

``` r
comunalidadCP2<-matrix(0,30,2)
for (i in 1:30) 
  {for (j in 1:3)
{comunalidadCP2[i,1]=comunalidadCP2[i,1]+cargasCP2[i,j]^2
comunalidadCP2[i,2]=1-comunalidadCP2[i,1]}} 
comunalidadCP2
```

    ##            [,1]      [,2]
    ##  [1,] 0.7041942 0.2958058
    ##  [2,] 0.4941164 0.5058836
    ##  [3,] 0.4704791 0.5295209
    ##  [4,] 0.5187706 0.4812294
    ##  [5,] 0.3799919 0.6200081
    ##  [6,] 0.3154501 0.6845499
    ##  [7,] 0.4653850 0.5346150
    ##  [8,] 0.3970701 0.6029299
    ##  [9,] 0.2352610 0.7647390
    ## [10,] 0.4377791 0.5622209
    ## [11,] 0.4758684 0.5241316
    ## [12,] 0.5239824 0.4760176
    ## [13,] 0.6315254 0.3684746
    ## [14,] 0.4569365 0.5430635
    ## [15,] 0.1591666 0.8408334
    ## [16,] 0.6045921 0.3954079
    ## [17,] 0.4731834 0.5268166
    ## [18,] 0.6520122 0.3479878
    ## [19,] 0.6441992 0.3558008
    ## [20,] 0.2698003 0.7301997
    ## [21,] 0.3053293 0.6946707
    ## [22,] 0.4737832 0.5262168
    ## [23,] 0.4772161 0.5227839
    ## [24,] 0.5958845 0.4041155
    ## [25,] 0.5492203 0.4507797
    ## [26,] 0.1505283 0.8494717
    ## [27,] 0.2344576 0.7655424
    ## [28,] 0.6371482 0.3628518
    ## [29,] 0.5735474 0.4264526
    ## [30,] 0.6087200 0.3912800

Podemos ver como hay variables que estan muy mal explicadas como la 26,
15.05% frente a 84.94% mientras que hay otras que están mejor
explicadas, aún así habrá que tenerlo en cuenta a la hora de la
interpretación final.

Si hacemos las representaciones gráficas, vemos como no tiene sentido
representar los individuos en casos como este con un tamaño tan grande
de muestra:

``` r
library(psych)
library(nFactors)
biplot(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-35-1.png)<!-- -->

``` r
fviz_pca_biplot(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-35-2.png)<!-- -->

``` r
fviz_pca_var(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-35-3.png)<!-- -->

Si hiciéramos las representaciones parciales, deberíamos hacer todas las
combinaciones de 1 a 3, pero conforme se rebaja la dimensión empiezan a
no tener sentido.

``` r
fviz_pca_var(facCP2, axes=c(1,3))
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-36-1.png)<!-- -->

``` r
fviz_pca_var(facCP2, axes=c(1,2))
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-36-2.png)<!-- -->

``` r
fviz_pca_var(facCP2, axes=c(2,3))
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-36-3.png)<!-- -->

``` r
facCP2$x[1:10,1:3]
```

    ##              PC1        PC2        PC3
    ##  [1,]  0.1160835  1.6861309 -0.7710750
    ##  [2,] -0.6735217  2.5534882  1.0672816
    ##  [3,] -7.9803300  0.5758767  2.1361691
    ##  [4,]  3.0236810  0.4278540  0.5148976
    ##  [5,] -3.2297678 -1.0100447  2.1881882
    ##  [6,]  3.3174917 -0.8636706 -0.2649615
    ##  [7,] -0.6054874  4.4594461 -0.6120169
    ##  [8,] -1.9103138  5.6113362 -1.5937223
    ##  [9,] -5.5204053  1.2941579  3.5199264
    ## [10,]  3.6860606 -0.4795514 -0.3869730

Aquí vemos la proyección de cada individuo sobre cada componente.

Analizamos las rotaciones para interpretar mejor las cargas factoriales.

``` r
rotacionCP<-varimax(cargasCP2, normalize=T)$loadings
print(rotacionCP, cutoff=0.3)
```

    ## 
    ## Loadings:
    ##       [,1]   [,2]   [,3]  
    ##  [1,]  0.832              
    ##  [2,]               -0.694
    ##  [3,]         0.646       
    ##  [4,]  0.713              
    ##  [5,]               -0.598
    ##  [6,]         0.560       
    ##  [7,]  0.680              
    ##  [8,]               -0.573
    ##  [9,]         0.442       
    ## [10,]  0.616              
    ## [11,]               -0.634
    ## [12,]         0.715       
    ## [13,]  0.782              
    ## [14,]               -0.642
    ## [15,]         0.336       
    ## [16,]  0.772              
    ## [17,]               -0.687
    ## [18,]         0.799       
    ## [19,]  0.797              
    ## [20,]               -0.453
    ## [21,]         0.543       
    ## [22,]  0.666              
    ## [23,]               -0.683
    ## [24,]         0.762       
    ## [25,]  0.738              
    ## [26,]               -0.368
    ## [27,]         0.428       
    ## [28,]  0.782              
    ## [29,]               -0.738
    ## [30,]         0.769       
    ## 
    ##                 [,1]  [,2]  [,3]
    ## SS loadings    5.650 4.108 4.158
    ## Proportion Var 0.188 0.137 0.139
    ## Cumulative Var 0.188 0.325 0.464

Vemos como se agrupan las variables en los diferentes factores, y por
ejemplo vemos claramente que los del factor 3 son todos negativos.
Además de varianza acumulada aporta casi un 50%.

Podemos expresar los factores como :

$F_{1}=0.832X_{1}+0.713X_{4}+...$ $F_{2}=0.646X_{3}+0.560X_{6}+...$
$F_{3}=-0.694X_{2}-0.598X_{5}+...$

En este caso la explicación si obtenemos el gráfico será:

``` r
fa.diagram(rotacionCP)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-39-1.png)<!-- -->

Vemos un primer factor marcado por las variables V1,V19,… frente a un
segundo factor marcado porV18,V30 y un tercero marcado por V29 y V2.

``` r
fe <- fa.extend(cor(datos), 3,1:30,30) 
```

    ## Warning in cor.smooth(r): Matrix was not positive definite, smoothing was done

``` r
extension.diagram(fe)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-40-1.png)<!-- -->

Las medidas de consistencia mide, si dentro de ellos existe
consistencia.

EJERCICIO 3

Se supone que estos 10 ítems reflejan dos aspectos conductuales de TDAH:
problemas de atención y problemas de hiperactividad/impulsividad. Se
asumió que los primeros cinco ítems tocarían la dimensión de problemas
de atención, mientras que los últimos cinco ítems tocarían la dimensión
de hiperactividad/impulsividad. Comprobarlo mediante un Análisis
Factorial.

``` r
library(readxl)
datos<-read_excel("adhd.xls")
head(datos)
```

    ## # A tibble: 6 × 10
    ##   instruct effort organize forget attention    go talks fidgets turns  runs
    ##      <dbl>  <dbl>    <dbl>  <dbl>     <dbl> <dbl> <dbl>   <dbl> <dbl> <dbl>
    ## 1        1      1        2      3         1     3     3       3     3     1
    ## 2        0      2        1      2         2     1     0       0     1     0
    ## 3        0      0        1      0         0     2     3       1     1     0
    ## 4        0      0        0      1         1     1     1       0     0     2
    ## 5        3      1        1      3         1     1     1       1     1     1
    ## 6        0      0        0      1         0     1     1       1     0     0

``` r
summary(datos)
```

    ##     instruct         effort        organize         forget       attention    
    ##  Min.   :0.000   Min.   :0.00   Min.   :0.000   Min.   :0.00   Min.   :0.000  
    ##  1st Qu.:0.000   1st Qu.:0.00   1st Qu.:0.000   1st Qu.:0.00   1st Qu.:0.000  
    ##  Median :0.000   Median :1.00   Median :0.000   Median :1.00   Median :0.000  
    ##  Mean   :0.472   Mean   :0.73   Mean   :0.542   Mean   :0.83   Mean   :0.652  
    ##  3rd Qu.:1.000   3rd Qu.:1.00   3rd Qu.:1.000   3rd Qu.:1.00   3rd Qu.:1.000  
    ##  Max.   :3.000   Max.   :3.00   Max.   :3.000   Max.   :3.00   Max.   :3.000  
    ##        go           talks          fidgets          turns            runs      
    ##  Min.   :0.00   Min.   :0.000   Min.   :0.000   Min.   :0.000   Min.   :0.000  
    ##  1st Qu.:0.00   1st Qu.:0.000   1st Qu.:0.000   1st Qu.:0.000   1st Qu.:0.000  
    ##  Median :1.00   Median :1.000   Median :1.000   Median :0.000   Median :0.000  
    ##  Mean   :0.83   Mean   :0.996   Mean   :0.874   Mean   :0.432   Mean   :0.424  
    ##  3rd Qu.:1.00   3rd Qu.:1.000   3rd Qu.:2.000   3rd Qu.:1.000   3rd Qu.:1.000  
    ##  Max.   :3.00   Max.   :3.000   Max.   :3.000   Max.   :3.000   Max.   :3.000

``` r
nrow(datos)
```

    ## [1] 500

Como primera hipótesis contrastaremos la normalidad tanto univariante
como multivariante.

``` r
library(mvnormtest)
library(nortest)
library(MVN)

lapply(datos,lillie.test) #la muestra es grande
```

    ## $instruct
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.37356, p-value < 2.2e-16
    ## 
    ## 
    ## $effort
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.28882, p-value < 2.2e-16
    ## 
    ## 
    ## $organize
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.3539, p-value < 2.2e-16
    ## 
    ## 
    ## $forget
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.24492, p-value < 2.2e-16
    ## 
    ## 
    ## $attention
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.31671, p-value < 2.2e-16
    ## 
    ## 
    ## $go
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.2857, p-value < 2.2e-16
    ## 
    ## 
    ## $talks
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.25826, p-value < 2.2e-16
    ## 
    ## 
    ## $fidgets
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.2778, p-value < 2.2e-16
    ## 
    ## 
    ## $turns
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.40198, p-value < 2.2e-16
    ## 
    ## 
    ## $runs
    ## 
    ##  Lilliefors (Kolmogorov-Smirnov) normality test
    ## 
    ## data:  X[[i]]
    ## D = 0.39718, p-value < 2.2e-16

Todos los pvalores son menores que 0.05, esto indica que las variables
no siguen una distribución normal.

``` r
mvn(datos,univariate_test = "Lillie")
```

    ## $multivariate_normality
    ##            Test Statistic p.value     Method          MVN
    ## 1 Henze-Zirkler     8.197  <0.001 asymptotic ✗ Not normal
    ## 
    ## $univariate_normality
    ##               Test  Variable Statistic p.value    Normality
    ## 1  Lilliefors (KS)  instruct     0.374  <0.001 ✗ Not normal
    ## 2  Lilliefors (KS)    effort     0.289  <0.001 ✗ Not normal
    ## 3  Lilliefors (KS)  organize     0.354  <0.001 ✗ Not normal
    ## 4  Lilliefors (KS)    forget     0.245  <0.001 ✗ Not normal
    ## 5  Lilliefors (KS) attention     0.317  <0.001 ✗ Not normal
    ## 6  Lilliefors (KS)        go     0.286  <0.001 ✗ Not normal
    ## 7  Lilliefors (KS)     talks     0.258  <0.001 ✗ Not normal
    ## 8  Lilliefors (KS)   fidgets     0.278  <0.001 ✗ Not normal
    ## 9  Lilliefors (KS)     turns     0.402  <0.001 ✗ Not normal
    ## 10 Lilliefors (KS)      runs     0.397  <0.001 ✗ Not normal
    ## 
    ## $descriptives
    ##     Variable   n  Mean Std.Dev Median Min Max 25th 75th  Skew Kurtosis
    ## 1   instruct 500 0.472   0.728      0   0   3    0    1 1.749    6.068
    ## 2     effort 500 0.730   0.857      1   0   3    0    1 1.044    3.371
    ## 3   organize 500 0.542   0.768      0   0   3    0    1 1.441    4.662
    ## 4     forget 500 0.830   0.859      1   0   3    0    1 0.864    3.094
    ## 5  attention 500 0.652   0.834      0   0   3    0    1 1.222    3.847
    ## 6         go 500 0.830   0.987      1   0   3    0    1 0.970    2.815
    ## 7      talks 500 0.996   0.920      1   0   3    0    1 0.704    2.713
    ## 8    fidgets 500 0.874   0.980      1   0   3    0    2 0.804    2.500
    ## 9      turns 500 0.432   0.734      0   0   3    0    1 1.866    6.211
    ## 10      runs 500 0.424   0.688      0   0   3    0    1 1.772    6.130
    ## 
    ## $data
    ## # A tibble: 500 × 10
    ##    instruct effort organize forget attention    go talks fidgets turns  runs
    ##       <dbl>  <dbl>    <dbl>  <dbl>     <dbl> <dbl> <dbl>   <dbl> <dbl> <dbl>
    ##  1        1      1        2      3         1     3     3       3     3     1
    ##  2        0      2        1      2         2     1     0       0     1     0
    ##  3        0      0        1      0         0     2     3       1     1     0
    ##  4        0      0        0      1         1     1     1       0     0     2
    ##  5        3      1        1      3         1     1     1       1     1     1
    ##  6        0      0        0      1         0     1     1       1     0     0
    ##  7        0      0        1      1         0     0     1       0     0     1
    ##  8        1      2        1      2         1     1     1       2     1     1
    ##  9        0      0        0      0         0     0     0       0     0     0
    ## 10        0      0        0      0         0     0     0       0     0     0
    ## # ℹ 490 more rows
    ## 
    ## $subset
    ## NULL
    ## 
    ## $outlierMethod
    ## [1] "none"
    ## 
    ## attr(,"class")
    ## [1] "mvn"

No se da la normalidad ni marginal ni parcial.

Ahora vamos a analzar la correlación entre variables.

``` r
R2<-cor(datos,method="pearson")
R2
```

    ##            instruct    effort  organize    forget attention        go     talks
    ## instruct  1.0000000 0.5963354 0.6096933 0.4903230 0.5742781 0.3487077 0.3529574
    ## effort    0.5963354 1.0000000 0.5548166 0.5034708 0.5941079 0.3718841 0.3317101
    ## organize  0.6096933 0.5548166 1.0000000 0.5287068 0.5390136 0.3570544 0.3777574
    ## forget    0.4903230 0.5034708 0.5287068 1.0000000 0.4706527 0.4003924 0.3287802
    ## attention 0.5742781 0.5941079 0.5390136 0.4706527 1.0000000 0.5093420 0.4003653
    ## go        0.3487077 0.3718841 0.3570544 0.4003924 0.5093420 1.0000000 0.5995285
    ## talks     0.3529574 0.3317101 0.3777574 0.3287802 0.4003653 0.5995285 1.0000000
    ## fidgets   0.3306830 0.3269086 0.3094194 0.3767120 0.4904043 0.6675553 0.4331368
    ## turns     0.4164713 0.3993279 0.4550726 0.3804472 0.4783913 0.4915282 0.5044581
    ## runs      0.3998172 0.3747258 0.4026050 0.3594699 0.5019754 0.5429870 0.4367062
    ##             fidgets     turns      runs
    ## instruct  0.3306830 0.4164713 0.3998172
    ## effort    0.3269086 0.3993279 0.3747258
    ## organize  0.3094194 0.4550726 0.4026050
    ## forget    0.3767120 0.3804472 0.3594699
    ## attention 0.4904043 0.4783913 0.5019754
    ## go        0.6675553 0.4915282 0.5429870
    ## talks     0.4331368 0.5044581 0.4367062
    ## fidgets   1.0000000 0.4298426 0.4837987
    ## turns     0.4298426 1.0000000 0.4502888
    ## runs      0.4837987 0.4502888 1.0000000

En general, las correlaciones son positivas y de baja a moderada
intensidad. La mayoría de los valores están entre 0.3 y 0.6, lo que
sugiere que las variables tienen cierta relación, pero no muy fuerte.
Las correlaciones entre ítems de diferentes grupos tienden a ser más
bajas, por ejemplo: effort y talks con un 0.33.

Veamos mediante métodos gráficos.

``` r
library(corrplot)
corrplot(R2,sig.level=0.05,typ="lower")
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-45-1.png)<!-- -->

``` r
library(ggcorrplot)

ggcorrplot(R2,type="lower",hc.order = T)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-45-2.png)<!-- -->

Ahora calculamos el determinante de la matriz de correlaciones:

``` r
det(R2)
```

    ## [1] 0.0100825

Es un valor cercano a 0, vamos a suponer que la matriz es significativa.
Para contrastarlo de forma efectiva realizaremos el test de esfericidad
de Bartlett.

``` r
library(psych)
cortest.bartlett(R2,n=nrow(datos))
```

    ## $chisq
    ## [1] 2274.726
    ## 
    ## $p.value
    ## [1] 0
    ## 
    ## $df
    ## [1] 45

Como el pvalor es menor de 0.05 podemos rechazar la hipótesis nula y por
tanto existe la correlación entre las variables.

Como prueba previa se debe calcular el estadístico de Kayser-Meyer-Olkin

``` r
library(psych)
KMO(datos)
```

    ## Kaiser-Meyer-Olkin factor adequacy
    ## Call: KMO(r = datos)
    ## Overall MSA =  0.91
    ## MSA for each item = 
    ##  instruct    effort  organize    forget attention        go     talks   fidgets 
    ##      0.91      0.91      0.91      0.94      0.93      0.85      0.90      0.88 
    ##     turns      runs 
    ##      0.95      0.95

El valor del estadísitico global es 0.91 y los parciales son todos
mayores que 0.8 por lo que la adecuación de la muestra será bastante
buena al análisis factorial.

Determinación del número de factores a extraer: Calculamos los
autovalores de la matriz de correlaciones

``` r
eigen(R2)$values
```

    ##  [1] 5.0675342 1.2212530 0.6664703 0.5878006 0.5186203 0.4970272 0.4290606
    ##  [8] 0.3735682 0.3556385 0.2830271

Hay 2 valores mayores que la unidad, por lo que nos quedaremos con 2
factores como primera decisión.

Ahora estudiamos el porcentaje de varianza de esos 2 factores:

``` r
eigen(R2)$values/nrow(R2)*100
```

    ##  [1] 50.675342 12.212530  6.664703  5.878006  5.186203  4.970272  4.290606
    ##  [8]  3.735682  3.556385  2.830271

y de forma acumulada

``` r
cumsum(eigen(R2)$values/nrow(R2)*100)
```

    ##  [1]  50.67534  62.88787  69.55257  75.43058  80.61678  85.58706  89.87766
    ##  [8]  93.61334  97.16973 100.00000

Con los 2 primer factores se explica el 62.88% y los siguientes van
aportando cada vez menos.

Si realizaramos otros métodos para determinar el número de factores
tenemos:

``` r
scree(R2, pc=T)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-52-1.png)<!-- -->

``` r
fa.parallel(R2,n.obs=nrow(datos),fa="fa",fm="ml")
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-52-2.png)<!-- -->

    ## Parallel analysis suggests that the number of factors =  2  and the number of components =  NA

``` r
library(psych)
library(nFactors)
ac2<-parallel(subject=nrow(datos),var=ncol(datos),rep=1000,cent=.05)
nS2 <- nScree(x=eigen(R2)$values, aparallel=ac2$eigen$qevpea)
plotnScree(nS2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-52-3.png)<!-- -->

Por lo tanto, seguimos con la elección de 2 factores.

``` r
facCP2<-prcomp(datos,scale.=TRUE,tol=NULL)
summary(facCP2)
```

    ## Importance of components:
    ##                           PC1    PC2     PC3     PC4     PC5    PC6     PC7
    ## Standard deviation     2.2511 1.1051 0.81638 0.76668 0.72015 0.7050 0.65503
    ## Proportion of Variance 0.5068 0.1221 0.06665 0.05878 0.05186 0.0497 0.04291
    ## Cumulative Proportion  0.5068 0.6289 0.69553 0.75431 0.80617 0.8559 0.89878
    ##                            PC8     PC9   PC10
    ## Standard deviation     0.61120 0.59635 0.5320
    ## Proportion of Variance 0.03736 0.03556 0.0283
    ## Cumulative Proportion  0.93613 0.97170 1.0000

Ahora tenemos que obtener las cargas factoriales, multiplicando cada
columna por la raíz cuadrada del autovalor correspondiente.

``` r
cargasCP2<-matrix(0,10,2)  #pongo 2 porque he elegido extraer 2 factores

for (i in 1:2) cargasCP2[,i]<-facCP2$rotation[,i]*facCP2$sdev[i]
cargasCP2
```

    ##             [,1]       [,2]
    ##  [1,] -0.7229424 -0.4192438
    ##  [2,] -0.7134874 -0.4091146
    ##  [3,] -0.7241903 -0.3937273
    ##  [4,] -0.6776535 -0.2736147
    ##  [5,] -0.7892062 -0.1281712
    ##  [6,] -0.7431442  0.4727138
    ##  [7,] -0.6640864  0.3672874
    ##  [8,] -0.6786187  0.4376551
    ##  [9,] -0.7020750  0.1495005
    ## [10,] -0.6946979  0.2440249

De manera gráfica:

``` r
fa.diagram(cargasCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-55-1.png)<!-- -->

Todas las variables están conectadas fuertemente a F1 y F2 no tiene
ninguna conexión.

Podemos seguir con las comunalidades.

``` r
comunalidadCP<-matrix(0,10,2)
for (i in 1:10)
{for (j in 1:2)
{comunalidadCP[i,1]=comunalidadCP[i,1]+cargasCP2[i,j]^2
comunalidadCP[i,2]=1-comunalidadCP[i,1]}}
comunalidadCP
```

    ##            [,1]      [,2]
    ##  [1,] 0.6984111 0.3015889
    ##  [2,] 0.6764391 0.3235609
    ##  [3,] 0.6794728 0.3205272
    ##  [4,] 0.5340793 0.4659207
    ##  [5,] 0.6392743 0.3607257
    ##  [6,] 0.7757216 0.2242784
    ##  [7,] 0.5759108 0.4240892
    ##  [8,] 0.6520652 0.3479348
    ##  [9,] 0.5152597 0.4847403
    ## [10,] 0.5421533 0.4578467

Vemos como las variables están explicadas entre 50% y 70% frente a un
25%-50% que se deja sin explicar. La variable que deja sin explicar un
mayor porcentaje es la variable 9 mientras que la 6 es la que mejor
explicada está dejando un 22% sin explicar.

Representaciones gráficas

``` r
biplot(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-57-1.png)<!-- -->

``` r
library(factoextra)
fviz_pca_biplot(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-57-2.png)<!-- -->

``` r
fviz_pca_var(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-57-3.png)<!-- -->

``` r
#No se pueden apreciar bien porque la muestra es grande
```

No tiene sentido hacer las representaciones parcial en este caso porque
solo tenemos 2 factores.

Seguimos con las rotaciones

``` r
rotacionCP<-varimax(cargasCP2,normalize=T)$loadings
print(rotacionCP,cutoff=0.3)
```

    ## 
    ## Loadings:
    ##       [,1]   [,2]  
    ##  [1,] -0.811       
    ##  [2,] -0.797       
    ##  [3,] -0.794       
    ##  [4,] -0.677       
    ##  [5,] -0.656  0.458
    ##  [6,]         0.857
    ##  [7,]         0.726
    ##  [8,]         0.787
    ##  [9,] -0.400  0.596
    ## [10,] -0.329  0.659
    ## 
    ##                 [,1]  [,2]
    ## SS loadings    3.202 3.086
    ## Proportion Var 0.320 0.309
    ## Cumulative Var 0.320 0.629

Las variables V1, V3, V5 y V6 están claramente agrupadas en el Factor 1
y las variables V2, V4, V7 y V8 se agrupan en el factor 2. Las variables
del factor uno están bien correladas y negativas, mientras que las del
factor 2 están correladas positivamente. Finalmente proporcionan un
62.9% de la varianza, que es un buen porcentaje.

Graficamente:

``` r
fa.diagram(rotacionCP)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-59-1.png)<!-- -->

Sobre estos ejes rotados podemos ver como se posicionan las variables o
una ampliación del gráfico anterior:

``` r
plot(rotacionCP[,1],rotacionCP[,2])
text(rotacionCP[,1],rotacionCP[,2],labels=names(datos),cex=.7)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-60-1.png)<!-- -->

``` r
fe <- fa.extend(cor(datos), 2,1:8,8)
```

    ## Warning in cor.smooth(r): Matrix was not positive definite, smoothing was done

``` r
extension.diagram(fe)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-60-2.png)<!-- -->

Medidas de consistencia Tomaremos para cada grupo de variables la medida
del 𝛼 de Cronbach.

``` r
library(psych)

#Creamos subconjuntos según los factores
datos
```

    ## # A tibble: 500 × 10
    ##    instruct effort organize forget attention    go talks fidgets turns  runs
    ##       <dbl>  <dbl>    <dbl>  <dbl>     <dbl> <dbl> <dbl>   <dbl> <dbl> <dbl>
    ##  1        1      1        2      3         1     3     3       3     3     1
    ##  2        0      2        1      2         2     1     0       0     1     0
    ##  3        0      0        1      0         0     2     3       1     1     0
    ##  4        0      0        0      1         1     1     1       0     0     2
    ##  5        3      1        1      3         1     1     1       1     1     1
    ##  6        0      0        0      1         0     1     1       1     0     0
    ##  7        0      0        1      1         0     0     1       0     0     1
    ##  8        1      2        1      2         1     1     1       2     1     1
    ##  9        0      0        0      0         0     0     0       0     0     0
    ## 10        0      0        0      0         0     0     0       0     0     0
    ## # ℹ 490 more rows

``` r
datos1 <- datos[, c("instruct", "effort", "organize", "forget", "attention")]
datos2 <- datos[, c("go", "talks", "fidgets","turns","runs")]

# Calculamos alfa de Cronbach para cada grupo
alpha(datos1, check.keys = TRUE)
```

    ## 
    ## Reliability analysis   
    ## Call: alpha(x = datos1, check.keys = TRUE)
    ## 
    ##   raw_alpha std.alpha G6(smc) average_r S/N  ase mean   sd median_r
    ##       0.86      0.86    0.83      0.55   6 0.01 0.65 0.65     0.55
    ## 
    ##     95% confidence boundaries 
    ##          lower alpha upper
    ## Feldt     0.83  0.86  0.87
    ## Duhachek  0.84  0.86  0.88
    ## 
    ##  Reliability if an item is dropped:
    ##           raw_alpha std.alpha G6(smc) average_r S/N alpha se   var.r med.r
    ## instruct       0.82      0.82    0.78      0.53 4.5    0.013 0.00180  0.53
    ## effort         0.82      0.82    0.78      0.54 4.6    0.013 0.00266  0.53
    ## organize       0.82      0.82    0.78      0.54 4.7    0.013 0.00317  0.54
    ## forget         0.84      0.85    0.81      0.58 5.5    0.011 0.00073  0.58
    ## attention      0.83      0.83    0.79      0.55 4.8    0.013 0.00237  0.54
    ## 
    ##  Item statistics 
    ##             n raw.r std.r r.cor r.drop mean   sd
    ## instruct  500  0.81  0.82  0.76   0.70 0.47 0.73
    ## effort    500  0.82  0.81  0.75   0.70 0.73 0.86
    ## organize  500  0.80  0.81  0.75   0.69 0.54 0.77
    ## forget    500  0.76  0.75  0.65   0.60 0.83 0.86
    ## attention 500  0.80  0.80  0.73   0.67 0.65 0.83
    ## 
    ## Non missing response frequency for each item
    ##              0    1    2    3 miss
    ## instruct  0.63 0.30 0.03 0.04    0
    ## effort    0.49 0.35 0.11 0.05    0
    ## organize  0.59 0.30 0.07 0.03    0
    ## forget    0.41 0.40 0.13 0.06    0
    ## attention 0.53 0.33 0.09 0.05    0

``` r
alpha(datos2, check.keys = TRUE)
```

    ## 
    ## Reliability analysis   
    ## Call: alpha(x = datos2, check.keys = TRUE)
    ## 
    ##   raw_alpha std.alpha G6(smc) average_r S/N   ase mean   sd median_r
    ##       0.83      0.84    0.81       0.5 5.1 0.011 0.71 0.67     0.49
    ## 
    ##     95% confidence boundaries 
    ##          lower alpha upper
    ## Feldt     0.81  0.83  0.85
    ## Duhachek  0.81  0.83  0.85
    ## 
    ##  Reliability if an item is dropped:
    ##         raw_alpha std.alpha G6(smc) average_r S/N alpha se   var.r med.r
    ## go           0.76      0.77    0.72      0.46 3.4    0.017 0.00095  0.44
    ## talks        0.80      0.81    0.77      0.51 4.2    0.013 0.00738  0.49
    ## fidgets      0.80      0.80    0.76      0.50 4.1    0.014 0.00364  0.50
    ## turns        0.81      0.82    0.78      0.53 4.5    0.013 0.00882  0.51
    ## runs         0.81      0.81    0.78      0.52 4.4    0.013 0.00896  0.50
    ## 
    ##  Item statistics 
    ##           n raw.r std.r r.cor r.drop mean   sd
    ## go      500  0.87  0.85  0.83   0.76 0.83 0.99
    ## talks   500  0.77  0.77  0.68   0.62 1.00 0.92
    ## fidgets 500  0.80  0.78  0.71   0.64 0.87 0.98
    ## turns   500  0.72  0.74  0.64   0.58 0.43 0.73
    ## runs    500  0.72  0.75  0.65   0.60 0.42 0.69
    ## 
    ## Non missing response frequency for each item
    ##            0    1    2    3 miss
    ## go      0.49 0.30 0.12 0.10    0
    ## talks   0.33 0.43 0.15 0.09    0
    ## fidgets 0.46 0.28 0.17 0.09    0
    ## turns   0.68 0.24 0.04 0.03    0
    ## runs    0.67 0.27 0.04 0.02    0

``` r
#Calculamos el estadístico que nos interesa en nuestro estudio 


alpha(datos1,check.keys=TRUE)$total[1]
```

    ##  raw_alpha
    ##  0.8551184

``` r
alpha(datos2,check.keys=TRUE)$total[1]
```

    ##  raw_alpha
    ##  0.8327616

Ambos estadísticos son valores mayores que 0.8. Concretamente 0.8551184
para el primer grupo y 0.8327616 para el segundo, lo que indica que los
grupos son consistentes.

Puntuaciones factoriales.

``` r
facCP2$x[,1:2]
```

    ##                 PC1          PC2
    ##   [1,] -5.222267955  1.440092333
    ##   [2,] -0.949200353 -1.710624470
    ##   [3,] -0.273116616  1.929054800
    ##   [4,]  0.186824815  0.863496043
    ##   [5,] -2.909667977 -1.904083613
    ##   [6,]  1.196561694  0.764651110
    ##   [7,]  0.970889198 -0.215786109
    ##   [8,] -2.354831300 -0.601801102
    ##   [9,]  2.509618002 -0.146044563
    ##  [10,]  2.509618002 -0.146044563
    ##  [11,]  1.734319283 -0.249781806
    ##  [12,]  1.432644747 -0.494022022
    ##  [13,]  1.064558747  0.077624671
    ##  [14,] -0.882533646 -0.326464299
    ##  [15,]  1.069456279 -1.586123191
    ##  [16,]  2.509618002 -0.146044563
    ##  [17,]  1.111332906  1.416538208
    ##  [18,]  0.766427256 -1.847947151
    ##  [19,] -2.757500860 -0.459138794
    ##  [20,] -2.575170038  2.139389623
    ##  [21,]  1.868032724  0.576777468
    ##  [22,] -2.533442476  1.578909164
    ##  [23,] -0.236465343 -1.444344559
    ##  [24,]  1.321166016  0.072310875
    ##  [25,]  0.183678048 -1.305351582
    ##  [26,] -0.632486018  0.922711498
    ##  [27,]  0.621824919 -1.446934222
    ##  [28,] -3.849634483  1.138891085
    ##  [29,] -1.756504871  2.813526101
    ##  [30,] -1.647875410  0.075461111
    ##  [31,] -1.019415103 -0.690138020
    ##  [32,] -0.556165228  1.392508460
    ##  [33,] -0.349683985  0.918916932
    ##  [34,] -0.338604859  1.963560160
    ##  [35,]  0.630576884  0.865835748
    ##  [36,]  2.188825363  0.215366453
    ##  [37,]  0.991628962 -1.014991892
    ##  [38,]  1.398877929 -0.355568855
    ##  [39,]  0.678797068 -1.075608169
    ##  [40,] -0.264952530 -0.984338568
    ##  [41,]  1.249187829 -0.563023495
    ##  [42,]  2.509618002 -0.146044563
    ##  [43,]  1.455217958 -0.432890351
    ##  [44,] -4.015858512  1.384404022
    ##  [45,]  1.432527117  0.940567582
    ##  [46,]  1.530880877  0.331457585
    ##  [47,]  2.509618002 -0.146044563
    ##  [48,] -6.463582250  1.708800204
    ##  [49,] -6.318230614  1.081310374
    ##  [50,] -2.680923044  1.537917386
    ##  [51,] -2.447118778  1.418560542
    ##  [52,]  0.198297345  1.098307912
    ##  [53,]  1.327666187 -0.444596395
    ##  [54,]  1.343660071  0.260733216
    ##  [55,] -0.120842852  1.267684159
    ##  [56,]  1.854506180  0.648559978
    ##  [57,]  1.838548544 -0.072730531
    ##  [58,] -3.061200305 -0.751051870
    ##  [59,]  0.624693833 -0.784381711
    ##  [60,]  0.170033874  0.201020532
    ##  [61,] -0.440305322 -0.748545558
    ##  [62,]  0.138848878 -0.127642245
    ##  [63,]  1.440141910  0.098584699
    ##  [64,] -0.888534327 -0.542092155
    ##  [65,]  0.764621276 -0.503421666
    ##  [66,] -0.109146607  0.145202658
    ##  [67,] -2.689883006  2.141768722
    ##  [68,]  1.740312415 -0.898210138
    ##  [69,] -2.022793153  3.528616201
    ##  [70,]  1.098207935  1.373761108
    ##  [71,]  0.747931116  1.085664123
    ##  [72,]  2.509618002 -0.146044563
    ##  [73,]  0.286391115 -0.688665083
    ##  [74,]  1.468744502 -0.504672861
    ##  [75,]  0.986846834  0.505504400
    ##  [76,]  1.740312415 -0.898210138
    ##  [77,] -0.810226995  0.254101716
    ##  [78,] -2.297477053  1.754825636
    ##  [79,]  1.517755905  0.288680484
    ##  [80,] -3.311244784  0.714020698
    ##  [81,] -1.217679303  2.086044756
    ##  [82,]  0.378011669  0.796973363
    ##  [83,] -6.569200479  0.445522092
    ##  [84,] -3.450228630  0.785751811
    ##  [85,] -4.701123858  4.028502869
    ##  [86,]  0.551958347 -1.297830215
    ##  [87,]  0.308260501  0.802825800
    ##  [88,] -2.640139078  0.624745769
    ##  [89,]  1.484702137  0.216617648
    ##  [90,]  0.492438469  0.765902306
    ##  [91,]  1.881157695  0.619554569
    ##  [92,] -0.020144705  0.714881665
    ##  [93,]  1.273776273 -0.914597022
    ##  [94,]  0.595173405 -1.417928813
    ##  [95,]  1.868032724  0.576777468
    ##  [96,]  0.427138477  1.447075139
    ##  [97,]  0.466704791  2.031712376
    ##  [98,]  2.509618002 -0.146044563
    ##  [99,]  1.546838513  1.052748094
    ## [100,]  0.181946306  1.186848762
    ## [101,]  1.121816612  1.237107835
    ## [102,] -0.461045086  0.050660225
    ## [103,]  2.159341183 -0.434141547
    ## [104,] -1.322204262 -0.609302623
    ## [105,]  0.928377965 -1.526046724
    ## [106,]  1.481869473 -0.461895760
    ## [107,] -3.220467413 -1.052970842
    ## [108,] -0.682888545  1.027034844
    ## [109,] -0.557777184  0.466215671
    ## [110,]  0.240035302 -0.058238833
    ## [111,]  0.450747155  1.310421867
    ## [112,] -2.378945473  2.454357946
    ## [113,] -1.766969554  1.652561331
    ## [114,] -0.838052574 -0.081140679
    ## [115,]  0.859626014 -1.702018332
    ## [116,] -2.235641395 -0.812973308
    ## [117,] -6.397270397 -3.174557501
    ## [118,]  1.719670568 -0.716979870
    ## [119,] -1.243377726 -1.362257966
    ## [120,] -1.126315048  0.847064660
    ## [121,] -1.107910445  1.211394585
    ## [122,] -0.699960803  0.630819948
    ## [123,]  0.260772841  0.433893418
    ## [124,]  1.854506180  0.648559978
    ## [125,]  0.274380766 -1.056517797
    ## [126,]  1.362778175 -0.344918015
    ## [127,] -2.031909821  1.145660504
    ## [128,] -1.988187724  1.157082969
    ## [129,]  1.726668241  0.608161976
    ## [130,]  1.530880877  0.331457585
    ## [131,]  0.258423130 -1.777808307
    ## [132,]  1.504229362  0.360462994
    ## [133,]  2.509618002 -0.146044563
    ## [134,]  0.615928169  0.398637684
    ## [135,]  0.715278920  0.899041677
    ## [136,]  1.085200594 -0.103605597
    ## [137,]  1.641958655 -0.289100141
    ## [138,] -1.206895874  0.612391879
    ## [139,] -1.270341170 -0.477831012
    ## [140,] -1.336378705  1.628084833
    ## [141,]  1.768681972  0.076373475
    ## [142,] -3.515910721 -0.518376041
    ## [143,] -4.144906765  0.995719114
    ## [144,] -1.151151264 -0.689003218
    ## [145,] -1.430948865  1.422303637
    ## [146,]  1.461014304  0.480561592
    ## [147,] -0.375300033  0.750137399
    ## [148,]  0.545831049 -0.015465470
    ## [149,]  1.105858976  0.515817326
    ## [150,]  1.405875602  0.969572991
    ## [151,]  1.747809578 -0.305603418
    ## [152,] -1.272979536 -0.577176362
    ## [153,] -0.116761400  0.987185541
    ## [154,]  1.805494776 -0.144793367
    ## [155,] -0.718384880  2.366350320
    ## [156,]  0.985732211  0.830580014
    ## [157,]  2.509618002 -0.146044563
    ## [158,]  2.509618002 -0.146044563
    ## [159,]  2.509618002 -0.146044563
    ## [160,] -5.295519705 -0.424720443
    ## [161,]  1.854506180  0.648559978
    ## [162,] -0.501523860 -0.347871342
    ## [163,] -0.447547242  0.858894801
    ## [164,]  2.509618002 -0.146044563
    ## [165,]  2.509618002 -0.146044563
    ## [166,]  0.998244537 -1.675150731
    ## [167,]  0.381995205  1.134450260
    ## [168,]  0.163915633  2.112547774
    ## [169,]  1.805494776 -0.144793367
    ## [170,]  2.509618002 -0.146044563
    ## [171,] -1.190583412 -1.907576868
    ## [172,] -4.754621362 -1.949481011
    ## [173,]  0.800622401  1.713078462
    ## [174,]  0.427256108  0.012485535
    ## [175,] -0.844803005  0.689173520
    ## [176,] -0.726612318  0.659825357
    ## [177,] -0.264856769  0.381589445
    ## [178,]  2.159341183 -0.434141547
    ## [179,]  1.348521356 -1.387053747
    ## [180,] -1.666523203  3.168284853
    ## [181,]  0.643694306  0.044556661
    ## [182,] -0.400435353  0.339507584
    ## [183,] -0.894527459  0.106336177
    ## [184,] -2.516531748 -1.177108457
    ## [185,]  1.086331752  0.371971980
    ## [186,] -0.244332552  1.634948781
    ## [187,] -0.554826889 -0.289860524
    ## [188,]  2.201950334  0.258143554
    ## [189,]  2.139813959 -0.577986893
    ## [190,]  2.509618002 -0.146044563
    ## [191,]  1.698798174 -1.098956763
    ## [192,]  0.469747628  2.139360239
    ## [193,]  0.116018851  0.994118815
    ## [194,] -0.948239610 -0.585149582
    ## [195,]  1.851673516 -0.029953430
    ## [196,] -1.598864006  0.868814456
    ## [197,]  1.105858976  0.515817326
    ## [198,] -1.878078239 -1.453005833
    ## [199,]  1.481869473 -0.461895760
    ## [200,]  2.089474611 -0.285037540
    ## [201,] -8.650207498 -0.277663603
    ## [202,] -0.246949049 -1.264914186
    ## [203,]  2.188825363  0.215366453
    ## [204,]  1.769796594 -0.248702138
    ## [205,]  1.769796594 -0.248702138
    ## [206,]  2.509618002 -0.146044563
    ## [207,]  1.431530125 -0.168946408
    ## [208,] -3.052153638  2.286472215
    ## [209,]  2.509618002 -0.146044563
    ## [210,] -0.510056490 -0.742693120
    ## [211,] -0.958069948 -2.588804837
    ## [212,]  0.554976416  1.487473141
    ## [213,]  1.838548544 -0.072730531
    ## [214,] -0.186361186  1.824450790
    ## [215,]  2.188825363  0.215366453
    ## [216,]  1.881157695  0.619554569
    ## [217,]  0.826757651  0.332708780
    ## [218,]  2.139813959 -0.577986893
    ## [219,]  2.509618002 -0.146044563
    ## [220,]  1.124977079 -0.089833905
    ## [221,]  1.104941140 -0.720987335
    ## [222,]  0.616045799 -1.035951920
    ## [223,] -5.876249612 -1.987877443
    ## [224,] -7.201187570 -2.061490216
    ## [225,] -1.752104671 -0.101590163
    ## [226,] -0.535307214 -1.010071367
    ## [227,]  0.314780385 -0.530695559
    ## [228,]  1.504229362  0.360462994
    ## [229,] -3.936693780 -1.970072757
    ## [230,]  2.188825363  0.215366453
    ## [231,]  2.509618002 -0.146044563
    ## [232,]  2.201950334  0.258143554
    ## [233,] -0.827181623 -1.576702783
    ## [234,]  0.221208753 -1.442081853
    ## [235,] -1.228846642  0.539529702
    ## [236,] -3.431201134  0.378886075
    ## [237,]  1.049715733 -0.968741452
    ## [238,]  0.468750636  1.029846249
    ## [239,]  2.509618002 -0.146044563
    ## [240,]  2.509618002 -0.146044563
    ## [241,]  0.879153239 -1.558172986
    ## [242,]  1.426651615  0.154406311
    ## [243,]  1.739197792 -0.573134524
    ## [244,] -0.420778097 -0.604700212
    ## [245,]  2.159341183 -0.434141547
    ## [246,]  2.509618002 -0.146044563
    ## [247,]  1.348521356 -1.387053747
    ## [248,] -2.001937984  2.586158849
    ## [249,] -5.117152776  0.327151495
    ## [250,]  1.447487761  0.552344101
    ## [251,]  1.530880877  0.331457585
    ## [252,] -1.515659141  0.001260467
    ## [253,]  0.031199184  2.395502490
    ## [254,] -2.528328776 -2.306188255
    ## [255,]  0.670836323 -0.653580877
    ## [256,] -4.781555205  1.288861859
    ## [257,]  0.068334405  2.187066708
    ## [258,] -0.658914544  0.791782859
    ## [259,] -4.031356177  1.134792829
    ## [260,]  1.838548544 -0.072730531
    ## [261,]  1.295763290 -0.857695743
    ## [262,]  2.509618002 -0.146044563
    ## [263,]  2.509618002 -0.146044563
    ## [264,] -3.947334874 -0.435084545
    ## [265,]  2.188825363  0.215366453
    ## [266,] -0.236465343 -1.444344559
    ## [267,]  0.080245843 -1.525256956
    ## [268,] -3.994048027 -4.326699495
    ## [269,] -0.683085331  2.588915119
    ## [270,]  0.771745566 -0.676272421
    ## [271,]  0.552367468 -0.548333638
    ## [272,]  2.509618002 -0.146044563
    ## [273,]  0.698919712  0.292310778
    ## [274,]  0.650194476 -0.472350609
    ## [275,]  1.838548544 -0.072730531
    ## [276,] -2.040651298 -3.203566765
    ## [277,] -2.467307023 -1.144982196
    ## [278,] -2.327770664  0.118690066
    ## [279,]  1.177034470  0.620805764
    ## [280,]  2.188825363  0.215366453
    ## [281,] -1.200858944  0.812058837
    ## [282,]  1.434362789  0.509567001
    ## [283,]  0.991628962 -1.014991892
    ## [284,]  1.007505216  1.124927323
    ## [285,] -6.169698935  0.765745338
    ## [286,] -2.442701353 -0.172121477
    ## [287,] -2.373336758  2.552357975
    ## [288,] -2.008018815 -2.200330229
    ## [289,] -0.148712920 -0.439434580
    ## [290,] -0.560011491 -1.888737623
    ## [291,] -2.096388358 -1.038115479
    ## [292,]  2.060987424  0.174968451
    ## [293,]  1.084085971  0.221470016
    ## [294,] -6.000814839 -2.771620580
    ## [295,]  1.399992551 -0.680644468
    ## [296,] -0.281978662  1.914930622
    ## [297,]  1.838548544 -0.072730531
    ## [298,]  1.530880877  0.331457585
    ## [299,]  2.201950334  0.258143554
    ## [300,]  2.175298819  0.287148963
    ## [301,]  1.789537140 -0.866083877
    ## [302,]  1.719670568 -0.716979870
    ## [303,]  1.407124391  0.010560965
    ## [304,]  1.123862457  0.235241708
    ## [305,] -0.068667832  0.543734225
    ## [306,]  1.091210261  0.048619262
    ## [307,] -0.243962506 -2.036951279
    ## [308,]  0.401735751  0.517068522
    ## [309,] -2.627131737  2.102112474
    ## [310,] -3.406477834 -0.082842811
    ## [311,] -0.762212583 -0.062058929
    ## [312,] -0.119111110 -1.224516184
    ## [313,] -0.435735591 -0.406838270
    ## [314,]  2.509618002 -0.146044563
    ## [315,]  0.921877794 -1.009139455
    ## [316,]  2.509618002 -0.146044563
    ## [317,]  2.509618002 -0.146044563
    ## [318,]  0.931503177  1.861124327
    ## [319,]  0.761457660  1.013881614
    ## [320,] -0.321196798  0.458910942
    ## [321,]  0.406614261  0.193715803
    ## [322,] -2.882506754  0.347761052
    ## [323,] -0.636493639 -1.079474778
    ## [324,]  0.929492587 -1.851122338
    ## [325,]  2.509618002 -0.146044563
    ## [326,]  2.509618002 -0.146044563
    ## [327,] -9.000484316 -0.565760587
    ## [328,] -4.860906173 -0.004818818
    ## [329,] -3.119069915  1.679500026
    ## [330,] -0.823930611  1.071150412
    ## [331,] -1.160503813 -0.033995268
    ## [332,] -2.165892452  0.472512289
    ## [333,]  1.418405154 -0.211723509
    ## [334,]  2.509618002 -0.146044563
    ## [335,]  0.686830208  0.051748735
    ## [336,] -6.942143740 -1.291211674
    ## [337,] -0.331285763 -1.396718827
    ## [338,] -0.747571417 -0.458917052
    ## [339,] -0.419781105  0.504813778
    ## [340,] -0.119111110 -1.224516184
    ## [341,]  0.504470687 -1.666762597
    ## [342,]  1.049715733 -0.968741452
    ## [343,]  0.918378206  1.818347226
    ## [344,]  1.027728717 -1.025642732
    ## [345,]  0.673186034  1.558120849
    ## [346,] -0.018407640  0.378075544
    ## [347,]  2.188825363  0.215366453
    ## [348,]  1.763803462  0.399726194
    ## [349,]  1.348521356 -1.387053747
    ## [350,]  1.127809744  0.588679503
    ## [351,] -2.528444180 -2.162936686
    ## [352,]  1.315172884  0.720739207
    ## [353,]  2.201950334  0.258143554
    ## [354,]  2.509618002 -0.146044563
    ## [355,]  1.851673516 -0.029953430
    ## [356,]  2.509618002 -0.146044563
    ## [357,] -0.893982496 -2.326926541
    ## [358,] -0.456380588 -0.035246463
    ## [359,] -0.836359307 -1.266042089
    ## [360,] -3.822573847  1.859382253
    ## [361,]  2.509618002 -0.146044563
    ## [362,]  0.595209654 -1.433889711
    ## [363,]  2.509618002 -0.146044563
    ## [364,] -0.063885704 -0.976762067
    ## [365,] -5.749028792  0.219645289
    ## [366,]  0.147556425  1.505816875
    ## [367,]  1.698798174 -1.098956763
    ## [368,] -1.540563914  0.153837812
    ## [369,]  0.669837105 -0.471756832
    ## [370,]  1.867631151  0.691337079
    ## [371,] -7.292403332 -0.254874413
    ## [372,] -7.923393432 -1.652372732
    ## [373,]  0.777532926  0.300582519
    ## [374,]  2.509618002 -0.146044563
    ## [375,]  1.809064365 -0.722238531
    ## [376,]  2.509618002 -0.146044563
    ## [377,] -7.813653992 -0.590561473
    ## [378,]  0.488494027 -1.047657964
    ## [379,] -2.512301139  0.665143771
    ## [380,] -0.787347903 -0.472688744
    ## [381,]  0.667302983 -0.092096611
    ## [382,]  0.693409534 -0.592449206
    ## [383,]  1.854506180  0.648559978
    ## [384,]  2.509618002 -0.146044563
    ## [385,]  0.233782205  1.963443767
    ## [386,]  1.196561694  0.764651110
    ## [387,] -2.264128582 -0.352967318
    ## [388,]  1.838548544 -0.072730531
    ## [389,]  1.530880877  0.331457585
    ## [390,]  2.509618002 -0.146044563
    ## [391,]  2.509618002 -0.146044563
    ## [392,]  2.509618002 -0.146044563
    ## [393,]  2.159341183 -0.434141547
    ## [394,]  1.439260322 -1.154180861
    ## [395,] -0.111594234 -1.448523553
    ## [396,] -1.382709750 -0.419144410
    ## [397,]  1.370508372 -1.330152468
    ## [398,]  2.188825363  0.215366453
    ## [399,] -0.971028988  1.575068306
    ## [400,]  1.881157695  0.619554569
    ## [401,]  0.335402519  0.104688262
    ## [402,]  1.720785190 -1.042055484
    ## [403,]  2.509618002 -0.146044563
    ## [404,]  2.159341183 -0.434141547
    ## [405,]  1.062840704 -0.925964351
    ## [406,]  0.594058782 -1.092853199
    ## [407,]  1.370508372 -1.330152468
    ## [408,]  2.509618002 -0.146044563
    ## [409,]  1.147550290 -0.028702235
    ## [410,]  1.481869473 -0.461895760
    ## [411,]  2.159341183 -0.434141547
    ## [412,]  1.789537140 -0.866083877
    ## [413,]  0.958493813  0.331573978
    ## [414,]  0.039055998 -0.087724563
    ## [415,] -0.681266884  0.833480293
    ## [416,] -3.100682088 -0.040069447
    ## [417,]  1.854506180  0.648559978
    ## [418,]  1.166471607  0.927526809
    ## [419,] -0.804930138  1.900088785
    ## [420,] -6.634801187 -2.277234465
    ## [421,] -1.920058217  1.344785083
    ## [422,] -0.842967333  0.258172938
    ## [423,] -0.811238367 -3.639968993
    ## [424,] -1.966090627 -1.084661544
    ## [425,]  0.615928169  0.398637684
    ## [426,] -0.467038218  0.699088557
    ## [427,]  1.121816612  1.237107835
    ## [428,] -1.042406661 -2.720609478
    ## [429,]  2.159341183 -0.434141547
    ## [430,]  2.509618002 -0.146044563
    ## [431,]  2.509618002 -0.146044563
    ## [432,] -0.964043367 -2.756990593
    ## [433,] -4.257658187 -3.037660622
    ## [434,] -4.315785588  0.207291399
    ## [435,] -4.110698977  0.536383900
    ## [436,]  2.159341183 -0.434141547
    ## [437,] -1.517396206  0.338066587
    ## [438,]  0.009723821 -0.074604192
    ## [439,]  0.286391115 -0.688665083
    ## [440,] -4.301910867 -0.735873554
    ## [441,]  1.064558747  0.077624671
    ## [442,]  2.188825363  0.215366453
    ## [443,]  1.484702137  0.216617648
    ## [444,] -7.400135402 -1.011252867
    ## [445,]  1.484702137  0.216617648
    ## [446,] -0.151792006 -0.531121545
    ## [447,]  1.405875602  0.969572991
    ## [448,] -1.579532581 -0.498063859
    ## [449,] -1.429736325  0.479252508
    ## [450,]  2.139813959 -0.577986893
    ## [451,]  1.718325398 -0.955111417
    ## [452,] -0.038148186  0.995457282
    ## [453,]  0.001112036 -0.342135298
    ## [454,] -3.978185472  1.309009086
    ## [455,]  2.509618002 -0.146044563
    ## [456,]  2.159341183 -0.434141547
    ## [457,]  0.554976416  1.487473141
    ## [458,] -1.152986937 -0.258002637
    ## [459,]  2.188825363  0.215366453
    ## [460,] -1.025934917  1.335948832
    ## [461,] -1.996507336 -1.268726829
    ## [462,] -7.782430521 -1.569197629
    ## [463,] -0.525558877  2.580997034
    ## [464,]  2.188825363  0.215366453
    ## [465,]  1.649573448 -1.131083024
    ## [466,]  1.739197792 -0.573134524
    ## [467,]  0.169214738  0.334240302
    ## [468,]  2.509618002 -0.146044563
    ## [469,]  2.509618002 -0.146044563
    ## [470,]  0.878601720  1.804575534
    ## [471,] -5.002983706  0.237081693
    ## [472,]  0.218040737 -0.979196301
    ## [473,]  1.048601111 -0.643665839
    ## [474,]  1.756270051 -0.176919628
    ## [475,] -3.404566155 -0.450772525
    ## [476,] -0.430037163  1.124589188
    ## [477,] -4.386612904 -0.769079482
    ## [478,] -0.903175493 -0.145234032
    ## [479,]  2.188825363  0.215366453
    ## [480,]  2.188825363  0.215366453
    ## [481,]  1.209686666  0.807428211
    ## [482,]  2.089474611 -0.285037540
    ## [483,]  2.509618002 -0.146044563
    ## [484,] -2.865222161  3.055352800
    ## [485,]  0.728923094 -0.607330437
    ## [486,]  2.084596101  0.038315178
    ## [487,] -0.407952229  0.563514952
    ## [488,]  2.188825363  0.215366453
    ## [489,] -0.039066022 -0.241347379
    ## [490,]  0.826757651  0.332708780
    ## [491,]  1.062840704 -0.925964351
    ## [492,] -2.778312231  1.331413848
    ## [493,]  0.183678048 -1.305351582
    ## [494,] -1.185115319  1.770795377
    ## [495,]  0.742048065 -0.564553336
    ## [496,]  0.889295599  1.054279616
    ## [497,]  1.370508372 -1.330152468
    ## [498,]  0.551958347 -1.297830215
    ## [499,]  1.412002900 -0.312791754
    ## [500,]  0.950364981 -1.469145445

Graficamente:

``` r
plot(facCP2$x[,1],facCP2$x[,2])
text(facCP2$x[,1],facCP2$x[,2],labels=rownames(datos),cex=.7)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-63-1.png)<!-- -->

``` r
fviz_pca_ind(facCP2)
```

![](analisis-factorial_files/figure-gfm/unnamed-chunk-63-2.png)<!-- -->
