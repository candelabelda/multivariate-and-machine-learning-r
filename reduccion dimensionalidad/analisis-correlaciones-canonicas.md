Práctica 11 Belda Rodríguez
================
María Candelaria Belda Rodríguez
2025-12-10

## Práctica 11

``` r
depresion<-read.csv("depresion.csv", row.names=1)
head(depresion)
```

    ##   Sexo Edad EstadoCivil Educacion Empleo Ingresos Religion C1 C2 C3 C4 C5 C6 C7
    ## 1    2   68           5         2      4        4        1  0  0  0  0  0  0  0
    ## 2    1   58           3         4      1       15        1  0  0  1  0  0  0  0
    ## 3    2   45           2         3      1       28        1  0  0  0  0  1  0  0
    ## 4    2   50           3         3      3        9        1  0  0  0  0  1  1  0
    ## 5    2   33           4         3      1       35        1  0  0  0  0  0  0  0
    ## 6    1   24           2         3      1       11        1  0  0  0  0  0  0  0
    ##   C8 C9 C10 C11 C12 C13 C14 C15 C16 C17 C18 C19 C20 CESD Casos Bebedor Salud
    ## 1  0  0   0   0   0   0   0   0   0   0   0   0   0    0     0       2     2
    ## 2  0  0   0   0   1   0   0   1   0   1   0   0   0    4     0       1     1
    ## 3  0  0   0   0   0   0   1   1   1   0   0   0   0    4     0       1     2
    ## 4  3  0   0   0   0   0   0   0   0   0   0   0   0    5     0       2     1
    ## 5  3  3   0   0   0   0   0   0   0   0   0   0   0    6     0       1     1
    ## 6  0  1   0   0   1   2   0   0   2   1   0   0   0    7     0       1     1
    ##   Medico Tratamiento Encamado Enfermedad Cronica
    ## 1      1           1        0          0       1
    ## 2      1           1        0          0       1
    ## 3      1           1        0          0       0
    ## 4      1           2        0          0       1
    ## 5      1           1        1          1       0
    ## 6      1           1        0          1       1

``` r
dep.cor=cor(depresion)[c(28,31,1,2,4,6),c(28,31,1,2,4,6)]
library(corrplot)
```

    ## corrplot 0.95 loaded

``` r
corrplot(dep.cor, method = "number")
```

![](analisis-correlaciones-canonicas_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

``` r
r11 <- dep.cor[1:2, 1:2]
r11
```

    ##            CESD     Salud
    ## CESD  1.0000000 0.2171985
    ## Salud 0.2171985 1.0000000

``` r
r22 <- dep.cor[-(1:2), -(1:2)]
r22
```

    ##                  Sexo        Edad  Educacion   Ingresos
    ## Sexo       1.00000000  0.03979754 -0.1056667 -0.1707751
    ## Edad       0.03979754  1.00000000 -0.2107657 -0.1877940
    ## Educacion -0.10566674 -0.21076565  1.0000000  0.4297024
    ## Ingresos  -0.17077505 -0.18779399  0.4297024  1.0000000

``` r
r12 <- dep.cor[1:2, -(1:2)]
r12
```

    ##             Sexo       Edad  Educacion   Ingresos
    ## CESD  0.12179755 -0.1594512 -0.1008981 -0.1592285
    ## Salud 0.09352758  0.2972547 -0.2723947 -0.1802170

``` r
r21 <- dep.cor[-(1:2), 1:2]
r21
```

    ##                 CESD       Salud
    ## Sexo       0.1217975  0.09352758
    ## Edad      -0.1594512  0.29725468
    ## Educacion -0.1008981 -0.27239471
    ## Ingresos  -0.1592285 -0.18021700

``` r
(E1 <- solve(r11) %*% r12 %*% solve(r22) %*%r21)
```

    ##              CESD       Salud
    ## CESD   0.08097637 -0.03820906
    ## Salud -0.02373537  0.14761446

``` r
(E2 <- solve(r22) %*% r21 %*% solve(r11) %*%r12)
```

    ##                   Sexo         Edad   Educacion    Ingresos
    ## Sexo       0.014259278 -0.003214924 -0.01898901 -0.02077496
    ## Edad      -0.004664149  0.134178835 -0.05561585 -0.01158515
    ## Educacion -0.021253422 -0.052642236  0.05497666  0.03889481
    ## Ingresos  -0.018953471  0.021931907  0.01703921  0.02517605

``` r
(e1 <- eigen(E1))
```

    ## eigen() decomposition
    ## $values
    ## [1] 0.15920716 0.06938367
    ## 
    ## $vectors
    ##            [,1]       [,2]
    ## [1,]  0.4388661 -0.9569257
    ## [2,] -0.8985525 -0.2903330

``` r
(e2 <- eigen(E2))
```

    ## eigen() decomposition
    ## $values
    ## [1]  1.592072e-01  6.938367e-02 -1.462554e-17 -1.549906e-18
    ## 
    ## $vectors
    ##             [,1]       [,2]        [,3]        [,4]
    ## [1,]  0.02291858 -0.4191061  0.01276114 -0.82098688
    ## [2,]  0.90008763  0.4850250 -0.22928151 -0.24576790
    ## [3,] -0.42571221  0.4745689 -0.69596079 -0.51214202
    ## [4,]  0.08992279  0.6032290  0.68037176 -0.05735194

### Ejercicio 1 ¿Qué significado tienen las matrices r11, r22, r12 y r21?

Cada matriz representa las correlaciones de las variables
correspondientes; es decir, la primera matriz r11 representa las
correlaciones entre las variables CESD y Salud PRI (conjunto 1). Por
otro lado la matriz r22, representa las correlaciones entre las
variables Sexo, Edad, Educación e Ingresos (conjunto 2). Por último las
matrices r12 y r21 es la misma matriz traspuesta, ya que representa las
correlaciones entre las variables del primer conjunto y las del segundo.

### ¿Qué significado tienen los vectores propios (eigenvectors)?

Corresponden a los coeficientes que se aplican a las variables de los
distintos conjuntos en las seis funciones lineales. Es decir;

$u1=0.44x_1-0.89x_2$ $u2=-0.95x_1-0.29x_2$
$u3=0.023x_3+0.90x_4-0.45x_5+0.089x_6$
$u4=-0.42x_3+0.485x_4+0.475x_5+0.603x_6$
$u5=-0.047x_3-0.24x_4-0.713x_5+0.65x_6$
$u6=-0.67x_3-0.28x_4-0.65x_5+0.18x_6$

### ¿Cuáles son los valores de las Correlaciones Canónicas?

Como tenemos dos valores negativos muy cercanos a cero y es
prácticamente nula vemos como al hacer la raíz cuadrada de los valores
propios, esas dos serían 0; por lo que finalmente tendremos dos valores
de las correlaciones canónicas.

``` r
sqrt(e1$values[1:2])
```

    ## [1] 0.3990077 0.2634078

``` r
sqrt(e2$values[1:2])
```

    ## [1] 0.3990077 0.2634078

El valor de la primera es 0.39 y el valor de la segunda corresponde a
0.26.

### Ejercicio 2 Repite los calculos utilizando la función cancor() y la función cca() del paquete yacca. ¿Se obtienen los mismos resultados?

``` r
cancor(depresion[,c(28,31)], depresion[,c(1,2,4,6)])
```

    ## $cor
    ## [1] 0.3990077 0.2634078
    ## 
    ## $xcoef
    ##               [,1]        [,2]
    ## CESD  -0.003199691 0.005999433
    ## Salud  0.069121106 0.019205236
    ## 
    ## $ycoef
    ##                    [,1]         [,2]         [,3]         [,4]
    ## Sexo       0.0026451332  0.047306984  0.086095021  0.073974337
    ## Edad       0.0027891867 -0.001469935  0.001050638 -0.000397477
    ## Educacion -0.0180945308 -0.019727489  0.034634390 -0.024096828
    ## Ingresos   0.0003305218 -0.002168473 -0.001048503  0.003594632
    ## 
    ## $xcenter
    ##     CESD    Salud 
    ## 8.848797 1.780069 
    ## 
    ## $ycenter
    ##      Sexo      Edad Educacion  Ingresos 
    ##   1.62543  44.61512   3.48110  20.48110

``` r
library(yacca)
```

    ## Warning: package 'yacca' was built under R version 4.5.3

    ## yacca: Yet Another Canonical Correlation Analysis Package
    ## Version 1.4-2 created on 2022-03-08.
    ## copyright (c) 2008, Carter T. Butts, University of California-Irvine
    ##  For citation information, type citation("yacca").
    ##  Type help("yacca-package") to get started.

``` r
hs_cca<-cca(depresion[,c(28,31)], depresion[,c(1,2,4,6)])
F.test.cca(hs_cca)
```

    ## 
    ##  F Test for Canonical Correlations (Rao's F Approximation)
    ## 
    ##         Corr       F  Num df Den df    Pr(>F)    
    ## CV 1 0.39901 9.29805 8.00000    570 4.324e-12 ***
    ## CV 2 0.26341 7.10774 3.00000    286 0.0001274 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

Obtenemos las mismas correlaciones canónicas con las distintas formas;
es decir 0.39 para la primera y 0.26 para la segunda.

### Ejercicio 3

Realiza de nuevo el análisis con la función eigen() utilizando ahora más
variables, en concreto:

Para el grupo de Salud Percibida las variables 28:36 (CESD, Casos,
Bebedor, Salud, Médico, Tratamiento, Encamado, Enfermedad, Crónica)

Para el grupo de Información Personal las variables 1:7 (Sexo, Edad,
Estado_civil, Educación, Empleo,Ingresos, Religión)

¿Cuántas Correlaciones Canónicas hay ahora? ¿Por qué?

``` r
dep.cor=cor(depresion)[c(28:36, 1:7),c(28:36,1:7)]
library(corrplot)
corrplot(dep.cor, method = "number")
```

![](analisis-correlaciones-canonicas_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
r11 <- dep.cor[1:9, 1:9]
r11
```

    ##                     CESD       Casos      Bebedor        Salud      Medico
    ## CESD         1.000000000  0.81140409  0.007665291  0.217198474  0.16729958
    ## Casos        0.811404085  1.00000000 -0.021349769  0.162099488  0.09229617
    ## Bebedor      0.007665291 -0.02134977  1.000000000  0.193751608 -0.06482555
    ## Salud        0.217198474  0.16209949  0.193751608  1.000000000 -0.08578183
    ## Medico       0.167299578  0.09229617 -0.064825554 -0.085781835  1.00000000
    ## Tratamiento -0.121572771 -0.07801405 -0.037539713 -0.273656619  0.12868117
    ## Encamado     0.259755773  0.21440644  0.050714930  0.216905240  0.09703381
    ## Enfermedad   0.100621127  0.07082198 -0.045640467 -0.036759924  0.02017184
    ## Cronica     -0.015990522 -0.04243120  0.059327535  0.004448038 -0.04980701
    ##             Tratamiento    Encamado   Enfermedad      Cronica
    ## CESD        -0.12157277  0.25975577  0.100621127 -0.015990522
    ## Casos       -0.07801405  0.21440644  0.070821982 -0.042431200
    ## Bebedor     -0.03753971  0.05071493 -0.045640467  0.059327535
    ## Salud       -0.27365662  0.21690524 -0.036759924  0.004448038
    ## Medico       0.12868117  0.09703381  0.020171836 -0.049807008
    ## Tratamiento  1.00000000 -0.16249251 -0.159021242 -0.111922451
    ## Encamado    -0.16249251  1.00000000  0.417098268 -0.047688928
    ## Enfermedad  -0.15902124  0.41709827  1.000000000 -0.003261738
    ## Cronica     -0.11192245 -0.04768893 -0.003261738  1.000000000

``` r
r22 <- dep.cor[-(1:9), -(1:9)]
r22
```

    ##                    Sexo        Edad EstadoCivil  Educacion      Empleo
    ## Sexo         1.00000000  0.03979754  0.14900764 -0.1056667  0.22277425
    ## Edad         0.03979754  1.00000000  0.55888524 -0.2107657  0.40575839
    ## EstadoCivil  0.14900764  0.55888524  1.00000000 -0.1722049  0.25163932
    ## Educacion   -0.10566674 -0.21076565 -0.17220488  1.0000000 -0.37768712
    ## Empleo       0.22277425  0.40575839  0.25163932 -0.3776871  1.00000000
    ## Ingresos    -0.17077505 -0.18779399 -0.22879855  0.4297024 -0.25204478
    ## Religion    -0.13945199 -0.14607452 -0.08363995  0.1308056 -0.06782113
    ##                Ingresos    Religion
    ## Sexo        -0.17077505 -0.13945199
    ## Edad        -0.18779399 -0.14607452
    ## EstadoCivil -0.22879855 -0.08363995
    ## Educacion    0.42970242  0.13080563
    ## Empleo      -0.25204478 -0.06782113
    ## Ingresos     1.00000000  0.06709359
    ## Religion     0.06709359  1.00000000

``` r
r12 <- dep.cor[1:9, -(1:9)]
r12
```

    ##                    Sexo        Edad  EstadoCivil   Educacion      Empleo
    ## CESD         0.12179755 -0.15945116 -0.061513983 -0.10089808  0.14832767
    ## Casos        0.15850037 -0.09482285 -0.012260627 -0.10881946  0.11396098
    ## Bebedor      0.12537512  0.15063814  0.064086153 -0.10005515  0.24822119
    ## Salud        0.09352758  0.29725468  0.134244132 -0.27239471  0.33955957
    ## Medico      -0.05064698 -0.18643903 -0.094917941  0.13465479 -0.13834722
    ## Tratamiento -0.19968561 -0.27397474 -0.189573687  0.10836768 -0.14082975
    ## Encamado     0.10790857 -0.14438350 -0.037440491  0.05856759  0.04190776
    ## Enfermedad   0.03443585 -0.20216534 -0.064255409  0.04369719 -0.09721129
    ## Cronica     -0.03586423  0.08956366 -0.004397741  0.03771643  0.09983258
    ##                 Ingresos    Religion
    ## CESD        -0.159228519  0.17566899
    ## Casos       -0.153823490  0.13088497
    ## Bebedor     -0.116070650 -0.17670637
    ## Salud       -0.180216997 -0.02894383
    ## Medico      -0.058150564  0.11916049
    ## Tratamiento  0.003039838  0.04188461
    ## Encamado     0.056419871  0.03853289
    ## Enfermedad   0.031034096 -0.08654363
    ## Cronica      0.017650011 -0.02397827

``` r
r21 <- dep.cor[-(1:9), 1:9]
r21
```

    ##                    CESD       Casos     Bebedor       Salud      Medico
    ## Sexo         0.12179755  0.15850037  0.12537512  0.09352758 -0.05064698
    ## Edad        -0.15945116 -0.09482285  0.15063814  0.29725468 -0.18643903
    ## EstadoCivil -0.06151398 -0.01226063  0.06408615  0.13424413 -0.09491794
    ## Educacion   -0.10089808 -0.10881946 -0.10005515 -0.27239471  0.13465479
    ## Empleo       0.14832767  0.11396098  0.24822119  0.33955957 -0.13834722
    ## Ingresos    -0.15922852 -0.15382349 -0.11607065 -0.18021700 -0.05815056
    ## Religion     0.17566899  0.13088497 -0.17670637 -0.02894383  0.11916049
    ##              Tratamiento    Encamado  Enfermedad      Cronica
    ## Sexo        -0.199685610  0.10790857  0.03443585 -0.035864233
    ## Edad        -0.273974741 -0.14438350 -0.20216534  0.089563665
    ## EstadoCivil -0.189573687 -0.03744049 -0.06425541 -0.004397741
    ## Educacion    0.108367678  0.05856759  0.04369719  0.037716426
    ## Empleo      -0.140829753  0.04190776 -0.09721129  0.099832579
    ## Ingresos     0.003039838  0.05641987  0.03103410  0.017650011
    ## Religion     0.041884613  0.03853289 -0.08654363 -0.023978269

``` r
(E1 <- solve(r11) %*% r12 %*% solve(r22) %*%r21)
```

    ##                     CESD        Casos      Bebedor       Salud       Medico
    ## CESD         0.139980408  0.092070895 -0.017140112 -0.01555044  0.066481129
    ## Casos       -0.008634278  0.013969210  0.022224674  0.03924280 -0.024925646
    ## Bebedor      0.008746253  0.010835690  0.078666926  0.06138759 -0.032137965
    ## Salud        0.008634429  0.012455681  0.073466708  0.14642150 -0.062795921
    ## Medico       0.010329943  0.006324001 -0.030724462 -0.04689798  0.050081808
    ## Tratamiento  0.047463718  0.015253209 -0.026976628 -0.06133768  0.062173771
    ## Encamado     0.020055388  0.010455056 -0.018273726 -0.04998077  0.017189910
    ## Enfermedad  -0.001100719 -0.004438492 -0.005641191 -0.05062521  0.021998933
    ## Cronica     -0.005477909 -0.012357225  0.019423551  0.01715641 -0.004928742
    ##             Tratamiento     Encamado    Enfermedad       Cronica
    ## CESD         0.09649132  0.058735310  0.0297566742 -0.0068375205
    ## Casos       -0.06923631 -0.011996476 -0.0137178120 -0.0118679952
    ## Bebedor     -0.03306795  0.006703440  0.0001956097  0.0204516969
    ## Salud       -0.06571793 -0.044189136 -0.0645355258  0.0285423105
    ## Medico       0.04019228 -0.001290907  0.0100691502 -0.0092108613
    ## Tratamiento  0.11759751  0.018770579  0.0432461778 -0.0046371529
    ## Encamado     0.01499531  0.046839071  0.0240726758 -0.0007905849
    ## Enfermedad   0.05221991  0.008046456  0.0513116079 -0.0188580458
    ## Cronica      0.00472549 -0.002499558 -0.0153987393  0.0238235417

``` r
(E2 <- solve(r22) %*% r21 %*% solve(r11) %*%r12)
```

    ##                     Sexo        Edad  EstadoCivil    Educacion       Empleo
    ## Sexo         0.074247342  0.04207478  0.042125656 -0.026355506  0.035370053
    ## Edad         0.032627664  0.26433152  0.126884721 -0.090151606  0.102313973
    ## EstadoCivil  0.007087752 -0.03505013 -0.006241525  0.025248819 -0.042236322
    ## Educacion   -0.025244232 -0.07170456 -0.041525652  0.072976372 -0.050091689
    ## Empleo       0.030238996  0.01915652 -0.004407114 -0.054531400  0.126610441
    ## Ingresos     0.010838796  0.04636962  0.031328728  0.011757749 -0.012361543
    ## Religion     0.006804835 -0.02013066 -0.007117093 -0.007084827  0.004410348
    ##                 Ingresos      Religion
    ## Sexo        -0.007825671 -3.871193e-03
    ## Edad        -0.016659219 -6.256848e-02
    ## EstadoCivil  0.025704177  4.138812e-03
    ## Educacion    0.028422285  8.754350e-03
    ## Empleo      -0.054652274 -7.695387e-05
    ## Ingresos     0.058547468 -2.377955e-02
    ## Religion    -0.016013627  7.821995e-02

``` r
(e1 <- eigen(E1))
```

    ## eigen() decomposition
    ## $values
    ## [1]  3.050562e-01+0.000000e+00i  1.559442e-01+0.000000e+00i
    ## [3]  7.571010e-02+0.000000e+00i  6.641055e-02+0.000000e+00i
    ## [5]  4.094547e-02+0.000000e+00i  2.434186e-02+0.000000e+00i
    ## [7]  2.831920e-04+0.000000e+00i -1.009744e-17+5.893851e-18i
    ## [9] -1.009744e-17-5.893851e-18i
    ## 
    ## $vectors
    ##                 [,1]            [,2]           [,3]           [,4]
    ##  [1,] -0.42210767+0i  0.855325281+0i -0.04488569+0i -0.16540956+0i
    ##  [2,]  0.25508730+0i -0.094892695+0i  0.43916668+0i  0.17254773+0i
    ##  [3,]  0.24782545+0i  0.213341902+0i -0.30635170+0i  0.61404768+0i
    ##  [4,]  0.56474260+0i  0.317476472+0i -0.29779949+0i -0.39741896+0i
    ##  [5,] -0.22821701+0i -0.006224120+0i  0.02639979+0i -0.27231897+0i
    ##  [6,] -0.46221983+0i  0.330382709+0i -0.59622732+0i -0.17448767+0i
    ##  [7,] -0.21455343+0i  0.007263954+0i  0.27603222+0i  0.42300886+0i
    ##  [8,] -0.24700404+0i -0.016734224+0i -0.32996217+0i  0.34934733+0i
    ##  [9,]  0.06024602+0i  0.059863922+0i -0.28518276+0i -0.04782218+0i
    ##                  [,5]           [,6]           [,7]                    [,8]
    ##  [1,] -0.304257170+0i -0.38917047+0i  0.17284555+0i  0.64928236+0.00000000i
    ##  [2,]  0.448866443+0i  0.38324848+0i -0.64449764+0i -0.60631623-0.01030476i
    ##  [3,]  0.072165480+0i  0.36526668+0i -0.06339061+0i  0.12440559+0.06788756i
    ##  [4,]  0.158207747+0i -0.15512654+0i  0.40496264+0i -0.21456162-0.04475651i
    ##  [5,]  0.109691801+0i  0.66071616+0i  0.38788600+0i -0.03901939-0.02775124i
    ##  [6,] -0.002083997+0i -0.20664558+0i -0.09216372+0i -0.20841615+0.03964998i
    ##  [7,] -0.537269659+0i -0.07945307+0i  0.31341956+0i -0.23818245+0.03431757i
    ##  [8,]  0.483977185+0i -0.14960711+0i  0.09144348+0i -0.01116154-0.11221649i
    ##  [9,] -0.375206220+0i  0.19036711+0i -0.34812450+0i -0.11105149-0.11100165i
    ##                          [,9]
    ##  [1,]  0.64928236+0.00000000i
    ##  [2,] -0.60631623+0.01030476i
    ##  [3,]  0.12440559-0.06788756i
    ##  [4,] -0.21456162+0.04475651i
    ##  [5,] -0.03901939+0.02775124i
    ##  [6,] -0.20841615-0.03964998i
    ##  [7,] -0.23818245-0.03431757i
    ##  [8,] -0.01116154+0.11221649i
    ##  [9,] -0.11105149+0.11100165i

``` r
(e2 <- eigen(E2))
```

    ## eigen() decomposition
    ## $values
    ## [1] 0.305056248 0.155944151 0.075710100 0.066410549 0.040945474 0.024341861
    ## [7] 0.000283192
    ## 
    ## $vectors
    ##             [,1]        [,2]        [,3]       [,4]       [,5]        [,6]
    ## [1,] -0.19618878 -0.03775426  0.64025636  0.4702500 -0.1201574 -0.18700002
    ## [2,] -0.89342841  0.46487793  0.01659222 -0.4526495  0.1171308 -0.28853138
    ## [3,]  0.13367559  0.15373330  0.25679180  0.1998694 -0.1194013  0.13028032
    ## [4,]  0.29721561  0.07533806 -0.18263891  0.1698868  0.5138509 -0.70158265
    ## [5,] -0.17953738 -0.70162071 -0.32288697  0.3191617  0.6321582  0.06509724
    ## [6,] -0.14293400  0.43145797  0.22005707  0.2682684  0.4619674  0.60671514
    ## [7,]  0.06652479 -0.27336018  0.58121974 -0.5756144  0.2837346  0.01576544
    ##             [,7]
    ## [1,]  0.29757254
    ## [2,]  0.39623567
    ## [3,] -0.83223649
    ## [4,] -0.14197646
    ## [5,] -0.19133559
    ## [6,]  0.07002189
    ## [7,]  0.01267349

``` r
sqrt(e1$values[1:7])
```

    ## [1] 0.55231897+0i 0.39489765+0i 0.27515468+0i 0.25770244+0i 0.20234988+0i
    ## [6] 0.15601879+0i 0.01682831+0i

``` r
sqrt(e2$values[1:9])
```

    ## [1] 0.55231897 0.39489765 0.27515468 0.25770244 0.20234988 0.15601879 0.01682831
    ## [8]         NA         NA

Vemos como ahora tenemos 7 correlaciones canónicas; ocurre lo mismo que
antes, dos valores son prácticamente nulos por lo que al hacer su raiz
el valor sería cero y no la contariamos como correlación canónica.

### Ejercicio 4 Repite los cálculos del ejercicio 3, pero utilizando el paquete {yacca} y realiza el contraste de hipótesis asociado. ¿Cuántas de las correlaciones canónicas son estadísticamente significativas?

``` r
library(yacca)
hs_cca<-cca(depresion[,c(28:36)], depresion[,c(1:7)])
F.test.cca(hs_cca)
```

    ## 
    ##  F Test for Canonical Correlations (Rao's F Approximation)
    ## 
    ##           Corr         F    Num df  Den df    Pr(>F)    
    ## CV 1  0.552319  3.503808 63.000000 1554.92 < 2.2e-16 ***
    ## CV 2  0.394898  2.301557 48.000000 1362.10 1.631e-06 ***
    ## CV 3  0.275155  1.742616 35.000000 1167.66  0.004986 ** 
    ## CV 4  0.257702  1.601841 24.000000  971.04  0.033645 *  
    ## CV 5  0.202350  1.257024 15.000000  770.60  0.223647    
    ## CV 6  0.156019  0.877878  8.000000  560.00  0.534838    
    ## CV 7  0.016828  0.026533  3.000000  281.00  0.994154    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

A un nivel de significación del 5%, vemos como las 4 primeras
correlaciones son estadísticamente significativas ya que su pvalor es
menor que 0.05.
