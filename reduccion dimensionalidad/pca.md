Práctica 1 PCA
================
María Candelaria Belda Rodríguez
2025-09-29

#### Ejercicio 1

Repite los cálculos para las dos variables correspondientes a la
amplitud de las cabezas del conjunto de datos (b1 y b2) para obtener los
coeficientes de las componentes principales.

``` r
data("frets", package = "boot")
head(frets)
```

    ##    l1  b1  l2  b2
    ## 1 191 155 179 145
    ## 2 195 149 201 152
    ## 3 181 148 185 149
    ## 4 183 153 188 149
    ## 5 176 144 171 142
    ## 6 208 157 192 152

En primer lugar seleccionamos las variables b1 y b2.

``` r
head_dat<-frets[,c("b1", "b2")]
```

Como vimos en teoría, para realizar el análisis de componentes
principales en primer lugar debemos calcular la matriz de covarianzas,
lo cual podemos hacer en R mediante la función cov().

``` r
cov_head<-cov(head_dat)
cov_head
```

    ##          b1       b2
    ## b1 54.36000 35.05333
    ## b2 35.05333 45.02333

Seguidamente obtenemos los valores y vectores propios de esta matriz de
covarianzas.

``` r
e1g<-eigen(cov_head)
e1g
```

    ## eigen() decomposition
    ## $values
    ## [1] 85.05449 14.32884
    ## 
    ## $vectors
    ##            [,1]       [,2]
    ## [1,] -0.7523339  0.6587820
    ## [2,] -0.6587820 -0.7523339

Dados estos resultados las dos componentes principales corresponderían
a:

$y_{1} = -0.7523 x_{1}-0.6587x_{2}$ $y_{1} = 0.6587 x_{1}-0.7523x_{2}$

Ya que los vectores propios nos denotan los coeficientes para cada
variable original, ordenados por sus correspondientes valores propios de
mayor a menor. Es decir, la primera componente será la que mayor valor
propio tenga, en este caso 85.05, y sus coeficientes serán -0.7523 para
la amplitud de la cabeza del primer hijo y -0.6587 para la amplitud de
la cabeza del segundo hijo.

La varianza de cada una de las componentes viene dada por su valor
propio correspondiente. Nótese que la varianza suma de las dos
componentes ha de ser igual a la varianza de las dos variables
originales, en este caso 99.38.

``` r
cov_head
```

    ##          b1       b2
    ## b1 54.36000 35.05333
    ## b2 35.05333 45.02333

``` r
diag(cov_head)
```

    ##       b1       b2 
    ## 54.36000 45.02333

``` r
sum(diag(cov_head))
```

    ## [1] 99.38333

``` r
e1g$values
```

    ## [1] 85.05449 14.32884

``` r
sum(e1g$values)
```

    ## [1] 99.38333

La proporción de varianza mantenida por la primera componente vendrá
dada por la varianza de la primera componente dividida entre la suma de
varianzas de todas las componentes.

``` r
e1g$values[1]/sum(e1g$values)
```

    ## [1] 0.8558225

Para calcular el valor (score) que tendría la primera familia, en el
nuevo espacio definido por las componentes principales, tendremos que
multiplicar los valores centrados (restándoles la media) de cada una de
las variables originales por su coeficiente correspondiente que viene
dado por el vector propio de esa componente principal.

``` r
means_head<-colMeans(head_dat) #Medias de cada variable (b1, b2)
means_head
```

    ##     b1     b2 
    ## 151.12 149.24

``` r
e1g$vectors[,1] 
```

    ## [1] -0.7523339 -0.6587820

``` r
e1g$vectors[,2]
```

    ## [1]  0.6587820 -0.7523339

``` r
as.numeric(head_dat[1,]) #Variables b1 y b2 para la familia 1
```

    ## [1] 155 145

``` r
e1g$vectors[,1] %*% as.numeric(head_dat[1,]-means_head)
```

    ##            [,1]
    ## [1,] -0.1258195

``` r
e1g$vectors[,2] %*% as.numeric(head_dat[1,]-means_head)
```

    ##         [,1]
    ## [1,] 5.74597

$-0.7523 \cdot (155-151.12) - 0.6587 \cdot (145-149.24) = -0.1258$
$0.6587 \cdot (155-151.12) - 0.7523 \cdot (145-149.24) = -3.47$

- ¿Cuánta varianza de los datos originales se explica con las dos
  primeras componentes principales? ¿Por qué?

``` r
e1g$values[1]/sum(e1g$values)*100 #Primera componente
```

    ## [1] 85.58225

``` r
e1g$values[2]/sum(e1g$values)*100 #Segunda componente 
```

    ## [1] 14.41775

``` r
(e1g$values[1]/sum(e1g$values)+e1g$values[2]/sum(e1g$values))*100 #Las dos primeras componentes 
```

    ## [1] 100

Vemos como con las dos primeras componentes explicamos el 100% de los
datos, ya que sólo estamos trabajando con dos únicas variables. La
primera componente explica un 85.58% y la segunda un 14.41%.

#### Ejercicio 2

Repite los cálculos utilizando las cuatro variables del conjunto de
datos simultáneamente (l1, l2, b1 y b2) para obtener los coeficientes de
las componentes principales y haz un gráfico de la varianza explicada
por cada componente principal (scree plot o del “codo”).

-¿Cuánta varianza de los datos originales se explican con las dos
primeras componentes principales?

Como vimos en teoría, para realizar el análisis de componentes
principales en primer lugar debemos calcular la matriz de covarianzas,
lo cual podemos hacer en R mediante la función cov().

``` r
cov_head1<-cov(frets)
cov_head1
```

    ##          l1       b1        l2       b2
    ## l1 95.29333 52.86833  69.66167 46.11167
    ## b1 52.86833 54.36000  51.31167 35.05333
    ## l2 69.66167 51.31167 100.80667 56.54000
    ## b2 46.11167 35.05333  56.54000 45.02333

Seguidamente obtenemos los valores y vectores propios de esta matriz de
covarianzas.

``` r
e1g1<-eigen(cov_head1)
e1g1
```

    ## eigen() decomposition
    ## $values
    ## [1] 237.806148  30.620109  17.681512   9.375565
    ## 
    ## $vectors
    ##            [,1]       [,2]        [,3]         [,4]
    ## [1,] -0.5695354  0.6928179 -0.44222021 -0.008607212
    ## [2,] -0.4061211  0.2193008  0.86999366 -0.173446965
    ## [3,] -0.6011678 -0.6330247 -0.20892587 -0.440711894
    ## [4,] -0.3863838 -0.2668149  0.06246847  0.880690123

Dados estos resultados las dos componentes principales corresponderían
a:

$y_{1} = -0.5695 x_{1}-0.4061 x_{2} - 0.6011 x_{3} -0.3863 x_{4}$
$y_{2} = 0.6928 x_{1}+0.2193 x_{2} - 0.6330 x_{3} -0.2668 x_{4}$
$y_{3} = -0.4422 x_{1}+0.8699 x_{2} - 0.2089 x_{3} +0.0624 x_{4}$
$y_{4} = -0.0086 x_{1}-0.1734 x_{2} - 0.4407 x_{3} +0.8806 x_{4}$

Ya que los vectores propios nos denotan los coeficientes para cada
variable original, ordenados por sus correspondientes valores propios de
mayor a menor.

Para verlos gráficamente realizamos el gráfico del codo:

``` r
library(psych)
```

    ## Warning: package 'psych' was built under R version 4.5.3

``` r
scree(cov_head1, factors=F, pc=T)
```

![](pca_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

Vemos como el codo se presenta en la segunda componente por lo que
viendo el gráfico sería recomendable quedarnos con dos componentes.

La varianza de cada una de las componentes viene dada por su valor
propio correspondiente. Nótese que la varianza suma de las dos
componentes ha de ser igual a la varianza de las dos variables
originales, en este caso 295.48.

``` r
cov_head1
```

    ##          l1       b1        l2       b2
    ## l1 95.29333 52.86833  69.66167 46.11167
    ## b1 52.86833 54.36000  51.31167 35.05333
    ## l2 69.66167 51.31167 100.80667 56.54000
    ## b2 46.11167 35.05333  56.54000 45.02333

``` r
diag(cov_head1)
```

    ##        l1        b1        l2        b2 
    ##  95.29333  54.36000 100.80667  45.02333

``` r
sum(diag(cov_head1))
```

    ## [1] 295.4833

``` r
e1g1$values
```

    ## [1] 237.806148  30.620109  17.681512   9.375565

``` r
sum(e1g1$values)
```

    ## [1] 295.4833

La proporción de varianza mantenida por las componentes vendrá dada por
la varianza de cada componente dividida entre la suma de varianzas de
todas las componentes.

``` r
e1g1$values[1]/sum(e1g1$values)*100
```

    ## [1] 80.48039

``` r
e1g1$values[2]/sum(e1g1$values)*100
```

    ## [1] 10.36272

``` r
e1g1$values[3]/sum(e1g1$values)*100
```

    ## [1] 5.983929

``` r
e1g1$values[4]/sum(e1g1$values)*100
```

    ## [1] 3.172959

``` r
(sum(e1g1$values[1]+e1g1$values[2])/sum(e1g1$values))*100
```

    ## [1] 90.84311

Finalmente la varianza que explica las dos primeras componentes
corresponde al 90.84%.

#### Ejercicio 3

Para calcular el valor (score) que tendría la primera familia, en el
nuevo espacio definido por las componentes principales, tendremos que
multiplicar los valores centrados (restándoles la media) de cada una de
las variables originales por su coeficiente correspondiente que viene
dado por el vector propio de esa componente principal.

``` r
means_head<-colMeans(frets) #Medias de cada variable
means_head
```

    ##     l1     b1     l2     b2 
    ## 185.72 151.12 183.84 149.24

``` r
e1g1$vectors[,1] #Primer vector propio
```

    ## [1] -0.5695354 -0.4061211 -0.6011678 -0.3863838

``` r
e1g1$vectors[,2] #Segundo vector propio
```

    ## [1]  0.6928179  0.2193008 -0.6330247 -0.2668149

``` r
as.numeric(frets[1,]) #Variables para la familia 1
```

    ## [1] 191 155 179 145

``` r
datos<-frets
as.matrix(datos[1,]-means_head)
```

    ##     l1   b1    l2    b2
    ## 1 5.28 3.88 -4.84 -4.24

``` r
e1g1$vectors[,1] 
```

    ## [1] -0.5695354 -0.4061211 -0.6011678 -0.3863838

``` r
m<-matrix(NA, nrow=25, ncol=2)

  for(i in 1:25) {
  datos<-frets
  d<-e1g1$vectors[,1]%*%as.numeric(datos[i,]-means_head)
  e<-e1g1$vectors[,2]%*%as.numeric(datos[i,]-means_head)
  m[i,]<-c(d,e)
  }
  
m
```

    ##              [,1]      [,2]
    ##  [1,]  -0.0349775  8.704101
    ##  [2,] -15.8067700 -5.634681
    ##  [3,]   3.3506823 -4.624592
    ##  [4,]  -1.6224972 -4.041526
    ##  [5,]  18.9438788  1.764165
    ##  [6,] -21.0491888 10.823581
    ##  [7,]  -5.0236819 -1.808571
    ##  [8,] -13.7930383  5.540260
    ##  [9,] -13.3384007 -9.162109
    ## [10,]  -5.7015523  1.635327
    ## [11,]   0.2137584 -4.183429
    ## [12,]  10.0033456  4.038645
    ## [13,]   5.3660367 -9.836160
    ## [14,] -15.3452159 -4.441688
    ## [15,]  -6.5342181 -2.784348
    ## [16,]  39.8389694  0.754453
    ## [17,]  -9.7407791  5.474680
    ## [18,]   6.0727970  7.799113
    ## [19,]   7.5317002 -2.582976
    ## [20,]  26.6768239  5.326367
    ## [21,]  -6.5100848  3.511765
    ## [22,]  14.3489774 -5.606019
    ## [23,]  17.5822615 -2.764277
    ## [24,] -25.9731549 -1.269495
    ## [25,]  -9.4556717  3.367417

``` r
plot(m, xlab="PC1", ylab="PC2")
```

![](pca_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

Finalmente vemos en el gráfico las primera componente frente a la
segunda.
