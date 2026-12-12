Practica 6. t-SNE y UMAP
================
María Candelaria Belda Rodríguez
2025-10-27

``` r
library(ggplot2)
```

    ## Warning: package 'ggplot2' was built under R version 4.5.3

``` r
library(dslabs)
```

    ## Warning: package 'dslabs' was built under R version 4.5.3

``` r
mnist<-read_mnist()

mnist$test$labels[1:20]
```

    ##  [1] 7 2 1 0 4 1 4 9 5 9 0 6 9 0 1 5 9 7 3 4

``` r
par(mfrow=c(4,5))
for(i in 1:20)
{
image(1:28, 1:28, matrix(mnist$test$images[i,], nrow=28)[ , 28:1],
col = gray(seq(0, 1, 0.05)), xlab = "", ylab="", )
}
```

![](tsne-y-umap_files/figure-gfm/Images-1.png)<!-- -->

``` r
pca<-princomp(mnist$test$images)
plot(pca$scores[,1], pca$scores[,2], col=factor(mnist$test$labels), pch=19)
legend(x="topleft", legend = levels(factor(mnist$test$labels)),
col=1:length(levels(factor(mnist$test$labels))), cex=0.8, pch=19)
```

![](tsne-y-umap_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

\#Ejercicio 1

## Realiza un análisis mediante la técnica t-SNE de acuerdo a lo estudiado en teoría y comenta las diferencias que observas con los resultados obtenidos mediante PCA. Utiliza los siguientes parámetros: pca=TRUE, initial_dims = 10, perplexity=30 y theta=0.15.

Realizamos le t-SNE.

``` r
library(Rtsne) 
```

    ## Warning: package 'Rtsne' was built under R version 4.5.3

``` r
t_sne <- Rtsne(mnist$test$images, initial_dims = 10, perplexity = 30, theta = 0.15, pca = TRUE)
```

Esta función devuelve varios argumentos, del cual nos interesa Y, que
constituye el nuevo dataset con el numero de variables que hayamos
indicado.

``` r
nuevo_dataset <- t_sne$Y 
head(nuevo_dataset)
```

    ##            [,1]      [,2]
    ## [1,] -49.957162  14.13097
    ## [2,]  32.647290  41.12973
    ## [3,]  -9.207457  43.46842
    ## [4,]  27.781472 -23.01982
    ## [5,] -25.958672 -38.58687
    ## [6,] -11.127853  51.34968

Comparando con PCA; comprobaremos las nuevas variables.

``` r
head(pca$scores[,1])
```

    ## [1]  -411.26100    58.06594  -935.10534  1255.66651   132.88705 -1012.76941

``` r
head(pca$scores[,2])
```

    ## [1]  686.5616 -983.1703 -459.0747  106.9925  744.5418 -529.0285

``` r
nuevo_dataset2<-as.data.frame(t_sne$Y)
colnames(nuevo_dataset2) <- c("X1", "X2")
nuevo_dataset2$label <- mnist$test$labels

ggplot(data.frame(nuevo_dataset2),
       aes(x = t_sne$Y[,1], y = t_sne$Y[,2], label = mnist$test$labels, color = as.factor(label))) +
  geom_point(size = 1.5) +
  ggrepel::geom_text_repel()
```

![](tsne-y-umap_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

Finalmente comparamos ambos gráficos y vemos que el Tsne están mejor
agrupados, y por tanto podríamos concluir que es mucho más efectivo que
el PCA, ya que en este análisis viendo el gráfico vemos que los clusters
están más dispersos.

\#EJERCICIO 2

## Prueba a cambiar el valor de Perplexity a 3 al realizar el análisis t-SNE y comenta los resultados obtenidos en comparación con Perplexity=30.

``` r
library(Rtsne) 
t_sne1 <- Rtsne(mnist$test$images, initial_dims = 10, perplexity = 3, theta = 0.15, pca = TRUE)
```

Esta función devuelve varios argumentos, del cual nos interesa Y, que
constituye el nuevo dataset con el numero de variables que hayamos
indicado.

``` r
nuevo_dataset1 <- t_sne1$Y 
head(nuevo_dataset1)
```

    ##            [,1]      [,2]
    ## [1,] -12.994846  10.19466
    ## [2,]  10.569363  86.29231
    ## [3,]  56.309376 -48.46012
    ## [4,]  -3.812059 -56.61095
    ## [5,] -17.542168  79.21566
    ## [6,]  72.983271  -8.80354

``` r
nuevo_dataset3<-as.data.frame(t_sne1$Y)
colnames(nuevo_dataset3) <- c("X1", "X2")
nuevo_dataset3$label <- mnist$test$labels

ggplot(data.frame(nuevo_dataset3),
       aes(x = t_sne1$Y[,1], y = t_sne1$Y[,2], label = mnist$test$labels, color = as.factor(label))) +
  geom_point(size = 1.5) +
  ggrepel::geom_text_repel()
```

![](tsne-y-umap_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

Una vez que bajamos perplexity a tres, vemos que los puntos se agrupan
en mini-clusters o manchones; los grupos grandes pueden verse solapados.

Por lo tanto concluimos que una perplexity igual a 30 es mucho mejor.

# Ejercicio 3

## Realiza un análisis mediante la técnica UMAP de acuerdo a lo estudiado en teoría e interpreta las diferencias con PCA y tSNE. Puedes utilizar los parámetros por defecto.

``` r
library(umap) 
umap <- umap(mnist$test$images)
```

En este caso el argumento que nos interesa es el layout que es el nuevo
dataset con las nuevas coordenadas.

``` r
nuevo_dataset4<-umap$layout
head(nuevo_dataset4)
```

    ##            [,1]      [,2]
    ## [1,]  1.1477053 -5.609562
    ## [2,] -5.0495093 -1.333497
    ## [3,] -4.2406118 -4.359824
    ## [4,]  0.3454079  7.889907
    ## [5,]  5.8111101 -3.119397
    ## [6,] -4.4919448 -4.491539

``` r
nuevo_dataset5<-as.data.frame(umap$layout)
colnames(nuevo_dataset5) <- c("X1", "X2")
nuevo_dataset5$label <- mnist$test$labels

ggplot(data.frame(nuevo_dataset5),
       aes(x = umap$layout[,1], y = umap$layout[,2], label = mnist$test$labels, color = as.factor(label))) +
  geom_point(size = 1.5) +
  ggrepel::geom_text_repel()
```

![](tsne-y-umap_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

En el caso de la separación de clusters, vemos como en el análisis PCA
están muy mezclados y superpuestas, mientras que en el análisis t-SNE
como bien dijimos antes las clases están bien separadas en grupos,
mientras que en el análisis UMAP también lo están, incluso mejor que en
t-SNE.

La diferencia entre t-SNE y UMAP, es que en el primero los clusters
muestran cierta dispersión entre ellos mientras que en el otro tienen
formas mejor definidas con grandes espacios vacíos entre ellos.

Aparte respecto a su eficiencia, el t-SNE es el más lento mientras que
UMAP ha tardado mucho menos en ejecutar.

Concluimos que PCA es la menos efectiva.

# Ejercicio 4

## ¿Podríamos haber utilizado t-SNE o UMAP para obtener los resultados de la práctica 4 (distancias de vuelo y distancias genéticas) donde solo teníamos una matriz de distancias?

Si, en ambos podríamos haber usado estos análisis con la matriz de
distancias.

Esta técnica tiene un argumento para meter directamente dicha matriz
(is_distance=TRUE).

\#Ejercicio 5

## ¿Qué crees que ocurriría si utilizamos los siguientes parámetros para ejecutar t-SNE? ¿Por qué? ¿Qué significado tienen estos parámetros?

## pca=FALSE

## perplexity=30

## theta=0

Al adjudicarle PCA=FALSE , se utiliza la matriz de datos original sin
perder ninguna información ni comprimir la varianza; se ejecutará sobre
el conjunto de datos de dimensión completa, estamos optando por una
ejecución más pura pero más costosa computacionalmente.

Respecto al argumento perplexity=30, con este valor se intentará
preservar las distancias entre los puntos y sus 30 vecinos más cercanos.
Es un buen punto de partido que generalmente produce buenos resultados,
sin perder la estructura de los clusters.

Respecto al último parámetro; theta=0, indica que la optimización de
Barnes-Hut está desactivada, y el cálculo se realiza de forma exacta,
garantizando mayor precisión. Por otro lado también hace que al
ejecutarlo sea más lento; ya que la complejidad aumenta, lo que al ser
grande N el tiempo que tarde será aún mayor.

En general, la visualización final será muy precisa y detallada en
términos de la estructura local (gracias a perplexity=30 y theta=0),
pero el costo será un tiempo de ejecución significativamente mayor,
especialmente si tienes un gran número de puntos o una alta
dimensionalidad de entrada (pca=FALSE).
