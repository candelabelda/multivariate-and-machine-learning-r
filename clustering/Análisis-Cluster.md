Análisis Cluster
================
María Candelaria Belda Rodríguez y Aridian Cabrera Santana
2025-04-07

EJERCICIO 1

El fichero cluster.txt contiene datos económicos para 24 paises
europeos. Se pide realizar un análisis cluster para clasificar a los
países. Realizarlo por varios métodos

``` r
library(MVA)
```

    ## Warning: package 'MVA' was built under R version 4.5.3

    ## Cargando paquete requerido: HSAUR2

    ## Warning: package 'HSAUR2' was built under R version 4.5.3

    ## Cargando paquete requerido: tools

``` r
library(mvtnorm)
```

    ## Warning: package 'mvtnorm' was built under R version 4.5.3

``` r
datos <- read.table("cluster.txt", header = TRUE, sep = "\t", dec = ".")
head(datos)
```

    ##               pais PIB_habitante Tasa_crecimiento_PIB Productividad_laboral
    ## 1          Bélgica         117.7                  1.5                 127.7
    ## 2 Replublica Checa          66.4                  1.5                  60.1
    ## 3        Dinamarca         121.6                  0.5                 102.3
    ## 4         Alemania         108.8                  0.1                  99.9
    ## 5          Estonia          45.1                  7.2                  45.8
    ## 6           Grecia          76.7                  3.8                  97.2
    ##   Productividad_laboral_Hora Tasa_crecimiento_laboral
    ## 1                      121.6                     -0.2
    ## 2                       44.7                      0.8
    ## 3                       96.9                     -0.2
    ## 4                      102.2                     -0.6
    ## 5                       34.0                      1.3
    ## 6                       66.0                      0.1
    ##   Tasa_crecimiento_lab_femenino Tasa_crecimiento_lab_masc Tasa_Inflaccion
    ## 1                           0.8                      -0.8             1.6
    ## 2                           0.3                       1.1             1.4
    ## 3                          -0.1                      -0.3             2.4
    ## 4                           0.5                      -1.4             1.3
    ## 5                           1.4                       1.1             3.6
    ## 6                           1.1                      -0.5             3.9
    ##   coste_cecimiento_laboral consolidacion_deuda_publica Deficit_publico
    ## 1                      0.4                         0.0           105.4
    ## 2                      3.2                        -6.8            29.8
    ## 3                      0.9                         1.4            47.6
    ## 4                     -0.7                        -3.8            61.2
    ## 5                     -0.2                         1.5             5.8
    ## 6                      2.0                        -4.9           111.6

Calculamos la matriz de distancias,usando la distancia Euclídea. Antes
de eso tipificaremos:

``` r
#Quitamos la columna de los nombres de los países

datos_tip<-scale(datos[,-1])
distancias<-dist(datos_tip, method = "euclidean")

#Visualizamos las primer 5 filas y 5 columnas de la matriz.
as.matrix(distancias)[1:5, 1:5]
```

    ##          1        2        3        4        5
    ## 1 0.000000 5.148651 2.556193 2.396611 6.459910
    ## 2 5.148651 0.000000 3.874456 3.794426 4.273885
    ## 3 2.556193 3.874456 0.000000 2.019691 5.094470
    ## 4 2.396611 3.794426 2.019691 0.000000 5.752367
    ## 5 6.459910 4.273885 5.094470 5.752367 0.000000

Visualizamos la matriz de distancias:

``` r
library(factoextra)
```

    ## Warning: package 'factoextra' was built under R version 4.5.3

    ## Cargando paquete requerido: ggplot2

    ## Warning: package 'ggplot2' was built under R version 4.5.3

    ## Welcome to factoextra!

    ## Want to learn more? See two factoextra-related books at https://www.datanovia.com/library/principal-component-methods

``` r
fviz_dist(dist.obj = distancias)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->
Sobre esta matriz es sobre la que realizaremos el Análisis Cluster.

``` r
clusterS<-hclust(distancias, method = "ward.D")
clusterS
```

    ## 
    ## Call:
    ## hclust(d = distancias, method = "ward.D")
    ## 
    ## Cluster method   : ward.D 
    ## Distance         : euclidean 
    ## Number of objects: 24

Estamos usando el método ward.D, se trata de un método aglomerativo que
minimiza la varianza dentro de cada grupo.

Representamos los grupos vía el dendograma, que es simplemente el árbol
que representa como se van agrupando los países.

``` r
plot(clusterS)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->
Ahora tenemos que decidir donde cortar para formar los grupos.

``` r
plot(clusterS)
abline(h = 9, col = "blue", lty = 2)  #línea de corte azul
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
grupos <- cutree(clusterS, h = 9)


table(grupos)  #Se han formado 3 clusters al cortar el dendograma a altura h=9
```

    ## grupos
    ##  1  2  3 
    ## 14  7  3

``` r
data.frame(Pais =datos$pais, Cluster = grupos) #Vemos a que Cluster pertenece cada país
```

    ##                Pais Cluster
    ## 1           Bélgica       1
    ## 2  Replublica Checa       2
    ## 3         Dinamarca       1
    ## 4          Alemania       1
    ## 5           Estonia       3
    ## 6            Grecia       2
    ## 7            España       1
    ## 8           Francia       1
    ## 9           Irlanda       1
    ## 10           Italia       1
    ## 11          Letonia       3
    ## 12         Lituania       3
    ## 13        Lxemburgo       1
    ## 14            Malta       2
    ## 15          Holanda       1
    ## 16          Austria       1
    ## 17          Polonia       2
    ## 18         Portugal       2
    ## 19        Eslovenia       2
    ## 20       Eslovaquia       2
    ## 21        Finlandia       1
    ## 22           Suecia       1
    ## 23      Reino Unido       1
    ## 24          Noruega       1

Otra forma de representar el dendograma: ´

``` r
library(graphics)

plot(as.dendrogram(clusterS), main = "Dendrograma con rectángulos de clústeres")

rect.hclust(clusterS, k = 3, border = 3:5)
grupos_lista <- rect.hclust(clusterS, k = 3, border = 3:5)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
#si lo guardamos en una lista nos devuelve los individuos de cada grupo
grupos_lista
```

    ## [[1]]
    ##  [1]  1  3  4  7  8  9 10 13 15 16 21 22 23 24
    ## 
    ## [[2]]
    ## [1]  5 11 12
    ## 
    ## [[3]]
    ## [1]  2  6 14 17 18 19 20

Otras formas de obtener estos denogramas con otras liberías.

``` r
library(ggplot2)
library(igraph)
```

    ## Warning: package 'igraph' was built under R version 4.5.3

    ## 
    ## Adjuntando el paquete: 'igraph'

    ## The following objects are masked from 'package:stats':
    ## 
    ##     decompose, spectrum

    ## The following object is masked from 'package:base':
    ## 
    ##     union

``` r
library("factoextra")

fviz_dend(clusterS, 
          cex = 1, 
          type = "rectangle", 
          k = 3,     #usamos 3 grupos como detectamos antes
          ggtheme = theme_gray(), 
          main = "Dendrograma con clústeres (k=3)")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

``` r
fviz_dend(clusterS, 
          cex = 1, 
          type = "circular", 
          k = 3, 
          ggtheme = theme_gray(), 
          main = "Dendrograma circular con clústeres (k = 3)")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-8-2.png)<!-- -->

``` r
fviz_dend(clusterS, 
          cex = 1, 
          type = "phylogenic", 
          k = 3, 
          ggtheme = theme_gray(), 
          main = "Dendrograma filogenético con clústeres (k = 3)")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-8-3.png)<!-- -->

Tambien tenemos disponible otro paquete para realizar análisis cluster
que usaremos a continuación:

``` r
library(cluster)
```

    ## Warning: package 'cluster' was built under R version 4.5.3

``` r
cluster4 <- diana(datos_tip, stand = FALSE,metric = "euclidean" ) 
print(cluster4)
```

    ## Merge:
    ##       [,1] [,2]
    ##  [1,]  -22  -23
    ##  [2,]   -4  -16
    ##  [3,]   -8  -15
    ##  [4,]   -3    1
    ##  [5,]    4    2
    ##  [6,]    5    3
    ##  [7,]   -2  -18
    ##  [8,]   -5  -11
    ##  [9,]   -7   -9
    ## [10,]    6  -21
    ## [11,]   -1   10
    ## [12,]  -19  -20
    ## [13,]   11  -10
    ## [14,]    7   -6
    ## [15,]   14  -14
    ## [16,]    8  -12
    ## [17,]  -17   12
    ## [18,]  -13  -24
    ## [19,]   13   15
    ## [20,]   19    9
    ## [21,]   20   17
    ## [22,]   18   16
    ## [23,]   21   22
    ## Order of objects:
    ##  [1]  1  3 22 23  4 16  8 15 21 10  2 18  6 14  7  9 17 19 20 13 24  5 11 12
    ## Height:
    ##  [1] 3.083774 1.911458 1.064630 2.033260 1.474983 2.337109 1.609879 3.083774
    ##  [9] 3.426206 5.148651 2.697290 3.996833 4.172329 6.258528 2.803780 6.567093
    ## [17] 4.553474 3.304638 9.221073 4.893572 9.221073 2.714035 4.395176
    ## Divisive coefficient:
    ## [1] 0.6848313
    ## 
    ## Available components:
    ## [1] "order"  "height" "dc"     "merge"  "diss"   "call"   "data"

``` r
plot(cluster4)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-9-2.png)<!-- -->

``` r
pltree(cluster4)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-9-3.png)<!-- -->

Se pueden usar los métodos gráficos del ggplot2

``` r
fviz_dend(cluster4, cex = 0.6, k = 3)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

Ahora creamos el modelo AGNES con nuestros datos

``` r
cluster5<- agnes(x = datos_tip,stand = FALSE,metric = "euclidean", method = "ward")
plot(cluster5)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-11-2.png)<!-- -->

``` r
fviz_dend(cluster5, cex = 0.5,
k = 3, # grupos
palette = "jco" # Color
)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-11-3.png)<!-- -->

Es útil hacer el gráfico de los grupos resultantes:

``` r
fviz_cluster(list(data = datos_tip, cluster = grupos),
             geom = "point",
             main = "Visualización de Clústeres")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

La función agnes también puede obtener el coeficiente de aglomeración,
que mide la cantidad de estructura de agrupamiento encontrada (los
valores más cercanos a 1 sugieren una estructura de agrupación fuerte).

Vamos a probar los métodos “average”, “single”, “complete” y “ward” con
agnes():

``` r
m <- c("average", "single", "complete", "ward")
names(m) <- m
ac <- function(x) {
  agnes(datos_tip, method = x)$ac
}
lapply(m, ac) #Aplicamos la función a cada método
```

    ## $average
    ## [1] 0.5118291
    ## 
    ## $single
    ## [1] 0.4672288
    ## 
    ## $complete
    ## [1] 0.6943841
    ## 
    ## $ward
    ## [1] 0.7553296

El mejor método es el ward porque tiene un mayor coeficiente de
aglomeración, esto indica que genera una estructura de clústeres más
fuerte y definida.

### Comparación de dendogramas

Una opción común para determinar si la solución es correcta es tomar
varios métodos de análisis y comparar si las solución por diferentes
métodos es la misma.

Usaremos la libreria dendextend:

``` r
library(dendextend)
```

    ## Warning: package 'dendextend' was built under R version 4.5.3

    ## 
    ## ---------------------
    ## Welcome to dendextend version 1.19.1
    ## Type citation('dendextend') for how to cite the package.
    ## 
    ## Type browseVignettes(package = 'dendextend') for the package vignette.
    ## The github page is: https://github.com/talgalili/dendextend/
    ## 
    ## Suggestions and bug-reports can be submitted at: https://github.com/talgalili/dendextend/issues
    ## You may ask questions at stackoverflow, use the r and dendextend tags: 
    ##   https://stackoverflow.com/questions/tagged/dendextend
    ## 
    ##  To suppress this message use:  suppressPackageStartupMessages(library(dendextend))
    ## ---------------------

    ## 
    ## Adjuntando el paquete: 'dendextend'

    ## The following object is masked from 'package:stats':
    ## 
    ##     cutree

``` r
cluster_average <- hclust(distancias, method = "average") 
cluster_ward <- hclust(distancias, method = "ward.D") 
plot(cluster_average, main = "Dendrograma - Método Average")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

``` r
plot(cluster_ward, main= "Dendrograma - Método ward")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-14-2.png)<!-- -->

Para poder comparar los dos métodos usamos un atanglegrama o diagrama de
laberinto el cuál muestra las agrupaciones producidas por diferentes
métodos.

``` r
library(dendextend)

# creamos los 2 dendogramas
dendograma1 <- as.dendrogram (cluster_average)
dendograma2 <- as.dendrogram (cluster_ward)

listadendogramas <- dendlist(dendograma1, dendograma2)
dendlist(dendograma1, dendograma2) %>%
untangle(method = "step1side") %>% 
tanglegram()
```

    ## Loading required namespace: colorspace

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

La orden entanglement da una medida de como se relacionan estos
dendogramas.

``` r
dendlist(dendograma1, dendograma2) %>%
untangle(method = "step1side") %>%
entanglement()
```

    ## [1] 0.1360214

El entanglement mide cuánto se parecen dos dendrogramas, es un valor que
va de 0 a 1 y cuánto más bajo, más parecidos son los resultados de los
métodos

Nos da un valor muy bajo, lo que significa que los métodos que hemos
usado han generado resultados bastante similares en cuanto a cómo
agrupan a los países y hay pocas diferencias en la estructura de los
dendrogramas.

En otras ocasiones se toman muestras del conjunto de datos para ver si
la solución es la misma:

``` r
set.seed(123)
muestra <- sample(1:20, 10) #muestra de tamaño 10
medidas2 <- datos_tip[muestra,]
distancias2 <- dist(medidas2, method = "euclidean")

library(dendextend)

clust_avg <- hclust(distancias2, method = "average")
clust_ward <- hclust(distancias2, method = "ward.D")

plot(clust_avg, main = "Dendrograma - Método Average (muestra de 10)")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

``` r
plot(clust_ward, main = "Dendrograma - Método Ward (muestra de 10)")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-17-2.png)<!-- -->

``` r
#Comparamos 
dendograma1<- as.dendrogram(clust_avg)
dendograma2 <- as.dendrogram(clust_ward)

dend_list <- dendlist(dendograma1, dendograma2)
dendlist(dendograma1, dendograma2) %>%
untangle(method = "step1side") %>% 
tanglegram()
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-17-3.png)<!-- -->

``` r
dendlist(dendograma1, dendograma2) %>%
untangle(method = "step1side") %>%
entanglement()
```

    ## [1] 0.09422591

Tampoco da 0 pero un número muy cercano, así que nuevamente decimos que
hay poca diferencia en cuanto a la agrupación de países de ambos
métodos.

## Número optimo de cluster.

Compararemos distintos métodos.

``` r
library(clValid)
```

    ## Warning: package 'clValid' was built under R version 4.5.3

    ## 
    ## Adjuntando el paquete: 'clValid'

    ## The following object is masked from 'package:igraph':
    ## 
    ##     clusters

``` r
comparar <- clValid(obj = datos_tip, nClust = 2:6 ,clMethods = c("hierarchical", "kmeans", "pam", "diana"),method = "average",validation = "stability")     
```

    ## Warning in clValid(obj = datos_tip, nClust = 2:6, clMethods = c("hierarchical",
    ## : rownames for data not specified, using 1:nrow(data)

``` r
summary(comparar)
```

    ## 
    ## Clustering Methods:
    ##  hierarchical kmeans pam diana 
    ## 
    ## Cluster sizes:
    ##  2 3 4 5 6 
    ## 
    ## Validation Measures:
    ##                        2      3      4      5      6
    ##                                                     
    ## hierarchical APN  0.1017 0.0126 0.0673 0.1158 0.1381
    ##              AD   4.0919 3.2693 3.1152 2.8862 2.7278
    ##              ADM  1.1332 0.1596 0.3751 0.6447 0.7676
    ##              FOM  0.9636 0.8608 0.8587 0.8008 0.7909
    ## kmeans       APN  0.1866 0.1122 0.1182 0.0942 0.1225
    ##              AD   4.0839 3.3360 2.9148 2.6260 2.4669
    ##              ADM  1.6971 0.5143 0.6093 0.5118 0.5929
    ##              FOM  0.9802 0.8978 0.7996 0.7787 0.7698
    ## pam          APN  0.0786 0.0973 0.1203 0.0651 0.0746
    ##              AD   3.7105 3.2596 2.9342 2.6262 2.4185
    ##              ADM  0.3842 0.5584 0.5391 0.4292 0.4686
    ##              FOM  0.9288 0.8231 0.7778 0.7524 0.7503
    ## diana        APN  0.1008 0.0702 0.0838 0.0644 0.0883
    ##              AD   3.8530 3.3206 2.9101 2.6072 2.4742
    ##              ADM  0.5715 0.3910 0.4170 0.3513 0.7202
    ##              FOM  0.9736 0.8658 0.8028 0.7702 0.7527
    ## 
    ## Optimal Scores:
    ## 
    ##     Score  Method       Clusters
    ## APN 0.0126 hierarchical 3       
    ## AD  2.4185 pam          6       
    ## ADM 0.1596 hierarchical 3       
    ## FOM 0.7503 pam          6

``` r
optimalScores(comparar)
```

    ##          Score       Method Clusters
    ## APN 0.01262626 hierarchical        3
    ## AD  2.41849097          pam        6
    ## ADM 0.15955517 hierarchical        3
    ## FOM 0.75027398          pam        6

``` r
plot(comparar)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-19-2.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-19-3.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-19-4.png)<!-- -->

Esto nos sugiere que si elegimos clustering jerárquico el número óptimo
de clústeres según este análisis sería k = 3.

Ahora vamos a aplicar el criterio del gap, el cual tiene como finalidad
encontrar la mayor diferencia o distancia entre los diferentes grupos de
elementos que se van formando en el proceso de clusterización y que se
representan normalmente en un dendrograma. Se computan las distancias de
cada uno de los enlaces que forman el dendrograma y se observa cuál es
la mayor de ellas.

``` r
p1 <- fviz_nbclust(datos_tip, FUN = hcut, method = "wss", k.max = 5) +
  ggtitle("Elbow")

p2 <- fviz_nbclust(datos_tip, FUN = hcut, method = "silhouette", k.max = 5) +
  ggtitle("Silhouette")

p3 <- fviz_nbclust(datos_tip, FUN = hcut, method = "gap_stat", k.max = 5) +
  ggtitle("Gap")

p1
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

``` r
p2
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-20-2.png)<!-- -->

``` r
p3
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-20-3.png)<!-- -->

Índice de Dunn es el cociente entre la mínima distancia intergrupos y la
máxima distancia intragrupos. A mayor índice, mayor calidad de
clusterización.

``` r
library(clValid)
grp2 <- cutree(clusterS, k = 2)
grp3 <- cutree(clusterS, k = 3)
grp4 <- cutree(clusterS, k = 4)
grp5 <- cutree(clusterS, k = 5)


#Calculamos el índice de Dunn
d2 <- dunn(distancias, grp2)
d3 <- dunn(distancias, grp3)
d4 <- dunn(distancias, grp4)
d5 <- dunn(distancias, grp5)

#Comparamos los resultados
medidasdunn <- cbind(d2, d3, d4, d5)
medidasdunn
```

    ##             d2        d3        d4        d5
    ## [1,] 0.2982593 0.3715676 0.4522128 0.4522128

Cuánto más alto sea el índice mejor, tanto k = 4 como k = 5 dan el mismo
valor máximo, elegiremos k=4 por ser más simple y más fácil de
interpretar y representar.

### Idoneidad del modelo

Otra opción para determinar que método de análisis cluster es optimo es
la correlación entre la matriz de distancias inicial y la matriz
cofenética. Esta correlación se denomina coeficiente cofenético y se
calcula de la forma:

``` r
coecof<- cophenetic(clusterS)
cor(distancias, coecof)
```

    ## [1] 0.5707009

Cuánto mayor sea este coeficiente mejor será el análisis. Si queremos
comparar diferentes métodos podemos hacer:

``` r
dend1 <- hclust(distancias, method = "complete")
dend2 <- hclust(distancias, method = "single")
dend3 <- hclust(distancias, method = "average")
dend4 <- hclust(distancias, method = "centroid")
dend5 <- hclust(distancias, method = "ward.D2")
plot(dend1)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->

``` r
plot(dend2)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-24-1.png)<!-- -->

``` r
plot(dend3)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-25-1.png)<!-- -->

``` r
plot(dend4)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-26-1.png)<!-- -->

``` r
plot(dend5)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-27-1.png)<!-- -->

Comparamos los coeficintes cofenéticos para distintos métodos de
clustering jerárquico.

``` r
coecof<- cophenetic(clusterS)
coecof1<- cophenetic(dend1)
coecof2<- cophenetic(dend2)
coecof3<- cophenetic(dend3)
coecof4<- cophenetic(dend4)
coecof5<- cophenetic(dend5)
list(c("wardD2",cor(distancias, coecof)),
c("complete",cor(distancias, coecof1)),
c("single",cor(distancias, coecof2)),
c("average",cor(distancias, coecof3)),
c("centroid",cor(distancias, coecof4)),
c("ward.D2",cor(distancias, coecof5)))
```

    ## [[1]]
    ## [1] "wardD2"           "0.57070091785852"
    ## 
    ## [[2]]
    ## [1] "complete"          "0.786611711862093"
    ## 
    ## [[3]]
    ## [1] "single"            "0.825410823990454"
    ## 
    ## [[4]]
    ## [1] "average"           "0.833019127929836"
    ## 
    ## [[5]]
    ## [1] "centroid"          "0.843311413620645"
    ## 
    ## [[6]]
    ## [1] "ward.D2"           "0.611639646055484"

Centroid es el método que nos da un valor más alto $(0.8433)$, por tanto
es el mejor método.

Usamos este método para construir el dendograma final y haremos el corte
en el número óptimo de clusters que decidimos antes con el índice de
Dunn.

``` r
plot(dend4)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-29-1.png)<!-- -->

``` r
fviz_dend(dend4, cex = 1, type = "rectangle",ggtheme = theme_gray(),k=4,main= "Dendrograma (método centroid, k = 4)")
```

    ## Warning in get_col(col, k): Length of color vector was shorter than the number
    ## of clusters - color vector was recycled

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-30-1.png)<!-- -->

``` r
fviz_dend(dend4, cex = 1, type = c("circular"),ggtheme = theme_gray(),k=4)
```

    ## Warning in get_col(col, k): Length of color vector was shorter than the number
    ## of clusters - color vector was recycled

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-31-1.png)<!-- -->

Si calculamos las correlaciones entre estas salidas podemos ver el grado
de similitud entre las posibles soluciones.

``` r
d <- as.dendrogram(hclust(distancias, method = "ward.D2") )
d1 <- as.dendrogram(hclust(distancias,method = "complete") )
d2 <- as.dendrogram(hclust(distancias,method = "single") )
d3 <- as.dendrogram(hclust(distancias,method = "average") )
d4 <- as.dendrogram(hclust(distancias,method = "centroid"))
d5 <- as.dendrogram(hclust(distancias,method = "ward.D"))
dend_list <- dendlist("ward.d"=d, "Complete" = d1, "Single" = d2, "Average" = d3, "Centroid" = d4, "ward.D"=d5)
correlaciones <- cor.dendlist(dend_list)
round(correlaciones, 2)
```

    ##          ward.d Complete Single Average Centroid ward.D
    ## ward.d     1.00     0.58   0.54    0.60     0.45   0.99
    ## Complete   0.58     1.00   0.84    0.89     0.80   0.52
    ## Single     0.54     0.84   1.00    0.93     0.90   0.47
    ## Average    0.60     0.89   0.93    1.00     0.86   0.53
    ## Centroid   0.45     0.80   0.90    0.86     1.00   0.39
    ## ward.D     0.99     0.52   0.47    0.53     0.39   1.00

Cada celda representa la correlación entre dos dendrogramas. Cuanto más
cerca de 1, más parecidos son. Observamos que los métodos Average,
Single y Centroid son los más similares entre sí.

Ahora vamos a visualizar la matriz de correlaciones entre dendogramas
generada.

``` r
library(corrplot)
```

    ## corrplot 0.95 loaded

``` r
corrplot(correlaciones, "pie", "lower")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-33-1.png)<!-- -->

Cuánto más relleno y más oscuro es el círculo, más alta es la
correlación (más parecidos son los dendogramas)

## Mapas de calor

Finalmente una última opción son los mapas de calor donde se marca el
análisis cluster y como se van uniendo los individuos:

``` r
heatmap(scale(datos_tip), scale = "row")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-34-1.png)<!-- -->

EJERCICIO 2

El fichero cluster2.txt contiene los datos de la encuesta de presupuesto
familiares para 51 provincias Españolas (Ceuta y Melilla están juntas).
Se pide realizar un análisis cluster para clasificar a las provincias.
Realizarlo por varios métodos

### Análisis Cluster

``` r
library(MVA)
library(mvtnorm)
datos<-read.table("cluster2.txt", head=T)
```

En primer lugar calculamos la matriz de distancias.

``` r
distancias<-dist(scale(datos[,-1]), method="euclidean")
distancias
```

    ##             1          2          3          4          5          6          7
    ## 2   3.2015399                                                                  
    ## 3   2.8568631  3.0055730                                                       
    ## 4   3.0586839  2.8674175  1.1675506                                            
    ## 5   3.1889897  2.4486579  2.0663769  2.5245814                                 
    ## 6   6.0148824  4.7053876  3.7349082  3.3248710  4.3724877                      
    ## 7   3.0774970  1.3746703  2.7241813  2.3368205  2.1407830  4.4628781           
    ## 8   2.7183713  1.8517216  2.4338858  2.1668648  2.4803644  4.7627471  1.5389923
    ## 9   3.5533726  3.0976924  1.9932264  2.0031723  2.7971508  4.0426972  3.1895938
    ## 10  4.1547274  3.1164046  2.4445518  1.6433095  3.3813764  2.3507933  2.8929108
    ## 11  2.0177389  2.8570299  1.4686203  1.3286825  2.2642672  4.3027939  2.2290872
    ## 12  1.7782765  2.6541424  2.7251140  3.0127027  2.6052907  6.0349567  2.6240575
    ## 13  3.2686081  3.3939691  4.4985854  4.2079526  3.7421959  6.8711206  2.8164880
    ## 14  3.2602761  2.5288233  4.3281969  4.1344120  3.4428209  6.4069989  2.4147080
    ## 15  4.1205765  2.7145455  3.4857124  2.7857579  3.2381884  4.5621458  2.0018249
    ## 16  2.3284987  3.3903607  2.5954442  2.9932537  1.9935679  5.7376149  2.8946763
    ## 17  3.9916230  3.2932123  1.9665430  1.5347406  2.7967647  2.8611569  3.0047695
    ## 18  1.3859720  2.9005631  2.5938781  2.6209138  2.8189910  5.6261625  2.4561930
    ## 19  2.3293662  2.2903336  1.9991495  2.1504983  2.4413879  4.9372262  2.4273245
    ## 20  3.5548555  2.2831520  1.7992173  1.2573194  2.6449402  3.3738627  1.9716444
    ## 21  6.2842822  5.0654281  3.8308491  3.2864536  4.6461289  1.8181567  4.6346292
    ## 22  4.4285154  3.1850587  2.5534150  1.6886082  3.0175630  2.4542833  2.4836351
    ## 23  2.3938808  1.1947696  2.2814047  2.4124436  1.8275800  4.7048664  1.4903213
    ## 24  2.5426526  2.6136190  2.3929971  2.0495212  2.7851447  4.9463471  1.7622656
    ## 25  5.0271833  3.6742809  2.8510708  2.1755601  3.6343429  1.9099013  3.3688939
    ## 26  3.3289550  2.5752009  2.6052728  1.6271404  3.0919976  3.5696140  1.8764855
    ## 27  3.3216211  3.1223447  1.5657344  0.9518825  2.5155205  3.0468192  2.5743269
    ## 28  4.3263295  3.3299473  2.7152935  1.7031789  3.2908084  2.5921746  2.6373926
    ## 29  4.0636220  2.7270849  2.7207376  1.9163962  3.1603680  3.7216674  2.2576955
    ## 30  2.4532925  2.4594289  2.1192708  1.9813105  2.2590087  4.2408304  2.3614894
    ## 31  4.6769336  5.1946092  6.5505662  6.7192402  5.5474480  9.3753355  5.1173703
    ## 32  2.3715347  3.3123883  3.9851337  4.3325427  3.2953210  6.9039041  3.2374365
    ## 33  3.4937688  3.8617383  5.2750724  5.4678884  4.4410777  8.1086293  4.1785815
    ## 34  2.2625553  3.6054747  3.9069479  3.9535811  3.9062988  7.0974895  3.2892678
    ## 35  2.8469898  1.8204403  2.9847622  2.4201731  2.6221056  4.8062252  1.1191258
    ## 36  4.4851647  3.6937859  2.5233978  1.6168630  3.4176756  2.2602333  3.0837759
    ## 37  2.7844738  2.6548819  3.2872659  2.6590148  3.5075406  5.4105332  1.9444905
    ## 38  5.7457195  5.0859755  3.6646800  2.9632279  4.6400034  2.2469174  4.5356993
    ## 39  3.1621394  2.2292817  1.7459109  0.9263466  2.5352657  3.2521702  1.8897186
    ## 40  1.9675781  1.6820738  2.5181514  2.8539254  2.1290149  5.3010981  2.0571137
    ## 41  2.6703241  2.9267622  3.1051187  3.6161808  2.8434979  5.4601327  3.5904308
    ## 42  4.7448170  3.1734989  2.5907815  2.3046635  3.2877105  2.2998339  3.1790512
    ## 43  2.6096707  2.1871854  3.2598066  3.6637398  2.9836608  6.0612043  3.0210191
    ## 44  5.5043252  6.0016711  7.0382803  7.1763987  6.0868767  9.9691103  5.6652785
    ## 45  2.9473880  1.6784925  2.4435320  2.0116873  2.6406286  4.4862784  1.6594223
    ## 46  4.4846172  6.4218398  7.1046812  7.2631634  6.8012205 10.3251103  6.4082974
    ## 47  2.5493560  3.4420770  4.4279901  4.4183732  4.1981925  7.2008807  3.3389080
    ## 48  2.6946652  3.4308230  4.1818741  4.2306060  3.7761813  7.1561684  3.0163537
    ## 49  2.9399500  4.1872799  4.8175098  4.9229871  4.4385553  7.9818898  3.8699529
    ## 50  2.7440477  1.4094627  2.4839170  2.2610680  2.0828856  4.6794289  0.7793334
    ## 51  5.7351226  4.0472940  3.4927535  3.5269734  3.9306810  2.1672498  4.1780068
    ##             8          9         10         11         12         13         14
    ## 2                                                                              
    ## 3                                                                              
    ## 4                                                                              
    ## 5                                                                              
    ## 6                                                                              
    ## 7                                                                              
    ## 8                                                                              
    ## 9   2.6893315                                                                  
    ## 10  2.9592016  2.4724468                                                       
    ## 11  2.2745238  2.5736636  2.6243980                                            
    ## 12  2.3140445  2.9401492  4.1827430  2.2945409                                 
    ## 13  3.1136121  4.4603440  4.9917009  3.4952307  2.6393679                      
    ## 14  2.8408612  4.3927261  4.5498417  3.5383028  2.8111343  1.8338455           
    ## 15  2.4963427  3.2435633  2.8149879  3.0021034  3.4823912  2.9669762  2.7422488
    ## 16  2.7197597  3.1413949  4.3257231  2.1929261  1.8110314  3.0240645  3.5318683
    ## 17  3.1467052  1.7280002  1.7866011  2.3359423  3.6701704  4.7890943  4.8008626
    ## 18  1.7586312  3.3563876  3.7692383  1.8747022  1.8997143  2.9107099  2.8963181
    ## 19  1.4178035  1.8024039  3.0464521  2.1484891  1.7488674  3.4662253  3.2345820
    ## 20  1.7366083  2.2976499  1.7813417  2.2169926  3.1911362  4.2965200  3.9637511
    ## 21  4.6461923  3.8125812  2.5702771  4.4773290  6.0317565  6.7495910  6.5268754
    ## 22  2.7729016  2.8204704  1.4130296  2.6600393  4.2076469  4.6447698  4.4610058
    ## 23  1.4186681  2.7999676  3.1515309  2.1795903  2.0792131  3.3604419  2.7999121
    ## 24  1.4472915  3.2985763  3.1473941  1.8136401  2.4087901  3.0394615  2.9827380
    ## 25  3.2923882  2.7395619  1.3869043  3.3995789  4.8139733  5.5928603  5.2942126
    ## 26  2.2081300  2.9231910  1.5984784  1.9632380  3.4592512  3.6813875  3.4137265
    ## 27  2.3578734  2.1438569  1.5401702  1.6876626  3.4412993  4.3757811  4.2133317
    ## 28  2.9747494  2.8205751  1.3168208  2.5685819  4.2301461  4.5726280  4.5100798
    ## 29  1.8710019  2.3193043  2.0370032  2.8072460  3.5566433  3.9874021  3.9107201
    ## 30  2.5385991  2.0320565  2.4470572  1.5800392  2.4163113  3.4392037  3.1845819
    ## 31  5.3073007  6.9575648  7.6071932  5.7836693  4.2662849  3.5069085  3.4088527
    ## 32  3.5837166  4.8812520  5.3120439  3.2813096  2.3871938  3.1597275  2.7266739
    ## 33  4.3497394  5.1933172  6.2612169  4.6116588  2.7446067  2.8539287  2.8227387
    ## 34  3.1868635  4.3810466  5.1274849  3.0770765  1.7359104  2.4096155  2.9190986
    ## 35  1.6284155  2.9588287  2.9011775  2.1944008  2.4487339  2.2013179  2.0951048
    ## 36  3.2361763  2.7222991  1.1433396  2.6495108  4.4199187  5.0291270  4.9060000
    ## 37  2.3087286  3.5633265  3.4389639  2.2847909  2.5194552  2.4236620  2.8102140
    ## 38  4.7788028  3.6856580  2.2671147  3.8690168  5.6895360  6.2772380  6.2054905
    ## 39  2.0310609  2.0036174  1.3402533  1.6687620  3.0046785  3.9779823  3.7397720
    ## 40  1.8753917  3.1670249  3.6554858  2.3290126  1.7949745  3.3493856  2.6072922
    ## 41  3.4085058  3.1004109  4.0676222  3.1477001  2.8150812  4.5146715  3.8714671
    ## 42  3.1320030  2.7767119  1.5170342  3.3268422  4.5025949  5.5570821  4.8413814
    ## 43  2.5519094  3.2582150  4.4115167  3.3345617  1.9562594  3.8499512  3.3221978
    ## 44  5.6815188  7.4582405  8.2915476  6.3755197  4.8254492  3.9653367  4.5525961
    ## 45  0.9734158  2.1211398  2.5739192  2.3353012  2.3815882  3.2437031  3.0562275
    ## 46  6.0230581  7.3689626  8.3078800  6.2560422  4.7603437  4.6254911  5.0518823
    ## 47  2.8049401  4.9582123  5.2779732  3.7360530  2.8424286  2.9784145  2.6253380
    ## 48  2.8840495  4.8907870  5.4075724  3.4696599  2.3679824  2.5504749  2.9102430
    ## 49  3.7219785  5.3719571  6.1542214  4.0352322  2.5948706  2.7038020  3.3826662
    ## 50  0.9112413  3.0261257  3.0490104  2.1609000  2.2912073  2.9121414  2.5500925
    ## 51  4.3791372  4.1417901  3.0645258  4.3962845  5.6237293  6.8996333  6.2064010
    ##            15         16         17         18         19         20         21
    ## 2                                                                              
    ## 3                                                                              
    ## 4                                                                              
    ## 5                                                                              
    ## 6                                                                              
    ## 7                                                                              
    ## 8                                                                              
    ## 9                                                                              
    ## 10                                                                             
    ## 11                                                                             
    ## 12                                                                             
    ## 13                                                                             
    ## 14                                                                             
    ## 15                                                                             
    ## 16  3.8048443                                                                  
    ## 17  3.1894402  3.5060661                                                       
    ## 18  3.4005020  2.1334638  3.8183245                                            
    ## 19  3.0399109  2.4054046  2.8855854  1.8778695                                 
    ## 20  2.5620161  3.4964419  2.1137852  2.9073026  2.1452956                      
    ## 21  4.2118936  5.7402487  2.9362404  5.6481811  4.8241466  3.2557330           
    ## 22  2.3702064  4.0053081  1.8752612  3.7556478  3.2551533  1.6674662  2.2499100
    ## 23  3.1040236  2.4942431  3.0858958  2.0542237  1.6904643  2.1457834  5.0479220
    ## 24  2.5281291  2.7569779  3.3779788  1.5506462  2.1855951  1.9968491  4.7845937
    ## 25  3.2467433  4.6995506  2.0083696  4.4158291  3.5278715  1.9850056  1.5373219
    ## 26  1.9700337  3.6391135  2.3917399  2.8049986  2.7448800  1.8208252  3.6887625
    ## 27  2.8426748  3.1069364  1.7258813  2.7715088  2.3769816  1.7449459  3.0599517
    ## 28  2.4436757  4.0607523  1.7065788  3.7990275  3.3638663  1.9844839  2.5160455
    ## 29  1.9708978  3.7264061  2.3486975  3.2422369  2.3994422  1.4376316  3.1739679
    ## 30  2.7728368  2.5815584  2.1438325  2.5803093  2.0450755  2.5894557  4.5646126
    ## 31  5.8249688  4.8978631  7.5161179  4.6605228  5.5096290  6.6263804  9.4845397
    ## 32  4.4969899  2.9761552  5.1480869  2.7266892  3.5928924  4.4520538  7.2989162
    ## 33  4.9095813  3.8063649  5.8833975  3.9406841  4.0857230  5.4724618  8.3097983
    ## 34  3.9677104  2.9085326  4.8562492  2.3800814  3.1203065  4.1116824  7.0262397
    ## 35  1.6279155  2.8347857  3.0026472  2.2993953  2.2483306  2.3598963  4.8324937
    ## 36  2.8152535  4.2258981  1.6392873  3.9673214  3.4369184  2.0327743  2.0321451
    ## 37  2.4099064  3.2536132  3.4418874  2.4831094  2.8265373  2.7195577  5.3544242
    ## 38  3.9433259  5.4429073  2.4887890  5.3804039  4.7890854  3.4605960  1.8560527
    ## 39  2.3947521  3.2470182  1.4767726  2.8221526  2.1599367  1.1358171  3.4112587
    ## 40  3.4872648  2.5025845  3.6591662  1.8509325  1.7938506  2.7218769  5.6583984
    ## 41  4.6165740  3.1485169  3.7734500  3.2309296  2.5979032  3.8653065  6.0827804
    ## 42  3.2291606  4.6611549  2.4940743  4.1958656  3.2275051  1.8340463  2.4123058
    ## 43  4.2734832  3.0464916  4.1422523  2.7888873  2.0352442  3.4096435  6.3365563
    ## 44  6.3374901  5.1596052  7.9961141  5.1869514  6.0428905  7.0287807  9.8019190
    ## 45  2.3239291  2.9600241  2.6066337  2.3479239  1.3755618  1.5901913  4.3794449
    ## 46  7.1464777  5.4307502  8.1499812  4.8606315  5.8870418  7.4535650 10.3883408
    ## 47  4.3007704  3.6052051  5.5679838  2.0574715  3.2252789  4.2850043  7.2671962
    ## 48  4.2020934  2.9709842  5.2481738  2.2968850  3.3734423  4.1325486  7.1524199
    ## 49  4.8804975  3.2710822  5.8347372  2.9085822  3.9250295  4.9648308  7.9586311
    ## 50  2.4038145  2.6191347  3.1319656  1.9686863  1.9347960  1.8302920  4.7671639
    ## 51  4.9660387  5.5306115  3.3937993  5.3734564  4.5876612  3.0932004  3.1844014
    ##            22         23         24         25         26         27         28
    ## 2                                                                              
    ## 3                                                                              
    ## 4                                                                              
    ## 5                                                                              
    ## 6                                                                              
    ## 7                                                                              
    ## 8                                                                              
    ## 9                                                                              
    ## 10                                                                             
    ## 11                                                                             
    ## 12                                                                             
    ## 13                                                                             
    ## 14                                                                             
    ## 15                                                                             
    ## 16                                                                             
    ## 17                                                                             
    ## 18                                                                             
    ## 19                                                                             
    ## 20                                                                             
    ## 21                                                                             
    ## 22                                                                             
    ## 23  3.1664650                                                                  
    ## 24  2.8432529  2.1591156                                                       
    ## 25  1.2612395  3.6673331  3.6614091                                            
    ## 26  1.6392806  2.5873662  2.0953140  2.4786227                                 
    ## 27  1.5577272  2.6326127  2.4459446  1.9782521  1.6734399                      
    ## 28  0.7289413  3.3240820  3.0000679  1.5409693  1.4214510  1.6026422           
    ## 29  1.6048198  2.7725779  2.4309951  1.9329113  1.8534198  1.9984100  1.7956388
    ## 30  2.8411358  2.1557741  2.7751257  3.3734725  2.1135054  1.9983712  2.6586257
    ## 31  7.4083399  5.0870331  5.1408031  8.2924105  6.4109405  6.9488014  7.4985950
    ## 32  5.3010469  2.8738361  3.2503319  6.1186036  4.3504677  4.6366058  5.3677254
    ## 33  6.3262124  3.8415787  4.5498236  7.0245136  5.3334000  5.7793158  6.2890001
    ## 34  5.0674578  3.2441252  2.6490695  5.8678706  4.0421649  4.4720154  5.0349462
    ## 35  2.6784198  1.9340526  1.9281611  3.5361450  1.6855578  2.5652688  2.6139620
    ## 36  0.8813774  3.5926482  3.1893634  1.2723204  1.8163953  1.4549550  0.7509010
    ## 37  3.2764907  2.6762226  1.8335978  4.1637249  2.1378159  3.1911795  3.0958666
    ## 38  2.2928656  5.0562446  4.6141864  2.2189700  3.1938784  2.8156781  2.0895928
    ## 39  1.5793029  2.1088253  2.2183357  2.0929877  1.2256120  1.3746876  1.4965924
    ## 40  3.8157062  0.9223446  2.3052255  4.3281383  3.0588179  3.0834536  3.9635119
    ## 41  4.6223186  2.4025455  4.0506855  4.8154734  4.0026656  3.6040238  4.6071231
    ## 42  1.9161949  3.2571347  3.4795974  1.4996272  2.6283936  2.2058021  2.3451887
    ## 43  4.6830712  1.7830003  3.3460623  4.9558289  4.0354339  3.9897744  4.7879491
    ## 44  7.8056261  5.7685691  5.4685056  8.7057154  7.0527535  7.4663823  7.9496202
    ## 45  2.5664719  1.5932151  2.0199558  2.9556061  2.0318926  2.2984114  2.6334208
    ## 46  8.3845938  5.9779471  5.9037895  9.0925661  7.1541603  7.5046386  8.3044428
    ## 47  5.2783155  3.0225799  2.7913028  5.9470534  4.1410850  4.6004495  5.3582866
    ## 48  5.1038272  2.9615862  2.5531351  5.9308061  4.2096444  4.6294767  5.1955709
    ## 49  5.9203211  3.7252935  3.4006132  6.7426115  4.9591703  5.3460347  5.9384552
    ## 50  2.7217893  1.0775978  1.4500635  3.4476270  2.1469148  2.5220334  2.9315929
    ## 51  3.1702899  4.0131034  4.7513900  2.6875253  4.0471031  3.5198374  3.5482771
    ##            29         30         31         32         33         34         35
    ## 2                                                                              
    ## 3                                                                              
    ## 4                                                                              
    ## 5                                                                              
    ## 6                                                                              
    ## 7                                                                              
    ## 8                                                                              
    ## 9                                                                              
    ## 10                                                                             
    ## 11                                                                             
    ## 12                                                                             
    ## 13                                                                             
    ## 14                                                                             
    ## 15                                                                             
    ## 16                                                                             
    ## 17                                                                             
    ## 18                                                                             
    ## 19                                                                             
    ## 20                                                                             
    ## 21                                                                             
    ## 22                                                                             
    ## 23                                                                             
    ## 24                                                                             
    ## 25                                                                             
    ## 26                                                                             
    ## 27                                                                             
    ## 28                                                                             
    ## 29                                                                             
    ## 30  2.8273946                                                                  
    ## 31  6.8082883  5.8675791                                                       
    ## 32  5.0979705  3.5732252  3.0615106                                            
    ## 33  5.6468883  4.2204725  2.6899261  2.6092106                                 
    ## 34  4.4371660  3.5904770  3.5042977  2.2802849  2.7263731                      
    ## 35  2.1387995  1.9980946  5.0508345  3.4419960  3.9046184  3.0611531           
    ## 36  2.0359531  2.8173428  7.8516701  5.6107752  6.6403358  5.2837145  3.1039322
    ## 37  2.7881987  2.7228721  5.0856332  3.4595319  4.0303280  2.4007808  1.5488025
    ## 38  3.4220879  3.9148115  9.1603571  6.8681049  7.8603295  6.5112906  4.4989553
    ## 39  1.6848334  1.7142878  6.5621439  4.2562560  5.1615893  3.9716152  1.9466797
    ## 40  3.4171998  2.3351509  4.5559798  2.2281704  3.3923566  2.8650537  2.3593372
    ## 41  4.3926346  2.3236736  5.7524703  3.4642785  3.9283332  4.2322129  3.5456212
    ## 42  2.3915134  3.1930371  7.7710517  5.5267997  6.5831761  5.5830260  3.5324966
    ## 43  3.9454597  3.0289382  4.8180504  3.0030932  3.1187601  3.2164587  3.1316464
    ## 44  7.0749882  6.7556427  2.1972343  4.2549098  3.9392047  3.9712561  5.6573639
    ## 45  1.5085142  2.1959935  5.7438304  3.9734281  4.3661689  3.4221527  1.4829928
    ## 46  7.5792916  6.4578309  3.3372413  4.3410465  3.7362557  3.9020269  6.0189369
    ## 47  4.5162206  4.1092190  3.4059249  2.6869396  3.4432423  2.5059817  3.2193526
    ## 48  4.4625475  4.1315661  3.1894207  2.2784904  3.1632632  1.7123712  3.1160268
    ## 49  5.2291150  4.5957528  2.8470227  2.4979739  2.8014631  1.5813269  3.7808453
    ## 50  2.2204210  2.4637010  5.0060383  3.1171011  4.1015586  3.0724349  1.3953993
    ## 51  3.9678315  4.4512297  8.8006617  6.2830700  7.6035297  6.7674915  4.8746976
    ##            36         37         38         39         40         41         42
    ## 2                                                                              
    ## 3                                                                              
    ## 4                                                                              
    ## 5                                                                              
    ## 6                                                                              
    ## 7                                                                              
    ## 8                                                                              
    ## 9                                                                              
    ## 10                                                                             
    ## 11                                                                             
    ## 12                                                                             
    ## 13                                                                             
    ## 14                                                                             
    ## 15                                                                             
    ## 16                                                                             
    ## 17                                                                             
    ## 18                                                                             
    ## 19                                                                             
    ## 20                                                                             
    ## 21                                                                             
    ## 22                                                                             
    ## 23                                                                             
    ## 24                                                                             
    ## 25                                                                             
    ## 26                                                                             
    ## 27                                                                             
    ## 28                                                                             
    ## 29                                                                             
    ## 30                                                                             
    ## 31                                                                             
    ## 32                                                                             
    ## 33                                                                             
    ## 34                                                                             
    ## 35                                                                             
    ## 36                                                                             
    ## 37  3.5341019                                                                  
    ## 38  1.5842443  4.7907049                                                       
    ## 39  1.6939412  2.3725934  3.0857086                                            
    ## 40  4.1546651  2.9231125  5.5583104  2.6736924                                 
    ## 41  4.6979398  4.2932350  5.8059676  3.4055433  2.1481888                      
    ## 42  2.0442536  4.2338007  2.9605939  2.1538796  3.7130541  4.2653641           
    ## 43  4.9869920  3.5749645  6.3375738  3.4014455  1.5187353  2.1378632  4.4206544
    ## 44  8.3142246  5.5202867  9.6520509  7.1491760  5.4423009  6.8816898  8.4153106
    ## 45  2.9463231  2.1895028  4.4117271  1.5990106  2.1926989  3.2695281  2.9431877
    ## 46  8.6009174  5.7332600  9.8995213  7.2593750  5.4113186  6.0931241  8.7927409
    ## 47  5.6447968  3.2715130  7.1144535  4.3561193  2.5904725  4.1774083  5.5463317
    ## 48  5.5305269  2.7833944  6.9577693  4.2264317  2.7221680  4.4959021  5.6870153
    ## 49  6.2690211  3.3108698  7.6242265  4.9351428  3.3885731  4.8292645  6.5295236
    ## 50  3.2831072  2.0961733  4.8084430  1.9906259  1.6484768  3.3765029  3.2149186
    ## 51  3.3613904  5.4606003  3.9974278  3.3978159  4.5649157  4.9169163  2.2747041
    ##            43         44         45         46         47         48         49
    ## 2                                                                              
    ## 3                                                                              
    ## 4                                                                              
    ## 5                                                                              
    ## 6                                                                              
    ## 7                                                                              
    ## 8                                                                              
    ## 9                                                                              
    ## 10                                                                             
    ## 11                                                                             
    ## 12                                                                             
    ## 13                                                                             
    ## 14                                                                             
    ## 15                                                                             
    ## 16                                                                             
    ## 17                                                                             
    ## 18                                                                             
    ## 19                                                                             
    ## 20                                                                             
    ## 21                                                                             
    ## 22                                                                             
    ## 23                                                                             
    ## 24                                                                             
    ## 25                                                                             
    ## 26                                                                             
    ## 27                                                                             
    ## 28                                                                             
    ## 29                                                                             
    ## 30                                                                             
    ## 31                                                                             
    ## 32                                                                             
    ## 33                                                                             
    ## 34                                                                             
    ## 35                                                                             
    ## 36                                                                             
    ## 37                                                                             
    ## 38                                                                             
    ## 39                                                                             
    ## 40                                                                             
    ## 41                                                                             
    ## 42                                                                             
    ## 43                                                                             
    ## 44  5.5928723                                                                  
    ## 45  2.5236428  6.1842836                                                       
    ## 46  5.3161372  3.9035092  6.3767512                                            
    ## 47  3.1344046  4.1037145  3.4377249  3.6859981                                 
    ## 48  3.2008412  3.2839120  3.4309866  3.9633664  1.8135208                      
    ## 49  3.5885114  2.8577364  4.1323010  3.1537125  2.3147618  1.0943410           
    ## 50  2.5686778  5.4582789  1.3579525  6.0763041  2.8931556  2.6568418  3.5574830
    ## 51  5.1453251  9.3742794  4.2434244  9.8832975  6.6689637  6.5736545  7.4573642
    ##            50
    ## 2            
    ## 3            
    ## 4            
    ## 5            
    ## 6            
    ## 7            
    ## 8            
    ## 9            
    ## 10           
    ## 11           
    ## 12           
    ## 13           
    ## 14           
    ## 15           
    ## 16           
    ## 17           
    ## 18           
    ## 19           
    ## 20           
    ## 21           
    ## 22           
    ## 23           
    ## 24           
    ## 25           
    ## 26           
    ## 27           
    ## 28           
    ## 29           
    ## 30           
    ## 31           
    ## 32           
    ## 33           
    ## 34           
    ## 35           
    ## 36           
    ## 37           
    ## 38           
    ## 39           
    ## 40           
    ## 41           
    ## 42           
    ## 43           
    ## 44           
    ## 45           
    ## 46           
    ## 47           
    ## 48           
    ## 49           
    ## 50           
    ## 51  4.2072998

``` r
as.matrix(distancias)[1:5,1:5]
```

    ##          1        2        3        4        5
    ## 1 0.000000 3.201540 2.856863 3.058684 3.188990
    ## 2 3.201540 0.000000 3.005573 2.867418 2.448658
    ## 3 2.856863 3.005573 0.000000 1.167551 2.066377
    ## 4 3.058684 2.867418 1.167551 0.000000 2.524581
    ## 5 3.188990 2.448658 2.066377 2.524581 0.000000

``` r
library(factoextra)
fviz_dist(dist.obj=distancias)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-38-1.png)<!-- -->
Una vez tenemos la matriz de distancias, sobre ella es sobre la que se
realiza el Análisis Cluster.

Para el análisis cluster usaremos la función hclust, donde el primer
argumento será la matriz y el método usado en este caso será ward.D.

``` r
clusterS<-hclust(distancias, method="ward.D")
clusterS
```

    ## 
    ## Call:
    ## hclust(d = distancias, method = "ward.D")
    ## 
    ## Cluster method   : ward.D 
    ## Distance         : euclidean 
    ## Number of objects: 51

La solución de este análisis cluster es vía el dendograma que es la
representación gráfica de los grupos.

Vamos a cortar a una distancia de h=5, ya que no importa cuál elijamos.

``` r
plot(clusterS)
abline(h=6, col="red")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-40-1.png)<!-- -->

La línea de corte es orientativa y la debe determinar el
investigador,por ejemplo si la pusiéramos en ese punto (h=6) nos
resultarían los siguientes grupos(de izquierda a derecha):

Cluster1: formado por los individuos 46,31,44. Cluster2: formado por los
individuos 33,13,14,47,48,49,1,18,32,12,34. Cluster3: formado por los
individuos 36,22,28,42,10,25,51,38,6,21. Cluster4: formado por los
individuos 20,29,26,27,4,39,9,17,30,3,11. Cluster5: formado por los
individuos 19,8,45,15,35,7,50,24,37. Cluster 6: formado por los
individuos 5,16,41,43,2,23,40.

Para saber a que grupo pertenece cada individuo podemos:

``` r
grp<-cutree(clusterS, k=6)
table(grp) 
```

    ## grp
    ##  1  2  3  4  5  6 
    ## 11  7 11 10  9  3

Si por ejemplo quisieramos hacerlo en tres cluster:

``` r
C2<-cutree(clusterS, k=3, h=NULL)
```

o por ejemplo a una distancia concreta:

``` r
C3<-cutree(clusterS, k=NULL, h=8)
C3
```

    ##  [1] 1 2 3 3 2 4 2 2 3 4 3 1 1 1 2 2 3 1 2 3 4 4 2 2 4 3 3 4 3 3 5 1 1 1 2 4 2 4
    ## [39] 3 2 2 4 2 5 2 5 1 1 1 2 4

Otra forma de representar este dendograma es:

``` r
library(graphics)
plot(as.dendrogram(clusterS))
rect.hclust(clusterS, k=6, border=1:6)
grupos<-rect.hclust(clusterS, k=6, border=1:6)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-44-1.png)<!-- -->

``` r
grupos
```

    ## [[1]]
    ## [1] 31 44 46
    ## 
    ## [[2]]
    ##  [1]  1 12 13 14 18 32 33 34 47 48 49
    ## 
    ## [[3]]
    ##  [1]  6 10 21 22 25 28 36 38 42 51
    ## 
    ## [[4]]
    ##  [1]  3  4  9 11 17 20 26 27 29 30 39
    ## 
    ## [[5]]
    ## [1]  7  8 15 19 24 35 37 45 50
    ## 
    ## [[6]]
    ## [1]  2  5 16 23 40 41 43

Comprobamos que lo escrito anteriormente coincide con estos grupos y
efectivamente, lo habíamos descrito correctamente.

Existen diferentes formas de obtener estos dendogramas cargando las
librerias ggplot2, igraph, factorextra.

``` r
library(ggplot2)
library(igraph)
library(factoextra)

fviz_dend(clusterS, cex=1, type=c("rectangle"), ggtheme=theme_gray(), k=6)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-45-1.png)<!-- -->

``` r
fviz_dend(clusterS, cex = 1, type = c("circular"),ggtheme = theme_gray(),k=6)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-45-2.png)<!-- -->

``` r
fviz_dend(clusterS, cex = 1, type = c("phylogenic"),ggtheme = theme_gray(),k=6)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-45-3.png)<!-- -->

Existe otro paquete para realizar análisis cluster que es el paquete
cluster y dentro de este las ordenes diana y agnes.

``` r
library(cluster)
cluster4<-diana(datos, stand=T, metric="euclidean")
print(cluster4)
```

    ## Merge:
    ##       [,1] [,2]
    ##  [1,]  -28  -36
    ##  [2,]   -7  -50
    ##  [3,]   -4  -27
    ##  [4,]   -8  -45
    ##  [5,]  -26  -39
    ##  [6,]  -23  -40
    ##  [7,]   -1  -18
    ##  [8,]  -22  -25
    ##  [9,]  -10    8
    ## [10,]   -3    3
    ## [11,]  -11  -30
    ## [12,]  -34  -49
    ## [13,]    2    4
    ## [14,]    6  -43
    ## [15,]  -17    1
    ## [16,]  -24  -37
    ## [17,]    9  -42
    ## [18,]    7  -12
    ## [19,]  -19   14
    ## [20,]   12  -48
    ## [21,]   10  -20
    ## [22,]  -13  -14
    ## [23,]   -6  -51
    ## [24,]    5  -29
    ## [25,]   13   16
    ## [26,]   15  -38
    ## [27,]   18  -16
    ## [28,]   17  -21
    ## [29,]   -2   19
    ## [30,]  -31  -44
    ## [31,]   25   11
    ## [32,]   21   24
    ## [33,]   31  -15
    ## [34,]   29  -41
    ## [35,]   22  -33
    ## [36,]  -32   20
    ## [37,]   34   -5
    ## [38,]   32   -9
    ## [39,]   23   28
    ## [40,]   33  -35
    ## [41,]   27  -47
    ## [42,]   38   26
    ## [43,]   30  -46
    ## [44,]   41   36
    ## [45,]   44   35
    ## [46,]   42   39
    ## [47,]   37   40
    ## [48,]   45   43
    ## [49,]   47   46
    ## [50,]   48   49
    ## Order of objects:
    ##  [1]  1 18 12 16 47 32 34 49 48 13 14 33 31 44 46  2 19 23 40 43 41  5  7 50  8
    ## [26] 45 24 37 11 30 15 35  3  4 27 20 26 39 29  9 17 28 36 38  6 51 10 22 25 42
    ## [51] 21
    ## Height:
    ##  [1]  1.777184  2.486132  3.170415  4.767520  5.188948  3.972717  2.097119
    ##  [8]  2.722114  5.244481  2.794658  3.914435  7.464023  3.389314  5.071861
    ## [15] 13.308195  3.365084  2.608420  1.725142  2.243149  3.892755  4.000231
    ## [22]  5.714540  1.100234  2.124300  1.392611  3.063297  2.361367  3.573896
    ## [29]  2.063956  3.678313  4.625185  8.279964  1.941733  1.258749  2.762052
    ## [36]  3.601661  1.704802  2.805925  4.076064  4.958310  2.297948  1.003081
    ## [43]  3.078755  5.587041  2.797301  4.540781  1.893342  1.800610  2.455427
    ## [50]  3.347632
    ## Divisive coefficient:
    ## [1] 0.8088905
    ## 
    ## Available components:
    ## [1] "order"  "height" "dc"     "merge"  "diss"   "call"   "data"

``` r
plot(cluster4)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-47-1.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-47-2.png)<!-- -->

``` r
pltree(cluster4)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-48-1.png)<!-- -->

Se pueden usar los métodos gráficos del ggplot2.

``` r
fviz_dend(cluster4, cex=0.6, k=6)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-49-1.png)<!-- -->

``` r
cluster5 <- agnes(x = datos,stand = TRUE, metric = "euclidean", method = "ward"  )
plot(cluster5)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-50-1.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-50-2.png)<!-- -->

Podemos diferenciar en este caso 5 grupos.

``` r
fviz_dend(cluster5,cex= 0.5, k= 5, palette="jco")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-51-1.png)<!-- -->

Es útil hacer el gráfico de los grupos resultantes:

``` r
fviz_cluster(list(data=datos[,-1], cluster=grp))
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-52-1.png)<!-- -->

La función agnes también puede obtener el coeficiente de aglomeración,
que mide la cantidad de estructura de agrupamiento encontrada (los
valores más cercanos a 1 sugieren una estructura de agrupación fuerte).

``` r
m <-c("average","single", "complete","ward") 
names(m)<-c("average","single", "complete","ward") 
ac <-function(x){ 
  agnes(datos, method= x)$ac 
  } 
lapply(m,ac)
```

    ## $average
    ## [1] 0.7170983
    ## 
    ## $single
    ## [1] 0.5913664
    ## 
    ## $complete
    ## [1] 0.8741794
    ## 
    ## $ward
    ## [1] 0.9205254

Por lo tanto el mejor método que deberíamos usar es el método de Ward.

Una opción para determinar si la solución es correcta es tomar varios
métodos de análisis y comparar si las solución por diferentes métodos es
la misma.

Vamos a usar la libreria dendextend.

``` r
library(dendextend)
clusteraverage<-hclust(distancias, method ="average")#clustervecinomáspróximo 
clusterward.D <-hclust(distancias, method ="ward")#clustermetododewardD2 
```

    ## The "ward" method has been renamed to "ward.D"; note new "ward.D2"

``` r
plot(clusteraverage)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-54-1.png)<!-- -->

``` r
plot(clusterward.D)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-54-2.png)<!-- -->

``` r
#creamoslos2dendogramas 
dendograma1<-as.dendrogram(clusteraverage)
dendograma2<-as.dendrogram(clusterward.D) 
#listacon los dos dendogramas 
listadendogramas <-dendlist(dendograma1,dendograma2) 
dendlist(dendograma1,dendograma2) %>% 
  untangle(method= "step1side") %>% # 
  tanglegram()
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-55-1.png)<!-- --> En
el caso de que lo siguiente nos de 1 serían exactamente iguales, que en
este caso ya vimos que no viendo el gráfico.

``` r
dendlist(dendograma1,dendograma2) %>% untangle(method= "step1side") %>% entanglement()
```

    ## [1] 0.08910512

### Número optimo de cluster.

Para determinar el número óptimo de cluster existen varios
procedimientos además del sentido común y el conocimiento que se tenga
del estudio.

-El dendograma: representación distintas etapas, y distancia a la que se
producen las agrupaciones de los clústeres.

``` r
library(clValid) 
comparar <- clValid(datos[,-1], nClust = 2:6, clMethods = c("hierarchical","kmeans","pam", "diana"), method = "average", validation = "stability") 
```

    ## Warning in clValid(datos[, -1], nClust = 2:6, clMethods = c("hierarchical", :
    ## rownames for data not specified, using 1:nrow(data)

``` r
summary(comparar)
```

    ## 
    ## Clustering Methods:
    ##  hierarchical kmeans pam diana 
    ## 
    ## Cluster sizes:
    ##  2 3 4 5 6 
    ## 
    ## Validation Measures:
    ##                             2           3           4           5           6
    ##                                                                              
    ## hierarchical APN       0.0680      0.1374      0.4093      0.1733      0.1970
    ##              AD   180964.8072 167747.4245 163748.8075 136418.3344 132350.2971
    ##              ADM   40611.3358  34511.5343  76437.1565  46839.8648  49257.5597
    ##              FOM   47105.6680  43368.8186  40338.2811  40408.4084  39991.5311
    ## kmeans       APN       0.1732      0.0944      0.2822      0.2950      0.3196
    ##              AD   168767.6714 135287.0404 136278.2641 129659.7976 122316.2468
    ##              ADM   53991.1666  18898.8456  58450.6856  58785.1085  55571.0095
    ##              FOM   42388.0379  38024.6448  37143.9893  36364.2650  36777.8603
    ## pam          APN       0.1090      0.2056      0.2001      0.1486      0.1890
    ##              AD   160746.2984 142602.7976 132070.9344 117547.8093 114870.0127
    ##              ADM   25574.0346  41249.4838  34146.0164  22288.9688  30855.1601
    ##              FOM   42593.9939  38326.0623  37424.9544  35365.8084  35760.0556
    ## diana        APN       0.0908      0.1201      0.1797      0.2112      0.2316
    ##              AD   164886.4377 147174.7943 132219.9022 128137.9298 120644.4008
    ##              ADM   21570.3122  41966.9746  29100.9006  39078.5587  37598.3082
    ##              FOM   43560.0202  39967.9965  36700.0400  36822.6614  36259.0783
    ## 
    ## Optimal Scores:
    ## 
    ##     Score      Method       Clusters
    ## APN      0.068 hierarchical 2       
    ## AD  114870.013 pam          6       
    ## ADM  18898.846 kmeans       3       
    ## FOM  35365.808 pam          5

``` r
optimalScores(comparar)
```

    ##            Score       Method Clusters
    ## APN 6.802896e-02 hierarchical        2
    ## AD  1.148700e+05          pam        6
    ## ADM 1.889885e+04       kmeans        3
    ## FOM 3.536581e+04          pam        5

Por estos métodos podríamos decidir distintos grupos de clústeres.

Luego podemos representar el gráfico de sedimentación, que relaciona la
variabilidad entre clústeres con el número de clústeres. Pues bien, el
número óptimo de conglomerados es el correspondiente al codo o comienzo
del área de sedimentación del gráfico.

``` r
plot(comparar)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-58-1.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-58-2.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-58-3.png)<!-- -->![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-58-4.png)<!-- -->

Índices para determinarlo: otro forma de hacerlo es con la library
NbClyster con nbos proporciona el numero óptimo de cluster.

``` r
library(NbClust)
NC<-NbClust(scale(datos[,-1]),distance="euclidean",min.nc=2,max.nc=6, method="average",index="alllong")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-59-1.png)<!-- -->

    ## *** : The Hubert index is a graphical method of determining the number of clusters.
    ##                 In the plot of Hubert index, we seek a significant knee that corresponds to a 
    ##                 significant increase of the value of the measure i.e the significant peak in Hubert
    ##                 index second differences plot. 
    ## 

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-59-2.png)<!-- -->

    ## *** : The D index is a graphical method of determining the number of clusters. 
    ##                 In the plot of D index, we seek a significant knee (the significant peak in Dindex
    ##                 second differences plot) that corresponds to a significant increase of the value of
    ##                 the measure. 
    ##  
    ## ******************************************************************* 
    ## * Among all indices:                                                
    ## * 10 proposed 2 as the best number of clusters 
    ## * 6 proposed 3 as the best number of clusters 
    ## * 2 proposed 4 as the best number of clusters 
    ## * 4 proposed 5 as the best number of clusters 
    ## * 5 proposed 6 as the best number of clusters 
    ## 
    ##                    ***** Conclusion *****                            
    ##  
    ## * According to the majority rule, the best number of clusters is  2 
    ##  
    ##  
    ## *******************************************************************

Acorde a la mayoría, el mejor número de cluster es 2.

``` r
NC$All.index
```

    ##       KL      CH Hartigan     CCC    Scott     Marriot   TrCovW   TraceW
    ## 2 4.2203 33.1911  11.0703 -2.6160  56.9561 48229058148 395.0682 238.4685
    ## 3 7.7046 25.3519   2.8680 -3.7701  85.4060 62118979573 382.1147 194.5216
    ## 4 0.6318 18.4740   3.8056 -5.6065 107.1212 72141336976 357.4855 183.5543
    ## 5 4.2843 15.5899   1.8957 -6.8117 135.3716 64779279756 344.4892 169.8053
    ## 6 0.0209 13.0745  17.2170 -8.3651 151.9282 67423114416 300.5252 163.0843
    ##   Friedman  Rubin Cindex     DB Silhouette   Duda Pseudot2  Beale Ratkowsky
    ## 2  14.7621 1.6774 0.3911 0.9976     0.3799 0.7657  11.6268 1.5756    0.4392
    ## 3  18.4619 2.0563 0.4480 1.0192     0.2637 0.8592   1.4744 0.7793    0.4067
    ## 4  20.2625 2.1792 0.4462 0.9158     0.2431 0.6556   4.2025 2.4679    0.3621
    ## 5  23.5784 2.3556 0.4412 0.9354     0.2193 0.7262   0.7540 1.3284    0.3338
    ## 6  24.4916 2.4527 0.4407 0.8324     0.2127 0.6606  17.4664 2.6375    0.3110
    ##       Ball Ptbiserial     Gap   Frey McClain  Gamma   Gplus      Tau   Dunn
    ## 2 119.2343     0.5900 -0.2380 0.8046  0.3085 0.6985 43.4384 201.2800 0.2739
    ## 3  64.8405     0.6333 -0.9277 0.7162  0.4709 0.7665 36.9529 242.5992 0.3043
    ## 4  45.8886     0.6357 -1.3654 1.5201  0.4839 0.7741 35.8275 245.6110 0.3058
    ## 5  33.9611     0.6333 -1.5769 3.5676  0.5082 0.7779 35.3271 247.5027 0.3058
    ## 6  27.1807     0.6317 -2.0423 1.4092  0.5134 0.7765 35.5710 247.1373 0.3058
    ##   Hubert SDindex Dindex   SDbw
    ## 2 0.0050  0.9104 2.0506 0.6202
    ## 3 0.0060  1.1048 1.8790 0.6110
    ## 4 0.0064  1.0085 1.8119 0.4401
    ## 5 0.0070  1.0695 1.7397 0.3738
    ## 6 0.0070  0.8913 1.6866 0.2335

``` r
NC$Best.nc
```

    ##                     KL      CH Hartigan    CCC   Scott     Marriot  TrCovW
    ## Number_clusters 3.0000  2.0000   6.0000  2.000  3.0000           5  6.0000
    ## Value_Index     7.7046 33.1911  15.3213 -2.616 28.4499 10005891881 43.9641
    ##                  TraceW Friedman   Rubin Cindex     DB Silhouette   Duda
    ## Number_clusters  3.0000   3.0000  3.0000 2.0000 6.0000     2.0000 2.0000
    ## Value_Index     32.9797   3.6998 -0.2561 0.3911 0.8324     0.3799 0.7657
    ##                 PseudoT2  Beale Ratkowsky    Ball PtBiserial    Gap Frey
    ## Number_clusters   2.0000 2.0000    2.0000  3.0000     4.0000  2.000    1
    ## Value_Index      11.6268 1.5756    0.4392 54.3938     0.6357 -0.238   NA
    ##                 McClain  Gamma   Gplus      Tau   Dunn Hubert SDindex Dindex
    ## Number_clusters  2.0000 5.0000  5.0000   5.0000 4.0000      0  6.0000      0
    ## Value_Index      0.3085 0.7779 35.3271 247.5027 0.3058      0  0.8913      0
    ##                   SDbw
    ## Number_clusters 6.0000
    ## Value_Index     0.2335

``` r
NC$Best.partition
```

    ##  [1] 1 1 1 1 1 1 1 1 1 1 1 1 2 2 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 1 1 1 1
    ## [39] 1 1 1 1 1 2 1 2 2 2 2 1 1

El criterio del gap, similar al método del codo, tiene como finalidad
encontrar la mayor diferencia o distancia entre los diferentes grupos de
elementos que se van formando en el proceso de clusterización y que se
representan normalmente en un dendrograma. El máximo del gráfico de
diferencias vs. el numero de clusteres indica el numero optimo de
clusteres.

``` r
library("factoextra")
p1 <- fviz_nbclust(datos[,-1], FUN = hcut , method = "wss", k.max = 5) + ggtitle("Elbow") 

p2 <- fviz_nbclust(datos[,-1], FUN = hcut, method = "silhouette", k.max = 3) + ggtitle("Silhouette") 

p3 <- fviz_nbclust(datos[,-1], FUN =hcut, method = "gap_stat", k.max = 5) + ggtitle("Gap") 
p1
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-63-1.png)<!-- -->

``` r
p2
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-64-1.png)<!-- -->

``` r
p3
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-65-1.png)<!-- -->

Otro método es el índice de dunn que es el cociente entre la mínima
distancia intergrupos y la máxima distancia intragrupos. A mayor índice,
mayor calidad de clusterización.

``` r
grp2 <-cutree(clusterS,k= 2) 
grp3 <-cutree(clusterS,k= 3) 
grp4 <-cutree(clusterS,k= 4) 
grp5 <-cutree(clusterS,k= 5) 
gr6<-cutree(clusterS,k=6)
d2<-dunn(distancias,grp2) 
d3<-dunn(distancias,grp3) 
d4<-dunn(distancias,grp4) 
d5<-dunn(distancias,grp5) 
d6<-dunn(distancias, gr6)

medidasdum<-cbind(d2,d3,d4,d5,d6) 
medidasdum
```

    ##             d2        d3        d4        d5        d6
    ## [1,] 0.2446751 0.2434909 0.2434909 0.2903134 0.2695728

En este caso eligiríamos 5 grupos.

### Idoneidad del modelo

``` r
coecof<-cophenetic(clusterS)
cor(distancias, coecof)
```

    ## [1] 0.6018868

Cuanto mayor sea este coeficiente mejor será el análisis. Por ejemplo si
queremos comparar diferentes métodos podemos hacer:

``` r
dend1 <-hclust(distancias, method= "complete") 
dend2 <-hclust(distancias, method= "single") 
dend3 <-hclust(distancias, method= "average") 
dend4 <-hclust(distancias, method= "centroid") 
dend5 <-hclust(distancias, method= "ward.D2") 
plot(dend1)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-68-1.png)<!-- -->

``` r
plot(dend2)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-69-1.png)<!-- -->

``` r
plot(dend3)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-70-1.png)<!-- -->

``` r
plot(dend4)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-71-1.png)<!-- -->

``` r
plot(dend5)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-72-1.png)<!-- -->

``` r
coecof<-cophenetic(clusterS)
coecof1<-cophenetic(dend1)
coecof2<-cophenetic(dend2)
coecof3<-cophenetic(dend3)
coecof4<-cophenetic(dend4)
coecof5<-cophenetic(dend5)
list(c("wardD2",cor(distancias,coecof)), c("complete",cor(distancias,coecof1)), c("single",cor(distancias,coecof2)), c("average",cor(distancias,coecof3)), c("centroid",cor(distancias,coecof4)), c("ward.D2",cor(distancias,coecof5)))
```

    ## [[1]]
    ## [1] "wardD2"            "0.601886780027783"
    ## 
    ## [[2]]
    ## [1] "complete"          "0.653493178018462"
    ## 
    ## [[3]]
    ## [1] "single"            "0.672595857527593"
    ## 
    ## [[4]]
    ## [1] "average"           "0.697830465544964"
    ## 
    ## [[5]]
    ## [1] "centroid"          "0.713117894174863"
    ## 
    ## [[6]]
    ## [1] "ward.D2"           "0.595651975200316"

El más alto es el del centroid.

``` r
plot(dend4)
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-74-1.png)<!-- -->

``` r
fviz_dend(dend4,cex= 1,type= c("rectangle"),ggtheme= theme_gray(),k=4)
```

    ## Warning in get_col(col, k): Length of color vector was shorter than the number
    ## of clusters - color vector was recycled

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-75-1.png)<!-- -->

``` r
fviz_dend(dend4,cex= 1,type= c("circular"),ggtheme= theme_gray(),k=4)
```

    ## Warning in get_col(col, k): Length of color vector was shorter than the number
    ## of clusters - color vector was recycled

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-76-1.png)<!-- -->

Si calculamos las correlaciones entre estas salidas podemos ver el grado
de similitud entre las posibles soluciones.

``` r
d <- as.dendrogram(hclust(distancias, method = "ward.D2") ) 
d1 <- as.dendrogram(hclust(distancias,method = "complete") ) 
d2 <- as.dendrogram(hclust(distancias,method = "single") ) 
d3 <- as.dendrogram(hclust(distancias,method = "average") ) 
d4 <- as.dendrogram(hclust(distancias,method = "centroid")) 
d5 <- as.dendrogram(hclust(distancias,method = "ward.D")) 
dend_list <- dendlist("ward.d"=d, "Complete" = d1, "Single" = d2, "Average" = d3, "Centroid" = d4, "ward.D"=d5) 
correlaciones <- cor.dendlist(dend_list) 
round(correlaciones, 2)
```

    ##          ward.d Complete Single Average Centroid ward.D
    ## ward.d     1.00     0.78   0.41    0.67     0.32   0.93
    ## Complete   0.78     1.00   0.55    0.88     0.46   0.70
    ## Single     0.41     0.55   1.00    0.65     0.88   0.40
    ## Average    0.67     0.88   0.65    1.00     0.63   0.67
    ## Centroid   0.32     0.46   0.88    0.63     1.00   0.33
    ## ward.D     0.93     0.70   0.40    0.67     0.33   1.00

``` r
library(corrplot)
corrplot(correlaciones, "pie", "lower")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-78-1.png)<!-- -->

### Mapas de calor

``` r
heatmap(scale(datos[,-1]),scale ="row")
```

![](Análisis-Cluster_files/figure-gfm/unnamed-chunk-79-1.png)<!-- -->
