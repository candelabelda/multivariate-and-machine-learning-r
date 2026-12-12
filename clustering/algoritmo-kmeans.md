Entrega Tema 5
================
María Candelaria Belda Rodríguez

# Definición breve de cada algortimo:

### Forgy

El algoritmo Forgy es un metodo de inicializacion para algoritmos de
agrupamiento como K-means. Su operación es sencilla: selecciona de
manera aleatoria K puntos de datos para ser los centroides iniciales de
los K grupos. Estos centroides Forgy son puntos seleccionados al azar.
Este enfoque ofrece un inicio rápido y sencillo del algoritmo de
agrupamiento, pero puede ser sensible a la elección inicial de
centroides y no garantiza la convergencia hacia el mejor resultado
global.

### McQueen

Este algoritmo también conocido como K-means++, es una mejora del
algoritmo K-means para la inicialización de centroides. Dicho metodo es
iterativo pues de lo que trata es de “distribuir los datos en k clusters
de un modo tal que la suma residual de cuadrados de la solución
alcanzada al final del proceso sea mínima”, es decir, que trata de
reducir a la mínima expresión el cálculo de la distancia existente entre
los puntos de cada uno de los grupos y sus respectivos centroides. Este
método tiende a converger más rápido y produce una mejor solución
inicial, lo que puede llevar a resultados más consistentes y eficientes.

### Hartigan y Wong

El algoritmo Hartigan-Wong comienza seleccionando aleatoriamente k
objetos del conjunto de datos como centroides iniciales. Luego, asigna
cada observación al centroide más cercano utilizando la distancia
euclidiana. Después, para cada uno de los k clusters, actualiza
iterativamente el centroide minimizando la suma total de cuadrados
dentro del cluster. Este proceso se repite hasta que las asignaciones de
los clusters dejen de cambiar o se alcance un número máximo de
iteraciones (por defecto, en R es 10).

### Lloyd

Este algoritmo empieza eligiendo k observaciones del conjunto de datos y
los denomina como centroides iniciales. Para el resto de observaciones
calcula la distancia entre ese dato y uno de los centroides. Una vez
calculada se asigna cada uno de estos datos al centroide cuya distancia
euclidea sea minima. Ahora se calcula el nuevo centroide de cada grupo
basandose en las nuevas observaciones y repetiremos el proceso hasta que
no haya reasignaciones de puntos a clusters distintos.

# Diferencias entre los algortimos

### Inicialización

- Forgy: Selecciona k centroides iniciales al azar del conjunto de datos
- McQueen: Toma los primeros k elementos del conjunto de datos como
  centroides iniciales.
- Hartigan y Wong: Selecciona de manera aleatoria del conjunto de datos
  completo(utilizando el metodo de inicializacion de Forgy u otro
  método)
- LLoyd: Selecciona los centroides iniciales de manera aleatoria o bien
  mediante una estrategia que garantice su dispersión en el espacio
  n-dimensional.

### Asignación de objetos a clusters

- Forgy yMcQueen: Asignan cada objeto al centroide más cercano en el
  orden del conjunto de datos.
- Hartigan y Wong: Asigna a su centroide mas cercano segun alguna medida
  de distancia; permite cambiar un punto de cluster si durante las
  iteraciones encuentra uno más cercano.
- LLoyd: Asignación del objeto al centroide mas cercano, segun alguna
  medida de distancia(por ejemplo; distancia euclidea)

### Cálculo de nuevos centroides

- Forgy, McQueen, Hartigan y Lloyd: Calculan los nuevos centroides como
  la media de los objetos asignados a cada cluster.

### Convergencia

- Forgy, McQueen, Lloyd: Alternan los pasos de asignación y cálculo de
  centroides hasta un criterio de parada; como cuando los centroides
  dejan de cambiar significativamente entre iteraciones o cuando se
  alcanza un maximo de iteraciones.
- Hartigan y Wong: Se hace lo mismo que el resto pero mejora su
  capacidad de convergencia y su eficiencia computacional. .

En resumen, la principal diferencia radica en la inicialización de los
centroides, pero el algoritmo básico de asignación de objetos al
centroide más cercano y recálculo de centroides es común a todos ellos.

# Ejercicio propuesto con una base de datos buscada

``` r
#Eleccion de los datos procedentes del INE, que explica algunas variables socioeconómicas y nos quedamos con los datos a nivel autonómico.
#Exactamente seleccionamos la variable tasa de emigración, actividad y empleo.

load("conglomerados.RData")
datos<-ccaa[,c(2,3,4)]
datos
```

    ##                       tasaem tasaact tasaemp
    ## Andaluc\xeda        5.750006   59.35   39.03
    ## Arag\xf3n           9.400895   58.68   47.73
    ## Asturias            7.617976   51.63   40.90
    ## Baleares           11.927219   63.23   51.29
    ## Canarias            6.965184   61.55   42.42
    ## Cantabria           9.981571   56.16   45.82
    ## Castilla-Le\xf3n   10.644586   54.91   43.77
    ## Castilla-La Mancha 16.596133   58.73   41.99
    ## Catalu\xf1a         5.084221   62.61   50.16
    ## ComValenciana       7.137555   58.96   45.11
    ## Extremadura         9.788992   55.50   38.87
    ## Galicia             5.375503   53.47   42.31
    ## Madrid              9.002980   64.82   53.15
    ## Murcia              8.715984   61.08   44.43
    ## Navarra             8.629264   59.55   50.66
    ## Pa\xeds Vasco       5.961146   57.76   48.17
    ## Rioja              12.903135   59.19   49.03
    ## Ceuta              26.074395   60.82   41.08
    ## Melilla            26.379523   55.65   39.23

``` r
#Se tipifican cuando las escalas son muy distintas y en este caso todas varian mas o menos igual, por tanto no tipificamos
#Si lo hubieramos tipificado no es necesario aplicar los logaritmos, por tanto vemos como quedaría.

#codigo para tipificar si fuera necesario
#centro<-colMeans(datos)
#desvt<-as.vector(sqrt(diag(var(datos))))
#datos<-scale(datos,center=centro,scale=desvt)

#Representacion tridimensional de los datos
library(scatterplot3d)
scatterplot3d(datos, type="h",highlight.3d=TRUE,angle=55,scale.y=0.7,pch=16)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

``` r
#Representacion tridimensional a traves de logaritmos; al haberlos representados veremos mucha masa de puntos muy bajos y otros muy altos.
library(scatterplot3d)
scatterplot3d(log(datos$tasaem),log(datos$tasaact),log(datos$tasaemp),
              type="h",highlight.3d=TRUE,angle=55,scale.y=0.7,pch=16)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-1-2.png)<!-- -->

``` r
#Cargar el paquete cluster que permite utilizar el algoritmo k-medias
library(cluster)

#Eleccion del valor optimo de k
BCSS<-double()
WCSS<-double()
TCSS<-double()
propB<-double()
propW<-double()
for(i in 1:10){
  
  BCSS[i]<-kmeans(datos,centers=i,iter.max=50,
                  nstart=10,algorithm='Hartigan-Wong')$betweenss
  WCSS[i]<-kmeans(datos,centers=i,iter.max=50,
                  nstart=10,algorithm='Hartigan-Wong')$tot.withinss
  TCSS[i]<-kmeans(datos,centers=i,iter.max=50,
                  nstart=10,algorithm='Hartigan-Wong')$totss
  
  propB[i]<-(BCSS[i]/TCSS[i])*100
  propW[i]<-(WCSS[i]/TCSS[i])*100
  
}
valoresk<-c(1:10)
BCSS
```

    ##  [1] -4.547474e-13  6.017431e+02  8.868402e+02  9.754675e+02  1.039711e+03
    ##  [6]  1.093239e+03  1.121848e+03  1.144893e+03  1.169382e+03  1.185465e+03

``` r
WCSS
```

    ##  [1] 1254.43486  652.69173  367.59469  278.96735  214.72398  161.19617
    ##  [7]  132.58723  109.54163   85.05304   68.96946

``` r
TCSS
```

    ##  [1] 1254.435 1254.435 1254.435 1254.435 1254.435 1254.435 1254.435 1254.435
    ##  [9] 1254.435 1254.435

``` r
propB
```

    ##  [1] -3.625117e-14  4.796926e+01  7.069639e+01  7.776151e+01  8.288281e+01
    ##  [6]  8.714990e+01  8.943052e+01  9.126765e+01  9.321981e+01  9.450195e+01

``` r
propW
```

    ##  [1] 100.000000  52.030739  29.303610  22.238489  17.117188  12.850103
    ##  [7]  10.569479   8.732349   6.780188   5.498050

``` r
plot(valoresk,WCSS,type="b")
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-1-3.png)<!-- -->

``` r
#Tenemos las k y las sumas de cuadrados dentro de cada grupo(WCSS) -> Observamos que a cada vez que aumentamos k la suma de cuadrados disminuye, de k=4 en adelante no me interesa porque vemos como varia muy poco; se produce un codo en la 3 componente, por tanto nos quedamos con k =3

plot(valoresk,propB,type="b")
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-1-4.png)<!-- -->

``` r
#Tenemos las k y la proporcion de suma de cuadrados entre grupos/suma de cuadrados total(propb) -> observamos como cada vez que va aumentando k la propb va aumentando tambien.

plot(valoresk,propW,type="b")
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-1-5.png)<!-- -->

``` r
#Tenemos las k y las propw, va disminuyendo cada vez q aumenta la k -> k=3 (donde se produce un codo)



#Elegimos el k-optimo basandonos en todos los graficos; en el que encontramos el codo que es en k=3.

#Algoritmo k-medias definitivo
datos_k3<-kmeans(datos,centers=3,iter.max=50,
                    nstart=10,algorithm='Hartigan-Wong')

#Clustering vectors indica a que cluster pertenece cada observacion(cada comunidad).

datos_k3$size #Tamaños de los clusters
```

    ## [1] 3 9 7

``` r
datos_k3$centers #Centros de los clusters; valores mas representativos de cada cluster
```

    ##      tasaem  tasaact  tasaemp
    ## 1 23.016684 58.40000 40.76667
    ## 2  7.997484 56.95667 42.51778
    ## 3  8.986980 60.83429 50.02714

``` r
#Si miramos tasaem vemos como el cluster mas representativo es el 1, fijandonos en tasaact el mas representativo es el 3, y basandonos en tasaemp el mas representativo es el 3 tambien.


#Algoritmos k-medias alternativos
datos_k3_alt<-kmeans(datos,centers=3,iter.max=50,
                       nstart=10,algorithm='Lloyd')
datos_k3_alt2<-kmeans(datos,centers=3,iter.max=50,
                       nstart=10,algorithm='Forgy')
datos_k3_alt3<-kmeans(datos,centers=3,iter.max=50,
                       nstart=10,algorithm='MacQueen')


#Al haber ejecutado estos otros algoritmos, los tamaños de los cluster cambiarán de orden y por tanto los centros tambien cambiaran dependiendo del tamaño de los cluster. 


#representación de los datos crudos

scatterplot3d(datos[,"tasaem"],datos[,"tasaact"],datos[,"tasaemp"],
              color=datos_k3$cluster,type="h",highlight.3d=FALSE,angle=55,
              scale.y=0.7,pch=16)

legend("topright", legend = unique(datos_k3$cluster), col = unique(datos_k3$cluster), pch = 16)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-1-6.png)<!-- -->

``` r
#Los datos están agrupados segun su cluster, por lo que podemos decir que las observaciones que pertenecen a esos grupos son similares entre si en terminos de las variables trabajadas.

#Representacion datos logaritmicos

scatterplot3d(log(datos[,"tasaem"]),log(datos[,"tasaact"]),log(datos[,"tasaemp"]),
              color=datos_k3$cluster,type="h",highlight.3d=FALSE,angle=55,
              scale.y=0.7,pch=16)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-1-7.png)<!-- -->

``` r
#Se aprecia lo mismo lo único que con algunos muy altos y otros muy bajos.


#Representacion de los cluster

clusplot(datos, datos_k3$cluster,color=T,shade=T,labels=4,lines=0,diss=F)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-1-8.png)<!-- -->

``` r
#Vemos como hay un cluster; el 3 que está mas alejado del resto, y además vemos como hay dos cluster que son similares.
#Comparando cluster 1 y 3; vemos como los puntos que están dentro de la región azul; se caracterizan como puntos(cluster 1) ya que su distancia al centro del cluster 1 es más pequeña que la distancia al centro del cluster 3.
#Dicha conclusion debe coincidir con la interpretación de los datos crudos y de la interpretación de los centros del algortimo kmedias.(datos_k3$centers)
```

# Ejercicio propuesto del Tema 5 (5.1)

#### Realizar un AC de los datos anteriores pero tipificado en primer lugar por el rango de las variables para eliminar la influencia de la variable periodo que es muy grande, de la forma:

``` r
library(HSAUR2)
```

    ## Warning: package 'HSAUR2' was built under R version 4.5.3

    ## Cargando paquete requerido: tools

``` r
data("planets", package="HSAUR2")

#Tipificamos las variables para evitar la influencia de la variable periodo debido a que es muy grande

rango=apply(planets,2,max)-apply(planets,2,min)
planetas=scale(planets,center=FALSE,scale=rango)

#Representamos las variables sin considerar logaritmo.
library("scatterplot3d")
scatterplot3d(planetas[,1],planetas[,2],planetas[,3],xlab="log(variablemass",ylab="log(variableperiod)",zlab="log(variableeccen)",type="h",highlight.3d = T,angle=55,scale.y = 0.7,pch=16)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

``` r
#Representamos las variables de los planetas, considerando el logaritmo para obtener una escala adecuada (ahora aparecerán representados de forma que habrán algunos muy altos y otros muy bajos)

library("scatterplot3d")
scatterplot3d(log(planetas[,1]),log(planetas[,2]),log(planetas[,3]),xlab="log(variablemass",ylab="log(variableperiod)",zlab="log(variableeccen)",type="h",highlight.3d = T,angle=55,scale.y = 0.7,pch=16)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-2-2.png)<!-- -->

``` r
#Como no se aprecian clusters en los planetas, utilizamos el algoritmo kmedias.

library("cluster")
BCSS<-double()
WCSS<-double()

TCSS<-double()
propB<-double()
propW<-double()
for(i in 1:10){
  
  BCSS[i]<-kmeans(planetas,centers=i,iter.max=50,
                  nstart=10,algorithm='Hartigan-Wong')$betweenss
  WCSS[i]<-kmeans(planetas,centers=i,iter.max=50,
                  nstart=10,algorithm='Hartigan-Wong')$tot.withinss
  TCSS[i]<-kmeans(planetas,centers=i,iter.max=50,
                  nstart=10,algorithm='Hartigan-Wong')$totss
  
  propB[i]<-(BCSS[i]/TCSS[i])*100
  propW[i]<-(WCSS[i]/TCSS[i])*100
  
}
valoresk<-c(1:10)
BCSS
```

    ##  [1] 1.065814e-14 4.771862e+00 7.025410e+00 7.932642e+00 8.857173e+00
    ##  [6] 9.335761e+00 9.634449e+00 9.953550e+00 1.024314e+01 1.041514e+01

``` r
WCSS
```

    ##  [1] 12.287252  7.515389  5.261842  4.354609  3.430078  2.951491  2.593281
    ##  [8]  2.268229  2.079038  1.817420

``` r
TCSS
```

    ##  [1] 12.28725 12.28725 12.28725 12.28725 12.28725 12.28725 12.28725 12.28725
    ##  [9] 12.28725 12.28725

``` r
propB
```

    ##  [1] 8.674146e-14 3.883588e+01 5.717641e+01 6.455994e+01 7.208425e+01
    ##  [6] 7.597924e+01 7.841013e+01 8.100713e+01 8.336393e+01 8.476380e+01

``` r
propW
```

    ##  [1] 100.00000  61.16412  42.82359  35.44006  27.91575  24.02076  21.10546
    ##  [8]  18.46002  16.92029  14.79110

``` r
plot(valoresk,WCSS,type="b")
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-2-3.png)<!-- -->

``` r
plot(valoresk,propB,type="b")
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-2-4.png)<!-- -->

``` r
plot(valoresk,propW,type="b")
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-2-5.png)<!-- -->

``` r
#Finalmente vemos el codo en k=3, por tanto elegimos k=3. 
#Aplicamos el aklgoritmo kmedias para k=3. 

planetaskmeans3=kmeans(planetas,centers=3,iter.max=50,nstart=10,algorithm='Hartigan-Wong')

planetaskmeans3$size #Tamaños de los clusters
```

    ## [1] 14 34 53

``` r
planetaskmeans3$centers #Centros de los clusters; valores mas representativos de cada cluster
```

    ##         mass     period     eccen
    ## 1 0.60560786 0.31606632 0.3953614
    ## 2 0.16777347 0.11500361 0.5343613
    ## 3 0.09576256 0.07984122 0.1315524

``` r
#representamos los datos sabiendo a que cluster pertenecen cada uno
scatterplot3d(log(planetas[,1]),log(planetas[,2]),log(planetas[,3]),color=planetaskmeans3$cluster,type="h",highlight.3d = F,angle=55,scale.y = 0.7,pch=16)
legend("topright", legend = unique(planetaskmeans3$cluster), col = unique(planetaskmeans3$cluster), pch = 16)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-2-6.png)<!-- -->

``` r
#Finalmente concluimos que el cluster 1 está formado por 14 exoplanetas de gran masa, eccen, y periodo. 
#El cluster 2 formados por 34 exoplanetas de masa intermedia, periodos no muy laegos y una gran eccen(excentricidad).
#Por ultimo el cluster 3, esta formado por 53 planetas que presentan una masa pequeña y mediana, con bajos periodos y bajas excentricidades. Mas diferentes que el resto.

#Representamos graficamente los clusters
clusplot(planetas, planetaskmeans3$cluster,color=T,shade=T,labels=4,lines=0,diss=F)
```

![](algoritmo-kmeans_files/figure-gfm/unnamed-chunk-2-7.png)<!-- -->

``` r
#Vemos como los 3 clusters estan mas o menos igual de cercanos, las observaciones del cluster 2 que son circulos se deben a que su distancia al centro del cluster 1 es menor que al centro del cluster 2, y lo mismo podemos decir de los + que aparecen en el cluster 2, sus distancias son menores al centro del cluster 3 que al del cluster 2. 
```
