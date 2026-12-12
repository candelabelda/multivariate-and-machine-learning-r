Práctica 4
================
María Candelaria Belda Rodríguez
2025-10-19

### Práctica 4: Escalamiento Multidimensional (MDS)

## Ejercicio 1

1.1. Interpreta los resultados obtenidos

``` r
library(cluster.datasets)
data("airline.distances.1966")
rownames(airline.distances.1966) <- airline.distances.1966$code
airline.distances.1966$code <- NULL 
#Grafica un mapa de calor de las distancias
heatmap(as.matrix(airline.distances.1966),symm = TRUE)
```

![](mds_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

Con este mapa interpretamos la correlación entre las distintas ciudades.
Por ejemplo podemos interpretar que las ciudades SY y ME forman un grupo
con alta correlación, ya que forman colores claros, mientras que igual
SY y ME con AZ, forman un grupo con correlación baja. Cuanto más claro
el color, más positiva y fuerte es la relación entre las variables
dentro de ese grupo.

``` r
library("ProcMod")
```

    ## Warning: package 'ProcMod' was built under R version 4.5.3

``` r
is_euclid(as.dist(airline.distances.1966))
```

    ## [1] FALSE

``` r
mds<-cmdscale(airline.distances.1966, k=2, eig=TRUE)
mds
```

    ## $points
    ##          [,1]       [,2]
    ## AZ -31.878485 -30.479221
    ## BD  15.229097 -33.318627
    ## BN  -3.901087 -31.073645
    ## BY  38.756811 -28.230929
    ## BS -44.862109  26.286969
    ## CO   5.223577 -34.358136
    ## CN  -3.195575 -16.047522
    ## CH -23.217614   6.225735
    ## GM  51.977668  17.095785
    ## HU  13.197921  41.987863
    ## IL   3.782448 -33.282045
    ## JU   1.646344  10.098655
    ## LN -11.535756 -30.683392
    ## MA  58.501284  -3.093335
    ## ME  45.978740  48.406321
    ## MY -26.674260  27.398218
    ## ML -25.741735  -3.447426
    ## MW   8.966708 -29.594643
    ## NS -27.744622  14.727361
    ## NY -28.536490  -1.601768
    ## PY -39.608040  19.807653
    ## PS -11.134197 -31.455930
    ## RO -48.218479   7.813890
    ## RE  -6.977889 -33.132113
    ## SF  -8.578194  24.763058
    ## SO -42.124424  35.000447
    ## SE  -5.990168  16.647359
    ## SI  54.108399 -10.354142
    ## SY  44.915168  52.489388
    ## TO  47.628726   1.427962
    ## 
    ## $eig
    ##  [1] 30119.6861745 21906.7957605 17893.3243562  1683.8407703  1115.7892692
    ##  [6]   467.8639825   290.2045621   256.5671956   125.8916764    76.7287209
    ## [11]    47.7053660    41.6428111    31.8766796    15.8006382     3.6425989
    ## [16]    -0.0938451    -3.2307744   -15.8622987   -27.7045495   -44.8097977
    ## [21]   -51.1277668   -75.9873220  -124.8212702  -155.5317595  -280.3272547
    ## [26]  -715.2965182 -1299.9601764 -2321.0024868 -4430.2781427 -7279.2432659
    ## 
    ## $x
    ## NULL
    ## 
    ## $ac
    ## [1] 0
    ## 
    ## $GOF
    ## [1] 0.5723319 0.7023263

Esta función nos devuelve las coordenadas de cada ciudad para
representar las diferencias. Además eig nos devuelve los valores propios
que representa la cantidad de varianza (información) que cada dimensión
explica del espacio original de distancias. Mientras que el GOF viene
determinado por hacer los siguientes cálculos:

``` r
sum(mds$eig[1:2])/sum(abs(mds$eig))
```

    ## [1] 0.5723319

``` r
sum(mds$eig[1:2])/sum(abs(mds$eig))
```

    ## [1] 0.5723319

Si hicieramos el plot de esta orden, deberíamos comprobar que se cumple
lo que comentamos antes.

``` r
plot(mds$points,type = "n")
text(mds$points, rownames(airline.distances.1966))
```

![](mds_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

Y efectivamente comprobamos que SY y ME están cerca, mientras que ambas
con la ciudad AZ se encuentra bastante lejos.

Podemos representar todo lo anterior en tres dimensiones, que es una
interpretación similar.

``` r
library(rgl)
```

    ## Warning: package 'rgl' was built under R version 4.5.3

``` r
mds3D <- cmdscale(airline.distances.1966, k=3, eig=TRUE)

# Abrimos ventana temporal de tamaño moderado
open3d(windowRect = c(100, 100, 600, 600))  # tamaño más pequeño
```

    ## wgl 
    ##   1

``` r
plot3d(mds3D$points)
text3d(mds3D$points[,1], mds3D$points[,2], mds3D$points[,3],
       rownames(airline.distances.1966), cex=0.7)  # reducimos tamaño del texto

# Guardamos snapshot con tamaño controlado
rgl.snapshot("MDS3D.png")
close3d()

# Incluimos en PDF con tamaño relativo
knitr::include_graphics("MDS3D.png", dpi = 72)
```

<img src="MDS3D.png" alt="" width="667" />

1.2. ¿Hasta cuantas variables nuevas “k” podríamos tener? ¿Por qué?

El máximo de dimensiones en MDS es n-1 porque con n objetos basta con
n-1 coordenadas independientes para representar exactamente todas las
distancias entre ellos. La n-ésima dimensión no aporta información
nueva: todas las distancias ya están definidas por las n-1 dimensiones
anteriores.

1.3. ¿Por qué sabemos que no tenemos una distancia euclídea a la vista
de los resultados obtenidos?

Si fuera distancia euclídea real de los datos originales, las posiciones
en el gráfico deberían cumplir exactamente todas las distancias
originales.

1.4. ¿Por qué no se ha utilizado un biplot para graficar los resultados?

No se ha usado un biplot porque MDS no conoce las variables originales;
solo tiene la matriz de distancias entre objetos, así que solo podemos
graficar los puntos resultantes.

1.5. ¿Por qué no se ha utilizado un scree plot para graficar los
resultados?

No se ha usado un scree plot porque MDS no mide varianza explicada de
variables originales.

1.6. ¿Qué significado tiene el GOF? Compara el GOF de la ejecución con
k=2 con la de k=3.

Mide qué tan bien la configuración en el espacio reducido reproduce las
distancias originales. Por tanto cuánto más grande sea la k, el GOF será
mucho mayor. En este caso comprobamos que el de k=3 es mayor que el de
k=2.

1.7. ¿Podríamos haber aplicado PCA con estos datos? ¿Por qué?

El PCA es una técnica de reducción de dimensionalidad que busca
identificar las direcciones principales de variabilidad en los datos.
Sin embargo, para aplicar PCA de manera efectiva, se requiere que los
datos sean variables numéricas que representen características
observacionales. En el caso de airline.distances.1966, los datos
representan distancias entre ciudades, no características
observacionales directas de las ciudades. Por tanto concluimos que
aunque es posible aplicar PCA al conjunto de datos
airline.distances.1966, no es la técnica más adecuada debido a la
naturaleza de los datos.

## Ejercicio 2

2.1. Realiza el análisis de datos con la base de datos
“mutation.distances.1967” del paquete {cluster.datasets}. Esta base de
datos contiene el número de variaciones genéticas entre diferentes
especies. La distancia se define por el número de posiciones en la
molécula de proteína ccytochrome-c donde las dos especies tienen
diferentes aminoácidos.

``` r
library(cluster.datasets)
data("mutation.distances.1967")
rownames(mutation.distances.1967) <- mutation.distances.1967$code
mutation.distances.1967$code <- NULL
mutation.distances.1967 <- mutation.distances.1967[, -which(names(mutation.distances.1967) == "species")]
#Grafica un mapa de calor de las distancias
heatmap(as.matrix(mutation.distances.1967),symm = TRUE)
```

![](mds_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

Con este mapa interpretamos la correlación entre las distintas ciudades.
Por ejemplo podemos interpretar que desde el s.8 al s.13 forman un grupo
con una correlación alta ya que está coloreado de tonos claros. Mientras
que por ejemplo s.18, s.19, s.20 forman un grupo con correlación menor
entre ellos. Cuanto más claro el color, más positiva y fuerte es la
relación entre las variables dentro de ese grupo.

``` r
library("ProcMod")
is_euclid(as.dist(mutation.distances.1967))
```

    ## [1] FALSE

``` r
mds<-cmdscale(mutation.distances.1967, k=2, eig=TRUE)
mds
```

    ## $points
    ##            [,1]         [,2]
    ## s.1   -6.922825   3.78985125
    ## s.2   -6.581878   2.49587108
    ## s.3   -9.845426   1.70133701
    ## s.4  -10.022327   1.84552337
    ## s.5   -9.405266   2.85263439
    ## s.6   -9.819039   3.03013668
    ## s,7   -9.318428  -0.06796269
    ## s.8  -10.305972   4.80532843
    ## s.9   -8.594177  -4.48250945
    ## s.10  -8.625581  -4.43622566
    ## s.11  -9.097925  -2.25857452
    ## s.12  -8.524801  -0.25884525
    ## s.13 -11.473163   1.09306254
    ## s.14  -5.584247  -3.91601827
    ## s.15 -11.384894   8.99653877
    ## s.16  -2.873387  -8.53296465
    ## s.17   1.987719  -5.85889974
    ## s.18  40.200182 -36.70053456
    ## s.19  44.755381  16.63125387
    ## s.20  51.167836  17.49332131
    ## 
    ## $eig
    ##  [1] 7512.136392 2246.399069 1578.416612  950.028000  685.315527  487.144713
    ##  [7]  287.165780  122.621668   62.421160   46.392748   25.594012   10.832162
    ## [13]    6.321907    3.862058   -1.049266  -15.906168  -22.622605  -34.221942
    ## [19]  -74.072938  -93.628888
    ## 
    ## $x
    ## NULL
    ## 
    ## $ac
    ## [1] 0
    ## 
    ## $GOF
    ## [1] 0.6840341 0.6958130

Esta función nos devuelve las coordenadas de cada ciudad para
representar las diferencias. Además eig nos devuelve los valores propios
que representa la cantidad de varianza (información) que cada dimensión
explica del espacio original de distancias. Mientras que el GOF viene
determinado por hacer los siguientes cálculos:

``` r
sum(mds$eig[1:2])/sum(abs(mds$eig))
```

    ## [1] 0.6840341

``` r
sum(mds$eig[1:2])/sum(abs(mds$eig))
```

    ## [1] 0.6840341

Si hicieramos el plot de esta orden, deberíamos comprobar que se cumple
lo que comentamos antes.

``` r
plot(mds$points,type = "n")
text(mds$points, rownames(mutation.distances.1967))
```

![](mds_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

Y efectivamente comprobamos que el grupo de 18, 19 y 20 se encuentran
más cercanos entr ellos pero más alejados del resto.

Podemos representar todo lo anterior en tres dimensiones, que es una
interpretación similar.

``` r
library(rgl)

mds3D <- cmdscale(mutation.distances.1967, k=3, eig=TRUE)

# Abrimos ventana temporal de tamaño moderado
open3d(windowRect = c(100, 100, 600, 600))  # tamaño más pequeño
```

    ## wgl 
    ##   2

``` r
plot3d(mds3D$points)
text3d(mds3D$points[,1], mds3D$points[,2], mds3D$points[,3],
       rownames(mutation.distances.1967), cex=0.7)  # reducimos tamaño del texto

# Guardamos snapshot con tamaño controlado
rgl.snapshot("MDS3D.png")
close3d()

# Incluimos en PDF con tamaño relativo
knitr::include_graphics("MDS3D.png", dpi = 72)
```

<img src="MDS3D.png" alt="" width="667" />
