Actividad Tema 4
================
2024-05-27

Ejercicio 4.1;

Realizar un ACS comentar los resultados para los datos HairEyeColor que
representan la distribución del color de pelo y de ojos de 592
estadísticos, separados por sexos.

Realizar un análisis para los Hombres Realizar un análisis para las
Mujeres Realizar un análisis conjunto. Comparar los resultados obtenidos
para ver si el sexo es una característica influyente.

Empezamos cargando los datos y clasificando los datos dependiendo del
sexo para poder hacer un analisis para cada sexo.

``` r
datos<-HairEyeColor
class(datos)
```

    ## [1] "table"

``` r
hombres<-datos[,,1]
class(hombres)
```

    ## [1] "table"

``` r
mujeres<-datos[,,2]
```

## Hombres

Definimos una tabla con las frecuencias relativas y calculamos las
marginales.

``` r
n=sum(hombres)
F=as.matrix(hombres/n)
I=dim(hombres)[1]
J=dim(hombres)[2]
unoI=matrix(1,I,1)
unoJ=matrix(1,J,1)

f=F%*%unoJ # Frecuencias relativas por filas
c=t(F)%*%unoI # Frecuencias relativas por columnas
Df=diag(as.vector(f)) # Matriz diagonal de la suma de las filas
Dc=diag(as.vector(c)) # Matriz diagonal de la suma de las columnas
```

Calculamos ahora las coordenadas principales o perfiles fila y columna
del ACS. Primero elimianos el valor propio 1 de la matriz de
frecuencias, analizando la matriz $P=F-fc^t$. Sobre esta matriz se
obtiene la matriz estandarizada Z y sus valores propios al cuadrado
serán los de $Z^tZ$.

``` r
P=F-f%*%t(c)
Z=diag(as.vector(f^{-1/2}))%*%P%*%diag(as.vector(c^{-1/2}))
svdZ=svd(Z)#descomposición de valores singulares
svdZ=svd(t(Z)%*%Z) #valores propios de Z^tZ
sum(diag(t(Z)%*%Z)) #traza de Z^tZ
```

    ## [1] 0.147958

``` r
B=svdZ$u
A=svdZ$v
Lambda=svdZ$d
```

Vemos los perfiles fila y columna

``` r
Cf=diag(as.vector(f^{-1/2}))%*%Z%*%A[,1:2]
Cc=diag(as.vector(c^{-1/2}))%*%t(Z)%*%B[,1:2]
```

Hallamos las coordenadas estandarizadas tanto de las filas como de las
columnas.

``` r
X<-diag(as.vector(f^{-1/2}))%*%B[,1:2] #filas estandarizadas
X
```

    ##            [,1]       [,2]
    ## [1,] -1.5799165 -0.4156109
    ## [2,]  0.8691646 -0.6984495
    ## [3,] -0.4102950  1.0341468
    ## [4,]  0.7440168  1.8835987

``` r
Y<-diag(as.vector(c^{-1/2}))%*%A[,1:2] #columnas estandarizadas
Y       
```

    ##           [,1]       [,2]
    ## [1,] -1.194305 -0.3141723
    ## [2,]  1.034212 -0.8310791
    ## [3,] -0.348969  0.8795746
    ## [4,]  0.878425  2.2238748

Analizamos todo lo anterior con el paquete ca

``` r
library("ca")
```

    ## Warning: package 'ca' was built under R version 4.5.3

``` r
caF=ca(F)
sum(caF$sv^2) #suma valores propios de caF
```

    ## [1] 0.147958

Podemos decir de lo anterior lo siguiente:

-Las inercias principales: Devuelve la proporción de varianza explicada
por cada valor propio respecto de la variabilidad total. (valores
propios de $Z^tZ$)

Observando las inercias principales podemos decir que el primer eje
representa el 90.76% de la variabilidad total mientras que el segundo
eje representa un 8.97% con los dos primeros ejes vemos como se
representa practicamente toda la variabilidad total.

-Mass: Nos representa los pesos de cada variables.

Por filas; lo más frecuente es que un hombre tenga el pelo marrón y lo
menos frecuente es que lo tenga rojo.

Por columnas; lo más frecuente es que un hombre tenga los ojos azules,
aunque prácticamente tiene la misma frecuencia que lo tenga marrón;
mientras que lo menos frecuente es que lo tenga verde.

-ChiDist: Distancia entre la observación de cada fila a su media de
dicha fila.

Por filas; el color más alejado a su centro es el rubio mientras que el
más cercano es castaño.

Por columnas; el color de ojos más acercado al centro es el color
avellana mientras que el mas alejado es el marrón.

-Inertia: Representa que variable influye más sobre la inercia total.

Por filas; el color de pelo que más influye es el rubio, mientras que el
que menos influye es el castaño.

Por columnas; el color de ojos más influyente es el marrón mientras que
el que menos es el avellana.

-Dim1 y Dim2 : Nos indica las coordenadas para su representación
bidimensional (lo mismoq ue lo que ejecutamos anteriormente; X e Y)

``` r
plot(caF)
```

![](analisis-correspondencias_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

Podemos decir que lo que vemos más claro es que los hombres que tienen
el pelo negro tienen los ojos marrones. Para los demás también podemos
decir algunas tendencias pero no tan claras, como que los hombres con
pelo castaño suelen tener los ojos color avellana, los hombres con pelo
azul suelen tener los ojos azules; y por ultimo los hombres pelirrojos
suelen tener los ojos verdes.

En el plot también podemos indicar el argumento mass=T, que nos
representará los valores con más peso de un tamaño más grande.

``` r
plot(caF, mass=T)
```

![](analisis-correspondencias_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

## Mujeres

Definimos una tabla con las frecuencias relativas y calculamos las
marginales.

``` r
n1=sum(mujeres)
F1=as.matrix(mujeres/n)
I1=dim(mujeres)[1]
J1=dim(mujeres)[2]
unoI1=matrix(1,I,1)
unoJ1=matrix(1,J,1)

f1=F1%*%unoJ1 # Frecuencias relativas por filas
c1=t(F1)%*%unoI1 # Frecuencias relativas por columnas
Df1=diag(as.vector(f1)) # Matriz diagonal de la suma de las filas
Dc1=diag(as.vector(c1)) # Matriz diagonal de la suma de las columnas
```

Calculamos ahora las coordenadas principales o perfiles fila y columna
del ACS. Primero elimianos el valor propio 1 de la matriz de
frecuencias, analizando la matriz $P=F-fc^t$. Sobre esta matriz se
obtiene la matriz estandarizada Z y sus valores propios al cuadrado
serán los de $Z^tZ$.

``` r
P1=F1-f1%*%t(c1)
Z1=diag(as.vector(f1^{-1/2}))%*%P1%*%diag(as.vector(c1^{-1/2}))
svdZ1=svd(Z1) #descomposición de valores singulares
B1=svdZ1$u
A1=svdZ1$v
Lambda1=svdZ1$d
```

Vemos los perfiles fila y columna

``` r
Cf1=diag(as.vector(f1^{-1/2}))%*%Z1%*%A1[,1:2]
Cc1=diag(as.vector(c1^{-1/2}))%*%t(Z1)%*%B1[,1:2]
```

Hallamos las coordenadas estandarizadas tanto de las filas como de las
columnas.

``` r
X1<-diag(as.vector(f1^{-1/2}))%*%B1[,1:2] #filas estandarizadas
Y1<-diag(as.vector(c1^{-1/2}))%*%A1[,1:2] #columnas estandarizadas
```

Analizamos todo lo anterior con el paquete ca

``` r
caF1=ca(F1)
caF1
```

    ## 
    ##  Principal inertias (eigenvalues):
    ##            1        2        3       
    ## Value      0.302459 0.032632 0.005688
    ## Percentage 88.76%   9.58%    1.67%   
    ## 
    ## 
    ##  Rows:
    ##             Black     Brown       Red    Blond
    ## Mass     0.166134  0.456869  0.118211 0.258786
    ## ChiDist  0.624297  0.279894  0.427742 0.919101
    ## Inertia  0.064750  0.035792  0.021628 0.218609
    ## Dim. 1  -0.940198 -0.472777 -0.505162 1.668992
    ## Dim. 2   1.915496 -0.441224 -1.550841 0.257659
    ## 
    ## 
    ##  Columns:
    ##             Brown     Blue     Hazel     Green
    ## Mass     0.389776 0.364217  0.146965  0.099042
    ## ChiDist  0.560672 0.694263  0.427322  0.400190
    ## Inertia  0.122527 0.175553  0.026836  0.015862
    ## Dim. 1  -0.990484 1.255957 -0.537692  0.077221
    ## Dim. 2   0.728468 0.382268 -1.538665 -1.989453

Podemos decir de lo anterior lo siguiente:

Observando las inercias principales podemos decir que el primer eje
representa el 88.76% de la variabilidad total mientras que el segundo
eje representa un 9.58%.

-Mass.

Por filas; lo más frecuente es que una mujer tenga el pelo marrón y lo
menos frecuente es que lo tenga rojo.

Por columnas; lo más frecuente es que una mujer tenga los ojos marrones,
mientras que lo menos frecuente es que lo tenga verde.

-ChiDist.

Por filas; el color más alejado a su centro es el rubio mientras que el
más cercano es castaño.

Por columnas; el color de ojos más acercado al centro es el color verde
mientras que el mas alejado es el azul.

-Inertia.

Por filas; el color de pelo que más influye es el rubio, mientras que el
que menos influye es el rojo.

Por columnas; el color de ojos más influyente es el azul mientras que el
que menos es el verde.

-Dim1 y Dim2 : Nos indica las coordenadas para su representación
bidimensional (lo mismoq ue lo que ejecutamos anteriormente; X1 e Y1)

``` r
plot(caF1)
```

![](analisis-correspondencias_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

Podemos decir que lo que vemos más claro es que las mujeres que tienen
el pelo rojo tienen los ojos color avellana(en menor frecuencia tambien
verde). Para los demás también podemos decir algunas tendencias algunas
más claras que otras, como que las mujeres con pelo rubio suelen tener
los ojos color azul, luego las mujeres con pelo castaño suelen tener los
ojos color avellana o marrón, y las mujeres con el pelo negro suelen
tener los ojos marrones.

## Conjunto

``` r
conjunto<-hombres+mujeres
n=sum(conjunto)
F=as.matrix(conjunto/n)
I=dim(conjunto)[1]
J=dim(conjunto)[2]
unoI=matrix(1,I,1)
unoJ=matrix(1,J,1)

f=F%*%unoJ # Frecuencias relativas por filas
c=t(F)%*%unoI # Frecuencias relativas por columnas
Df=diag(as.vector(f)) # Matriz diagonal de la suma de las filas
Dc=diag(as.vector(c)) # Matriz diagonal de la suma de las columnas
```

Calculamos ahora las coordenadas principales o perfiles fila y columna
del ACS. Primero elimianos el valor propio 1 de la matriz de
frecuencias, analizando la matriz $P=F-fc^t$. Sobre esta matriz se
obtiene la matriz estandarizada Z y sus valores propios al cuadrado
serán los de $Z^tZ$.

``` r
P=F-f%*%t(c)
Z=diag(as.vector(f^{-1/2}))%*%P%*%diag(as.vector(c^{-1/2}))
svdZ=svd(Z) #descomposición de valores singulares
B=svdZ$u
A=svdZ$v
Lambda=svdZ$d
```

Vemos los perfiles fila y columna

``` r
Cf=diag(as.vector(f^{-1/2}))%*%Z%*%A[,1:2]
Cc=diag(as.vector(c^{-1/2}))%*%t(Z)%*%B[,1:2]
```

Hallamos las coordenadas estandarizadas tanto de las filas como de las
columnas.

``` r
X<-diag(as.vector(f^{-1/2}))%*%B[,1:2] #filas estandarizadas
X
```

    ##            [,1]       [,2]
    ## [1,] -1.1042772  1.4409170
    ## [2,] -0.3244635 -0.2191109
    ## [3,] -0.2834725 -2.1440145
    ## [4,]  1.8282287  0.4667063

``` r
Y<-diag(as.vector(c^{-1/2}))%*%A[,1:2] #columnas estandarizadas
Y       
```

    ##            [,1]       [,2]
    ## [1,] -1.0771283  0.5924202
    ## [2,]  1.1980612  0.5564193
    ## [3,] -0.4652862 -1.1227826
    ## [4,]  0.3540108 -2.2741218

Analizamos todo lo anterior con el paquete ca

``` r
caF=ca(F)
caF
```

    ## 
    ##  Principal inertias (eigenvalues):
    ##            1        2        3       
    ## Value      0.208773 0.022227 0.002598
    ## Percentage 89.37%   9.52%    1.11%   
    ## 
    ## 
    ##  Rows:
    ##             Black     Brown       Red    Blond
    ## Mass     0.182432  0.483108  0.119932 0.214527
    ## ChiDist  0.551192  0.159461  0.354770 0.838397
    ## Inertia  0.055425  0.012284  0.015095 0.150793
    ## Dim. 1  -1.104277 -0.324463 -0.283473 1.828229
    ## Dim. 2   1.440917 -0.219111 -2.144015 0.466706
    ## 
    ## 
    ##  Columns:
    ##             Brown     Blue     Hazel     Green
    ## Mass     0.371622 0.363176  0.157095  0.108108
    ## ChiDist  0.500487 0.553684  0.288654  0.385727
    ## Inertia  0.093086 0.111337  0.013089  0.016085
    ## Dim. 1  -1.077128 1.198061 -0.465286  0.354011
    ## Dim. 2   0.592420 0.556419 -1.122783 -2.274122

Podemos decir de lo anterior lo siguiente:

-Las inercias principales.

Observando las inercias principales podemos decir que el primer eje
representa el 89.37% de la variabilidad total mientras que el segundo
eje representa un 9.52% es decir que con los dos primeros ejes vemos
como se representa practicamente toda la variabilidad total.

-Mass.

Por filas; lo más frecuente es que tengan el pelo marrón y lo menos
frecuente es que lo tenga rojo.

Por columnas; lo más frecuente es que tengan los ojos marrones, aunque
prácticamente tiene la misma frecuencia que lo tenga azul; mientras que
lo menos frecuente es que lo tenga verde.

-ChiDist.

Por filas; el color más alejado a su centro es el rubio mientras que el
más cercano es castaño.

Por columnas; el color de ojos más acercado al centro es el color
avellana mientras que el mas alejado es el azul.

-Inertia.

Por filas; el color de pelo que más influye es el rubio, mientras que el
que menos influye es el castaño.

Por columnas; el color de ojos más influyente es el azul mientras que el
que menos es el avellana.

-Dim1 y Dim2 : Nos indica las coordenadas para su representación
bidimensional (lo mismoq ue lo que ejecutamos anteriormente; X e Y)

``` r
plot(caF)
```

![](analisis-correspondencias_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

El color de pelo negro se asocia a ojos marrones, mientras el color
rubio se asocia con ojos azules, por otro lado el pelo castaño se asocia
a ojos avellana, y el color de pelo rojo se asocia bien a color de ojos
avellana o verde.

## Conclusión general

Vemos que para hombres, mujeres y en conjunto el color de pelo más
frecuente es el marrón mientras que el que menos es el rojo.

Para el color de ojos ocurre lo mismo, el color mas frecuente está entre
azul y marron, mientras que el menos frecuente entre los tres es el
verde.

Si miramos la influencia, en ambas el mas influyente es el pelo rubio,
mientras que la menos influencia está entre el pelo castaño y el pelo
negro, y del color de ojos, la mayor influencia está entre marrón y
azul, mientras que la menor influencia está entre avellana y verde.

Si miramos la asociacion entre color de pelo y ojos, en los tres casos
un color de pelo nrgo esta asociado a tener un color de ojos marrones,
mientras que el pelo rubio está asociado en todas a los ojos azules.
Para el resto existen diferencias entre unos y otros.
