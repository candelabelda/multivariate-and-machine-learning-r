# 📊 Estadística Multivariante y Aprendizaje Automático en R

Colección de proyectos y análisis estadísticos aplicados e implementados en **R** y **R Markdown**, abarcando técnicas de reducción de dimensionalidad, aprendizaje no supervisado (*clustering*), clasificación supervisada, análisis de supervivencia y modelos de ecuaciones estructurales.

Cada proyecto incluye tanto el código fuente reproducible (`.Rmd`) como el informe compilado con salidas y visualizaciones (`.md`), además de los conjuntos de datos utilizados en la carpeta `data/`.

---

## 📁 Estructura del Repositorio

### 1. [Reducción de Dimensionalidad](./reduccion%20dimensionalidad)
Técnicas lineales y no lineales para la extracción de características, visualización de datos de alta dimensión y análisis de relaciones entre conjuntos de variables:
* **[Análisis de Componentes Principales (ACP / PCA)](./reduccion%20dimensionalidad/analisis-comp-princip.md):** Extracción de componentes, selección mediante criterio de Kaiser y *scree plot*, e interpretación de cargas factoriales.
* **[Análisis Factorial Exploratorio (AFE)](./reduccion%20dimensionalidad/analisis-factorial.md):** Contrastes de adecuación muestral (KMO y esfericidad de Bartlett), normalidad multivariante (test de Mardia), métodos de extracción y rotaciones ortogonales/oblicuas.
* **[Análisis de Correspondencias Simples](./reduccion%20dimensionalidad/analisis-correspondencias.md):** Implementación matricial desde cero mediante descomposición en valores singulares (`svd`) y validación cruzada con el paquete `ca`.
* **[Análisis de Correlaciones Canónicas (CCA)](./reduccion%20dimensionalidad/analisis-correlaciones-canonicas.md):** Cálculo algebraico de autovalores y correlaciones canónicas entre bloques de variables, contrastado con `cancor()` y el paquete `yacca`.
* **[Escalamiento Multidimensional (MDS)](./reduccion%20dimensionalidad/mds.md):** Representación espacial métrica y no métrica a partir de matrices de distancias y evaluación de bondad de ajuste (*Stress*).
* **[t-SNE y UMAP](./reduccion%20dimensionalidad/tsne-y-umap.md):** Proyección no lineal de variedades (*manifold learning*) y comparación de preservación de estructura local y global.

### 2. [Análisis de Conglomerados (Clustering)](./clustering)
Segmentación no supervisada, validación de agrupamientos y estudio comparativo de algoritmos de partición:
* **[Clustering Jerárquico y Particional](./clustering/Análisis-Cluster.md):** Evaluación de medidas de disimilaridad, métodos de enlace (Ward, completo, promedio), dendrogramas y validación interna (coeficiente de silueta).
* **[Comparativa de Algoritmos K-Means](./clustering/algoritmo-kmeans.md):** Estudio computacional y de convergencia entre las variantes de Forgy, MacQueen, Hartigan-Wong y Lloyd.
* **[Aplicación Práctica de K-Medias](./clustering/kmedias.md):** Selección óptima del número de clústeres $k$ (método del codo y silueta) y perfilado de segmentos sobre datos reales.

### 3. [Clasificación Supervisada](./clasificación%20supervisada)
Modelos predictivos para variables categóricas, evaluación de capacidad discriminante y validación cruzada:
* **[Análisis Discriminante (LDA y QDA)](./clasificación%20supervisada/Análisis-Discriminante.md):** Verificación de normalidad multivariante y homocedasticidad de matrices de covarianza (test M de Box), funciones discriminantes y tasas de error aparente.
* **[Árboles de Decisión y Evaluación ROC](./clasificación%20supervisada/clasificación.md):** Construcción de árboles de clasificación (`rpart`), poda por complejidad (*cost-complexity pruning*), matrices de confusión y análisis de curvas ROC / AUC.

### 5. [Conjuntos de Datos (`data/`)](./data)
Archivos originales en formato `.csv`, `.txt`, `.xls` y `.RData` empleados en los distintos análisis para garantizar la reproducibilidad de los scripts.

---

## 🛠️ Stack Tecnológico y Librerías de R

* **Manipulación y Visualización:** `tidyverse`, `ggplot2`, `corrplot`, `rgl`
* **Análisis Multivariante y Dimensionalidad:** `FactoMineR`, `factoextra`, `psych`, `MVN`, `ca`, `yacca`, `MASS`, `Rtsne`, `umap`
* **Clustering y Clasificación:** `cluster`, `NbClust`, `rpart`, `rpart.plot`, `caret`, `pROC`
* **Supervivencia y Modelos Estructurales:** `survival`, `survminer`, `lavaan`, `sem`

---

## 👩‍💻 Autora
**María Candelaria Belda Rodríguez**  
Graduada en Estadística (Universidad de Granada) | Máster en Tratamiento Estadístico-Computacional de la Información (UCM / UPM)  
🔗 [LinkedIn]([https://www.linkedin.com/](https://www.linkedin.com/in/candela-belda-rodriguez-b2b8b53a0/)
