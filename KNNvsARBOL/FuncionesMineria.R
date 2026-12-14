cuentaDistintos<-function(matriz){
  # Entrada: 
  # - matriz: un data frame que contiene múltiples tipos de variables (numéricas, categóricas, etc.)
  #
  # Salida:
  # - Un vector que contiene el número de valores únicos (distintos) para cada variable numérica del data frame.
  #   Las variables no numéricas son ignoradas.
  
  # Paso 1: Filter(is.numeric, matriz)
  # Esta parte del código usa la función `Filter()` para seleccionar únicamente 
  # las columnas numéricas del data frame `matriz`. La función `is.numeric` se 
  # usa para verificar si una columna es numérica.
  # 
  # `Filter(is.numeric, matriz)` devuelve un data frame que solo contiene las 
  # columnas numéricas de `matriz`. 
  
  # Paso 2: sapply(..., function(x) length(unique(x)))
  # La función `sapply()` aplica una función (definida dentro de `sapply()`) 
  # sobre cada columna del data frame resultante de `Filter()`. 
  # En este caso, la función aplicada es `function(x) length(unique(x))`, 
  # que realiza lo siguiente para cada columna numérica:
  #   - `unique(x)`: Encuentra los valores únicos en la columna `x`.
  #   - `length()`: Calcula cuántos valores únicos hay en `x`.
  #
  # El resultado de `sapply()` será un vector donde cada elemento es el número 
  # de valores únicos en una columna numérica.
  
  sapply(Filter(is.numeric, matriz), function(x) length(unique(x)))
  
}


boxplot_categ_cont <- function(categ_var, cont_var) {
  # Entrada:
  # - categ_var: Una variable categórica que se utilizará en el eje X del gráfico. Puede ser de cualquier tipo
  #   que pueda convertirse en factor.
  # - cont_var: Una variable continua que se utilizará en el eje Y del gráfico. Debe ser numérica.
  #
  # Salida:
  # - Un gráfico de cajas (boxplot) que muestra la distribución de la variable continua (cont_var) para cada
  #   categoría de la variable categórica (categ_var). Además, se incluye la media de la variable continua 
  #   para cada categoría representada como un símbolo en el gráfico.
  
  # Crear un data frame auxiliar con las dos variables de entrada:
  # El data frame "dataaux" contendrá las variables categórica y continua, las cuales serán usadas en el gráfico.
  dataaux <- data.frame(categ_var = as.factor(categ_var), cont_var = cont_var)
  
  # Obtener los nombres de las variables que se pasan a la función.
  # deparse(substitute()) convierte los nombres de las variables que se pasaron
  # a la función en cadenas de texto que se usarán como etiquetas en el gráfico.
  nombre_x <- deparse(substitute(categ_var))  # Nombre de la variable categórica (eje X)
  nombre_y <- deparse(substitute(cont_var))   # Nombre de la variable continua (eje Y)
  
  # Crear el gráfico de cajas con ggplot2. Aquí se utilizan varias funciones de ggplot para construir el gráfico.
  ggplot(dataaux, aes(x = categ_var, y = cont_var, fill = categ_var)) +
    
    # geom_boxplot(): Dibuja el diagrama de cajas (boxplot). La opción 'notch = TRUE' agrega muescas a la caja,
    # que muestran una estimación visual del intervalo de confianza alrededor de la mediana.
    geom_boxplot(notch = TRUE) +                          
    
    # stat_summary(): Añade un símbolo al gráfico que indica la media de la variable continua (cont_var) para cada categoría.
    # Aquí se utiliza 'geom = "point"' para que la media se represente como un punto en el gráfico,
    # y 'shape = 8' coloca una estrella para diferenciarlo.
    stat_summary(fun = mean, geom = "point", shape = 8) +  
    
    # xlab() y ylab(): Estas funciones añaden etiquetas a los ejes X e Y, respectivamente.
    # Las etiquetas son los nombres de las variables categórica (para el eje X) y continua (para el eje Y).
    xlab(nombre_x) +                                      
    ylab(nombre_y) +                                      
    
    # theme_minimal(): Define un estilo limpio y minimalista para el gráfico.
    # Este tema elimina las líneas de fondo y deja el gráfico con un estilo más claro.
    theme_minimal() +                                    
    
    # theme(legend.position = "none"): Elimina la leyenda del gráfico, ya que en este caso la leyenda no es necesaria,
    # ya que las categorías ya están representadas en el eje X.
    theme(legend.position = "none")                       
}

pie_chart <- function(var) {
  # Entrada:
  # - var: Una variable categórica de la que se quiere hacer un gráfico de tarta (pie chart).
  #        Puede ser un factor, carácter o cualquier tipo de variable categórica.
  #
  # Salida:
  # - Un gráfico de tarta que muestra la distribución de las categorías de la variable 'var',
  #   con etiquetas que indican el porcentaje de ocurrencia de cada categoría.
  
  # Crear tabla de frecuencias para la variable categórica
  # La función table() cuenta el número de ocurrencias de cada categoría en la variable 'var'.
  tabla <- table(var)
  
  # Eliminar categorías con frecuencia 0
  # Filtramos las categorías que tienen al menos una ocurrencia para que no aparezcan en el gráfico.
  tabla <- tabla[tabla > 0]
  
  # Calcular los porcentajes de cada categoría
  # prop.table() convierte las frecuencias a proporciones (suman 1).
  # Multiplicamos por 100 para convertirlas en porcentajes, y luego las redondeamos a 1 decimal.
  porcentajes <- round(100 * prop.table(tabla), 1)
  
  # Crear etiquetas que contengan el nombre de cada categoría y su porcentaje
  # paste() se utiliza para crear una cadena de texto que combina los nombres de las categorías
  # con sus respectivos porcentajes.
  etiquetas <- paste(names(tabla), ": ", porcentajes, "%", sep = "")
  
  # Generar el gráfico de tarta (pie chart)
  # pie() crea el gráfico de tarta utilizando las frecuencias de la tabla.
  # 'labels' indica las etiquetas con nombres y porcentajes de cada categoría.
  # 'main' define el título del gráfico, en este caso, usando el nombre de la variable.
  # 'col' utiliza la función rainbow() para asignar colores diferentes a cada categoría.
  pie(tabla, labels = etiquetas, main = paste("Diagrama de Tarta de", deparse(substitute(var))),
      col = rainbow(length(tabla)))
}



pie_chart_grouped <- function(var, group_var) {
  # Entrada:
  # - var: Una variable categórica cuyas categorías se representarán en gráficos de tarta (pie charts).
  # - group_var: Una variable categórica que agrupa las observaciones en diferentes subconjuntos, 
  #              de modo que se crea un gráfico de tarta por cada grupo definido por esta variable.
  #
  # Salida:
  # - Varios gráficos de tarta, uno por cada grupo definido por 'group_var'. Cada gráfico muestra la
  #   distribución de las categorías de 'var' dentro de cada grupo.
  
  # Crear tabla de contingencia entre las dos variables
  # table() genera una tabla cruzada entre las categorías de group_var y var
  tabla <- table(group_var, var)
  
  # Definir colores para el gráfico
  # rainbow() crea una paleta de colores con tantos colores como columnas tenga la tabla
  colores <- rainbow(ncol(tabla))
  
  # Dividir el espacio gráfico para mostrar varios gráficos de tarta
  # par(mfrow) divide el espacio gráfico en 1 fila y tantas columnas como grupos tenga la tabla
  par(mfrow = c(1, nrow(tabla)))
  
  # Bucle que recorre cada grupo (fila) de la tabla
  for (i in 1:nrow(tabla)) {
    # Filtrar las categorías con frecuencia mayor a 0 para evitar representar categorías vacías
    sub_tabla <- tabla[i, ]
    sub_tabla <- sub_tabla[sub_tabla > 0]
    
    # Verificar si hay categorías con datos después del filtrado
    if (length(sub_tabla) > 0) {
      # Calcular los porcentajes para las categorías restantes
      porcentajes <- round(100 * prop.table(sub_tabla), 1)
      
      # Crear etiquetas que contengan el nombre de cada categoría y su porcentaje
      etiquetas <- paste(names(sub_tabla), ": ", porcentajes, "%", sep = "")
      
      # Generar el gráfico de tarta para cada grupo
      # pie() crea un gráfico de tarta solo con las categorías que tienen datos
      # Se asigna un color a cada segmento usando 'col = colores'
      pie(sub_tabla, labels = etiquetas, main = paste("Grupo:", rownames(tabla)[i]),
          col = colores[1:length(sub_tabla)])
    } else {
      # Si no hay datos para un grupo, se muestra un mensaje en lugar del gráfico de tarta
      # plot.new() abre un espacio gráfico vacío
      plot.new()
      title(main = paste("Grupo:", rownames(tabla)[i], "- Sin datos"))
    }
  }
  
  # Restaurar el espacio gráfico original para que los siguientes gráficos no se vean afectados
  par(mfrow = c(1, 1))
}




boxplot_targetbinaria <- function(var, target, nombreEje) {
  # Entrada:
  # - var: Una variable continua (numérica) que se representará en el eje Y del gráfico de cajas.
  # - target: Una variable binaria que se utilizará para dividir los datos en dos grupos diferentes 
  #           en el eje X. Puede tener dos niveles (ej. 0/1, True/False).
  # - nombreEje: Una cadena de texto que se usará como etiqueta para el eje Y del gráfico (nombre de la variable continua).
  #
  # Salida:
  # - Un gráfico de cajas (boxplot) que compara la distribución de 'var' entre todos los datos y los dos niveles de 'target'.
  #   Se incluyen las medias de 'var' para el total y cada nivel de 'target', representadas como un punto en el gráfico.
  
  # Crear un data frame auxiliar con las dos variables de entrada
  # El data frame "dataaux" contiene la variable continua 'var' y la variable binaria 'target'
  dataaux <- data.frame(variable = var, target = target)
  
  # Crear el gráfico de cajas con ggplot2
  ggplot(dataaux, aes(y = var)) +
    
    # Crear un boxplot general que incluye todos los datos de 'var'
    # En este caso, 'x="All"' agrupa todos los datos bajo una única categoría llamada "All"
    geom_boxplot(aes(x = "All"), fill = "grey") +
    
    # Añadir un punto que representa la media de 'var' para todos los datos
    stat_summary(aes(x = "All"), fun.y = mean, geom = "point", shape = 8) +
    
    # Crear un boxplot separado para cada nivel de la variable binaria 'target'
    # Las cajas se colorean según el valor de 'target'
    geom_boxplot(aes(x = target, fill = target)) +
    
    # Añadir un punto que representa la media de 'var' para cada nivel de 'target'
    stat_summary(aes(x = target), fun.y = mean, geom = "point", shape = 8) +
    
    # Etiquetar el eje Y con el nombre proporcionado por el argumento 'nombreEje'
    ylab(nombreEje)
}


hist_targetbinaria <- function(var, target, nombreEje) {
  # Entrada:
  # - var: Una variable continua que se representará en el eje X como una distribución de densidad.
  # - target: Una variable binaria (con dos niveles) que se usará para colorear y dividir las distribuciones de 'var'.
  #           Cada nivel de 'target' tendrá su propia curva de densidad superpuesta.
  # - nombreEje: Una cadena de texto que define el nombre de la etiqueta del eje X del gráfico (nombre de la variable continua).
  #
  # Salida:
  # - Un gráfico de densidad que muestra la distribución de 'var' dividida en dos grupos según los niveles de 'target'.
  #   Se representan dos curvas de densidad: una para cada nivel de la variable binaria 'target', y una curva general para todos los datos.
  
  # Crear un data frame auxiliar con las dos variables de entrada
  # El data frame "dataaux" contiene la variable continua 'var' y la variable binaria 'target'.
  dataaux <- data.frame(variable = var, target = target)
  
  # Crear el gráfico de densidad utilizando ggplot2
  ggplot(dataaux, aes(x = var)) +
    
    # Dibujar las curvas de densidad para cada nivel de la variable binaria 'target'
    # Se usa 'colour' para cambiar el color de las curvas según el valor de 'target'
    # y 'fill' para rellenar las áreas bajo las curvas con los mismos colores.
    geom_density(aes(colour = target, fill = target), alpha = 0.5) +
    
    # Añadir una curva de densidad general que represente todos los datos de 'var'
    # Esta línea tiene un estilo diferente (lty=1, es decir, línea sólida).
    geom_density(lty = 1) +
    
    # Etiquetar el eje X con el nombre proporcionado por el argumento 'nombreEje'
    xlab(nombreEje)
}


mosaico_targetbinaria <- function(var, target, nombreEje) {
  # Entrada:
  # - var: Una variable categórica que se usará en el eje X del gráfico de mosaico.
  # - target: Una variable binaria (con dos niveles) que se usará para colorear las secciones del gráfico de mosaico.
  # - nombreEje: Una cadena de texto que define el nombre de la etiqueta del eje X (nombre de la variable categórica).
  #
  # Salida:
  # - Un gráfico de mosaico que muestra la distribución conjunta de 'var' y 'target'. Cada barra representa una categoría de 'var', 
  #   dividida en dos segmentos según los niveles de la variable binaria 'target'. Los colores de los segmentos corresponden a los niveles de 'target'.
  
  # Crear una tabla de contingencia entre 'var' y 'target'
  # table() cuenta las frecuencias de cada combinación de valores entre 'var' y 'target'.
  ds <- table(var, target)
  
  # Ordenar las filas de la tabla de contingencia por la suma de las frecuencias de cada categoría de 'var'
  # apply() calcula la suma de cada fila (categoría de 'var'), y order() las ordena de mayor a menor.
  ord <- order(apply(ds, 1, sum), decreasing = TRUE)
  
  # Crear el gráfico de mosaico
  # mosaicplot() dibuja un gráfico de mosaico a partir de la tabla de frecuencias.
  # 'ds[ord,]' reorganiza la tabla según el orden especificado por 'ord'.
  # Los colores 'darkturquoise' y 'indianred1' se asignan a los dos niveles de 'target'.
  # 'las=2' rota las etiquetas del eje X para que se muestren verticalmente.
  # 'xlab=nombreEje' establece la etiqueta del eje X con el valor proporcionado en 'nombreEje'.
  mosaicplot(ds[ord, ], color = c("darkturquoise", "indianred1"), las = 2, main = "", xlab = nombreEje)
}

barras_targetbinaria <- function(var, target, nombreEje) {
  # Entrada:
  # - var: Una variable categórica cuyos niveles se representarán en el eje X como barras.
  # - target: Una variable binaria que se usará para dividir las barras según los dos niveles de 'target'.
  # - nombreEje: Una cadena de texto que define el nombre de la etiqueta del eje X (nombre de la variable categórica).
  #
  # Salida:
  # - Un gráfico de barras apiladas que muestra la frecuencia relativa de las categorías de 'var',
  #   con las barras divididas por los niveles de la variable binaria 'target'. La frecuencia relativa es el 
  #   conteo de cada categoría dividido por el total de observaciones.
  
  # Crear un data frame auxiliar que contiene las variables de entrada
  # 'var' es la variable categórica y 'target' es la variable binaria.
  dataaux <- data.frame(variable = var, target = target)
  
  # Crear el gráfico de barras utilizando ggplot2
  ggplot(dataaux, aes(x = "All", y = (..count..)/sum(..count..))) +
    
    # geom_bar crea las barras de la variable categórica 'var' divididas por 'target'
    # 'fill=target' colorea las barras según los niveles de la variable binaria 'target'
    geom_bar(aes(var, fill = target)) +
    
    # Etiqueta para el eje Y que indica "Frecuencia relativa"
    ylab("Frecuencia relativa") +
    
    # Etiqueta para el eje X con el nombre proporcionado por el argumento 'nombreEje'
    xlab(nombreEje)
}


# Gráfico correlaciones, código de Rattle
graficoCorrelacion <- function(target, matriz) {
  # Entrada:
  # - target: Una variable que se incluirá en la matriz de correlación y que puede ser continua o categórica.
  # - matriz: Un data frame que contiene múltiples variables, de las cuales se seleccionarán las numéricas para
  #           generar la matriz de correlaciones.
  #
  # Salida:
  # - Un gráfico de pares (scatterplot matrix) que muestra las correlaciones entre 'target' y las variables numéricas
  #   de 'matriz'. En la diagonal se muestran los histogramas de las variables, en la parte superior se visualizan
  #   los diagramas de dispersión suavizados, y en la parte inferior se muestran los coeficientes de correlación.
  
  # Función interna para dibujar histogramas en la diagonal del gráfico de pares
  panel.hist <- function(x, ...) {
    usr <- par("usr"); on.exit(par(usr))  # Guarda los parámetros gráficos y los restaura al final
    par(usr = c(usr[1:2], 0, 1.5))       # Ajusta los límites de las coordenadas
    h <- hist(x, plot = FALSE)            # Calcula el histograma de la variable, sin mostrarlo
    breaks <- h$breaks                    # Puntos de corte del histograma
    nB <- length(breaks)                  # Número de barras del histograma
    y <- h$counts; y <- y/max(y)          # Normaliza las frecuencias para que estén en el rango [0,1]
    rect(breaks[-nB], 0, breaks[-1], y, col = "grey90", ...)  # Dibuja las barras del histograma
  }
  
  # Función interna para mostrar el coeficiente de correlación en la parte inferior del gráfico de pares
  panel.cor <- function(x, y, digits = 2, prefix = "", cex.cor, ...) {
    usr <- par("usr"); on.exit(par(usr))  # Guarda los parámetros gráficos y los restaura al final
    par(usr = c(0, 1, 0, 1))             # Ajusta los límites de las coordenadas
    r <- cor(x, y, use = "complete")      # Calcula el coeficiente de correlación entre 'x' e 'y'
    txt <- format(c(r, 0.123456789), digits = digits)[1]  # Formatea el valor de la correlación
    txt <- paste(prefix, txt, sep = "")   # Añade un prefijo opcional al valor
    if (missing(cex.cor)) cex.cor <- 0.8 / strwidth(txt)  # Ajusta el tamaño del texto
    text(0.5, 0.5, txt)                   # Coloca el texto en el centro de la celda
  }
  
  # Crear el gráfico de pares (scatterplot matrix)
  # cbind() combina 'target' con las variables numéricas de 'matriz' usando Filter(is.numeric, matriz).
  # diag.panel=panel.hist: En la diagonal del gráfico de pares, se dibujan histogramas de las variables.
  # upper.panel=panel.smooth: En la parte superior, se dibujan diagramas de dispersión suavizados.
  # lower.panel=panel.cor: En la parte inferior, se muestra el coeficiente de correlación entre las variables.
  pairs(cbind(target, Filter(is.numeric, matriz)), 
        diag.panel = panel.hist, 
        upper.panel = panel.smooth, 
        lower.panel = panel.cor)
}

atipicosAmissing <- function(varaux) {
  # Entrada:
  # - varaux: Una variable numérica (puede contener valores faltantes) en la que se quieren identificar y eliminar valores atípicos.
  #
  # Salida:
  # - Un objeto de tipo lista con dos elementos:
  #   1. La variable 'varaux' con los valores atípicos reemplazados por NA.
  #   2. El número total de valores atípicos identificados.
  
  # Criterio 1: Se define un criterio de identificación de valores atípicos basado en la asimetría (skewness) de la variable.
  # Usamos skewness del paquete e1071 en lugar de skew para calcular la asimetría
  if (abs(skewness(varaux, na.rm = TRUE)) < 1) { 
    # Si la asimetría es menor a 1 (simétrica o ligeramente asimétrica), se usan la media y la desviación estándar.
    # Un valor se considera atípico si su valor estándar (z-score) está por encima de 3 (en valor absoluto).
    criterio1 <- abs((varaux - mean(varaux, na.rm = TRUE)) / sd(varaux, na.rm = TRUE)) > 3
    # na.rm = TRUE se utiliza para ignorar los valores NA en el cálculo de la media y desviación estándar
  } else {
    # Si la asimetría es mayor o igual a 1 (asimétrica), se usan la mediana y la desviación absoluta mediana (MAD).
    # Un valor se considera atípico si está por encima de 8 veces el MAD (en valor absoluto).
    criterio1 <- abs((varaux - median(varaux, na.rm = TRUE)) / mad(varaux, na.rm = TRUE)) > 8
    # na.rm = TRUE se utiliza para ignorar los valores NA en el cálculo de la mediana y MAD
  }
  
  # Criterio 2: Se define otro criterio basado en los percentiles y el rango intercuartílico (IQR).
  # Los valores se consideran atípicos si están fuera del rango Q1 - 3*IQR o Q3 + 3*IQR.
  qnt <- quantile(varaux, probs = c(0.25, 0.75), na.rm = TRUE)  # Calcula el primer y tercer cuartil (Q1 y Q3), ignorando los NA
  H <- 3 * IQR(varaux, na.rm = TRUE)                            # Calcula 3 veces el rango intercuartílico (IQR), ignorando los NA
  criterio2 <- (varaux < (qnt[1] - H)) | (varaux > (qnt[2] + H))  # Identifica los valores fuera del rango
  
  # Reemplazar los valores que cumplen ambos criterios (criterio1 y criterio2) por NA
  varaux[criterio1 & criterio2] <- NA
  
  # Retornar una lista con:
  # 1. La variable con los valores atípicos convertidos en NA.
  # 2. El número total de valores atípicos identificados (donde ambos criterios se cumplen).
  return(list(varaux, sum(criterio1 & criterio2, na.rm = TRUE)))
  # sum(criterio1 & criterio2, na.rm = TRUE) cuenta cuántos valores cumplen ambos criterios, ignorando los NA.
}

# Borras las observaciones completas si son atípicas
obsAtipicasBorrar <- function(varaux) {
  # Entrada:
  # - varaux: Una variable numérica (puede contener valores faltantes) en la que se quieren identificar valores atípicos.
  #
  # Salida:
  # - Un vector lógico (TRUE/FALSE) del mismo tamaño que 'varaux', donde:
  #   - TRUE indica que el valor no es atípico.
  #   - FALSE indica que el valor es atípico y debería ser eliminado.
  
  # Criterio 1: Se define un criterio de identificación de valores atípicos basado en la asimetría (skewness) de la variable.
  if (abs(skew(varaux)) < 1) {
    # Si la asimetría es menor a 1 (simétrica o ligeramente asimétrica), se usan la media y la desviación estándar.
    # Un valor se considera atípico si su valor estándar (z-score) está por encima de 3 (en valor absoluto).
    criterio1 <- abs((varaux - mean(varaux, na.rm = TRUE)) / sd(varaux, na.rm = TRUE)) > 3
  } else {
    # Si la asimetría es mayor o igual a 1 (asimétrica), se usan la mediana y la desviación absoluta mediana (MAD).
    # Un valor se considera atípico si está por encima de 8 veces el MAD (en valor absoluto).
    criterio1 <- abs((varaux - median(varaux, na.rm = TRUE)) / mad(varaux, na.rm = TRUE)) > 8
  }
  
  # Criterio 2: Se define otro criterio basado en los percentiles y el rango intercuartílico (IQR).
  # Los valores se consideran atípicos si están fuera del rango Q1 - 3*IQR o Q3 + 3*IQR.
  qnt <- quantile(varaux, probs = c(0.25, 0.75), na.rm = TRUE)  # Calcula el primer y tercer cuartil (Q1 y Q3)
  H <- 3 * IQR(varaux, na.rm = TRUE)                            # Calcula 3 veces el rango intercuartílico (IQR)
  criterio2 <- (varaux < (qnt[1] - H)) | (varaux > (qnt[2] + H))  # Identifica los valores fuera del rango
  
  # Retorna un vector lógico:
  # - TRUE para los valores que no son atípicos (donde no se cumplen ambos criterios).
  # - FALSE para los valores que son atípicos (donde se cumplen ambos criterios).
  return(!(criterio1 & criterio2))
}


# Imputación variables cuantitativas
ImputacionCuant <- function(vv, tipo) {
  # Entrada:
  # - vv: Una variable numérica que puede contener valores faltantes (NA) y a la que se le quiere aplicar una imputación.
  # - tipo: Un argumento de texto que debe tomar uno de los siguientes valores:
  #         - "media": Para imputar los valores faltantes con la media de la variable.
  #         - "mediana": Para imputar los valores faltantes con la mediana de la variable.
  #         - "aleatorio": Para imputar los valores faltantes con un valor aleatorio generado a partir de la distribución de la variable.
  #
  # Salida:
  # - La variable 'vv' con los valores faltantes (NA) imputados según el tipo especificado.
  
  if (tipo == "media") {
    # Imputación por media:
    # Los valores faltantes (NA) en 'vv' se reemplazan con la media de la variable, redondeada a 4 decimales.
    vv[is.na(vv)] <- round(mean(vv, na.rm = TRUE), 4)
    
  } else if (tipo == "mediana") {
    # Imputación por mediana:
    # Los valores faltantes (NA) en 'vv' se reemplazan con la mediana de la variable, redondeada a 4 decimales.
    vv[is.na(vv)] <- round(median(vv, na.rm = TRUE), 4)
    
  } else if (tipo == "aleatorio") {
    # Imputación por valores aleatorios:
    # Los valores faltantes (NA) se reemplazan con valores aleatorios generados a partir de la densidad de la distribución de 'vv'.
    # Se crea una densidad con la función density() y se utiliza una aproximación para generar valores aleatorios basados en dicha distribución.
    dd <- density(vv, na.rm = TRUE, from = min(vv, na.rm = TRUE), to = max(vv, na.rm = TRUE))
    vv[is.na(vv)] <- round(approx(cumsum(dd$y) / sum(dd$y), dd$x, runif(sum(is.na(vv))))$y, 4)
  }
  
  # Devolver la variable 'vv' con los valores imputados
  return(vv)
}


# Imputación variables cualitativas
ImputacionCuali <- function(vv, tipo) {
  # Entrada:
  # - vv: Una variable categórica que puede contener valores faltantes (NA) y a la que se le quiere aplicar una imputación.
  # - tipo: Un argumento de texto que debe tomar uno de los siguientes valores:
  #         - "moda": Para imputar los valores faltantes con la categoría más frecuente (moda).
  #         - "aleatorio": Para imputar los valores faltantes con valores aleatorios seleccionados de los valores no faltantes de la variable.
  #
  # Salida:
  # - La variable 'vv' con los valores faltantes (NA) imputados según el tipo especificado.
  
  if (tipo == "moda") {
    # Imputación por moda:
    # Los valores faltantes (NA) se reemplazan por la categoría más frecuente (moda) de la variable.
    # sort(table(vv), decreasing = TRUE)[1] encuentra la categoría con mayor frecuencia.
    vv[is.na(vv)] <- names(sort(table(vv), decreasing = TRUE))[1]
    
  } else if (tipo == "aleatorio") {
    # Imputación por valores aleatorios:
    # Los valores faltantes (NA) se reemplazan con valores seleccionados aleatoriamente de las observaciones no faltantes.
    # sample() selecciona aleatoriamente valores de 'vv' que no son NA, con reemplazo.
    vv[is.na(vv)] <- sample(vv[!is.na(vv)], sum(is.na(vv)), replace = TRUE)
  }
  
  # Devolver la variable 'vv' con los valores imputados
  return(vv)
}

# Busca la transformación de una variable numérica que maximiza la correlación con una variable objetivo continua
mejorTransfCorr <- function(vv, target) {
  # Entrada:
  # - vv: Variable numérica que se desea transformar.
  # - target: Variable objetivo continua con la que se quiere maximizar la correlación.
  #
  # Salida:
  # - Una lista que contiene:
  #   1. El nombre de la transformación que maximiza la correlación con 'target'.
  #   2. La variable transformada correspondiente.
  
  # Paso 1: Estandarizar la variable 'vv' para tener media 0 y desviación estándar 1
  vv <- scale(vv)
  
  # Paso 2: Asegurar que todos los valores de 'vv' sean positivos
  # Esto es necesario para algunas transformaciones (como logaritmo y raíz) que no están definidas para valores negativos
  vv <- vv + abs(min(vv, na.rm = TRUE)) * 1.0001
  
  # Paso 3: Generar diferentes transformaciones de 'vv'
  posiblesTransf <- data.frame(
    x = vv,                       # Variable original estandarizada
    logx = log(vv),               # Logaritmo natural
    expx = exp(vv),               # Exponencial
    sqrx = vv^2,                  # Cuadrado
    sqrtx = sqrt(vv),             # Raíz cuadrada
    cuartax = vv^4,               # Cuarta potencia
    raiz4 = vv^(1/4)              # Raíz cuarta
  )
  
  # Paso 4: Calcular la correlación entre 'target' y cada transformación de 'vv'
  # Se usa 'use = "complete.obs"' para manejar valores faltantes
  correlaciones <- abs(cor(target, posiblesTransf, use = "complete.obs"))
  
  # Paso 5: Identificar la transformación que maximiza la correlación
  idx_max_cor <- which.max(correlaciones)
  
  # Paso 6: Retornar el nombre de la mejor transformación y la variable transformada correspondiente
  nombre_mejor_transf <- colnames(posiblesTransf)[idx_max_cor]
  mejor_variable <- posiblesTransf[, idx_max_cor]
  
  return(list(nombre_mejor_transf, mejor_variable))
}


# Calcula el V de Cramer entre dos variables (medida de asociación para variables categóricas)
Vcramer <- function(v, target) {
  # Entrada:
  # - v: Variable de entrada (numérica o categórica).
  # - target: Variable objetivo (numérica o categórica).
  #
  # Salida:
  # - El valor del coeficiente V de Cramer entre 'v' y 'target'.
  
  # Paso 1: Convertir 'v' en categórica si es numérica
  if (is.numeric(v)) {
    # Se discretiza 'v' en quintiles para crear categorías
    v <- cut(v, breaks = unique(quantile(v, probs = seq(0, 1, 0.2), na.rm = TRUE)), include.lowest = TRUE)
  }
  
  # Paso 2: Convertir 'target' en categórica si es numérica
  if (is.numeric(target)) {
    # Se discretiza 'target' en quintiles
    target <- cut(target, breaks = unique(quantile(target, probs = seq(0, 1, 0.2), na.rm = TRUE)), include.lowest = TRUE)
  }
  
  # Paso 3: Calcular la tabla de contingencia entre 'v' y 'target'
  tabla_contingencia <- table(v, target)
  
  # Paso 4: Calcular el V de Cramer usando la tabla de contingencia
  valor_v_cramer <- cramer.v(tabla_contingencia)
  
  return(valor_v_cramer)
}

# Busca la transformación de una variable numérica que maximiza el V de Cramer con una variable objetivo binaria
mejorTransfVcramer <- function(vv, target) {
  # Entrada:
  # - vv: Variable numérica que se desea transformar.
  # - target: Variable objetivo binaria.
  #
  # Salida:
  # - Una lista que contiene:
  #   1. El nombre de la transformación que maximiza el V de Cramer con 'target'.
  #   2. La variable transformada correspondiente.
  
  # Paso 1: Estandarizar la variable 'vv'
  vv <- scale(vv)
  
  # Paso 2: Asegurar valores positivos en 'vv' para las transformaciones
  vv <- vv + abs(min(vv, na.rm = TRUE)) * 1.0001
  
  # Paso 3: Generar diferentes transformaciones de 'vv'
  posiblesTransf <- data.frame(
    x = vv,
    logx = log(vv),
    expx = exp(vv),
    sqrx = vv^2,
    sqrtx = sqrt(vv),
    cuartax = vv^4,
    raiz4 = vv^(1/4)
  )
  
  # Paso 4: Calcular el V de Cramer entre 'target' y cada transformación de 'vv'
  v_cramer_vals <- apply(posiblesTransf, 2, function(x) Vcramer(x, target))
  
  # Paso 5: Identificar la transformación que maximiza el V de Cramer
  idx_max_v_cramer <- which.max(v_cramer_vals)
  
  # Paso 6: Retornar el nombre y la variable transformada correspondiente
  nombre_mejor_transf <- colnames(posiblesTransf)[idx_max_v_cramer]
  mejor_variable <- posiblesTransf[, idx_max_v_cramer]
  
  return(list(nombre_mejor_transf, mejor_variable))
}

# Realiza la transformación automática de variables numéricas para maximizar su relación con la variable objetivo
Transf_Auto <- function(matriz, target) {
  # Entrada:
  # - matriz: Data frame con variables numéricas de entrada.
  # - target: Variable objetivo (numérica o binaria).
  #
  # Salida:
  # - Data frame con las variables transformadas que maximizan la correlación (si 'target' es numérica)
  #   o el V de Cramer (si 'target' es binaria).
  
  if (is.numeric(target)) {
    # Si 'target' es numérica, maximizar la correlación
    # Aplicar 'mejorTransfCorr' a cada columna de 'matriz'
    aux <- data.frame(apply(matriz, 2, function(x) mejorTransfCorr(x, target)[[2]]))
    # Obtener los nombres de las mejores transformaciones
    aux2 <- apply(matriz, 2, function(x) mejorTransfCorr(x, target)[[1]])
    # Renombrar las columnas con el nombre de la transformación
    names(aux) <- paste0(aux2, names(aux2))
  } else {
    # Si 'target' es binaria, maximizar el V de Cramer
    aux <- data.frame(apply(matriz, 2, function(x) mejorTransfVcramer(x, target)[[2]]))
    aux2 <- apply(matriz, 2, function(x) mejorTransfVcramer(x, target)[[1]])
    names(aux) <- paste0(aux2, names(aux2))
  }
  
  return(aux)
}

graficoVcramer <- function(matriz, target) {
  # Genera un gráfico de barras con el V de Cramer de cada variable con respecto a la variable objetivo
  # Entrada:
  # - matriz: Data frame con variables de entrada (numéricas o categóricas).
  # - target: Variable objetivo categórica o binaria.
  #
  # Salida:
  # - Gráfico de barras mostrando el V de Cramer de cada variable.
  
  # Paso 1: Calcular el V de Cramer para cada variable
  salidaVcramer <- sapply(matriz, function(x) Vcramer(x, target))
  
  # Paso 2: Ordenar los valores de mayor a menor
  salidaVcramer_ordenado <- sort(salidaVcramer, decreasing = TRUE)
  
  # Paso 3: Crear el gráfico de barras
  barplot(
    salidaVcramer_ordenado,
    las = 2,            # Rotar las etiquetas del eje X
    ylim = c(0, 1),     # Establecer límites del eje Y
    main = "Importancia de variables según V de Cramer",
    ylab = "V de Cramer"
  )
}




# Calcula el coeficiente de determinación R² de un modelo de regresión lineal en un conjunto de datos
Rsq <- function(modelo, varObj, datos) {
  # Calcula el coeficiente de determinación R² de un modelo de regresión lineal en un conjunto de datos
  # Entrada:
  # - modelo: Modelo de regresión lineal ajustado.
  # - varObj: Nombre de la variable objetivo continua.
  # - datos: Data frame con los datos donde se evaluará el modelo.
  #
  # Salida:
  # - Valor de R² en los datos proporcionados.
  
  # Paso 1: Obtener las predicciones del modelo
  testpredicted <- predict(modelo, newdata = datos)
  
  # Paso 2: Obtener los valores reales de la variable objetivo
  testReal <- datos[, varObj]
  
  # Paso 3: Calcular la suma de los cuadrados de los errores (SSE)
  sse <- sum((testpredicted - testReal) ^ 2)
  
  # Paso 4: Calcular la suma total de cuadrados (SST)
  sst <- sum((testReal - mean(testReal)) ^ 2)
  
  # Paso 5: Calcular R²
  R_squared <- 1 - sse / sst
  
  return(R_squared)
}

# Calcula el pseudo-R² de McFadden para un modelo de regresión logística
pseudoR2 <- function(modelo, dd, nombreVar) {
  # Entrada:
  # - modelo: Modelo de regresión logística ajustado.
  # - dd: Data frame con los datos donde se evaluará el modelo.
  # - nombreVar: Nombre de la variable objetivo binaria.
  #
  # Salida:
  # - Valor del pseudo-R² de McFadden.
  
  # Paso 1: Obtener las predicciones del modelo (probabilidades)
  pred.out.link <- predict(modelo, dd, type = "response")
  
  # Paso 2: Ajustar un modelo nulo (solo intercepto)
  mod.out.null <- glm(as.formula(paste(nombreVar, "~1")), family = binomial, data = dd)
  
  # Paso 3: Obtener las predicciones del modelo nulo
  pred.out.linkN <- predict(mod.out.null, dd, type = "response")
  
  # Paso 4: Calcular el logaritmo de verosimilitud del modelo completo
  LL_full <- sum(
    (dd[, nombreVar] == "Clase1") * log(pred.out.link) +
      (dd[, nombreVar] == "Clase0") * log(1 - pred.out.link)
  )
  
  # Paso 5: Calcular el logaritmo de verosimilitud del modelo nulo
  LL_null <- sum(
    (dd[, nombreVar] == "Clase1") * log(pred.out.linkN) +
      (dd[, nombreVar] == "Clase0") * log(1 - pred.out.linkN)
  )
  
  # Paso 6: Calcular el pseudo-R² de McFadden
  pseudo_R2 <- 1 - LL_full / LL_null
  
  return(pseudo_R2)
}


# Genera un gráfico mostrando la importancia de las variables en un modelo de regresión logística
impVariablesLog <- function(modelo, nombreVar, dd = data_train) {
  # Entrada:
  # - modelo: Modelo de regresión logística ajustado.
  # - nombreVar: Nombre de la variable objetivo binaria.
  # - dd: Data frame con los datos de entrenamiento (por defecto 'data_train').
  #
  # Salida:
  # - Gráfico de barras horizontal mostrando la importancia de las variables.
  
  # Paso 1: Ajustar un modelo nulo (solo intercepto)
  null <- glm(as.formula(paste(nombreVar, "~1")), data = dd, family = binomial)
  
  # Paso 2: Realizar un paso de eliminación hacia atrás
  aux2 <- capture.output(
    aux <- step(
      modelo,
      scope = list(lower = null, upper = modelo),
      direction = "backward",
      k = 0,
      steps = 1
    )
  )
  
  # Paso 3: Extraer información sobre las variables eliminadas
  aux3 <- read.table(textConnection(aux2[grep("-", aux2)]))[, c(2, 5)]
  colnames(aux3) <- c("Variable", "Deviance")
  
  # Paso 4: Calcular la importancia de cada variable
  aux3$PseudoR2 <- (aux3$Deviance - modelo$deviance) / modelo$null.deviance
  
  # Paso 5: Crear el gráfico de barras horizontal
  barplot(
    aux3$PseudoR2,
    names.arg = aux3$Variable,
    las = 2,
    horiz = TRUE,
    main = "Importancia de las variables (Pseudo-R²)",
    xlab = "Pseudo-R²",
    col = "lightblue"
  )
}

# Calcula medidas de calidad para un modelo de regresión logística dado un punto de corte
sensEspCorte <- function(modelo, dd, nombreVar, ptoCorte, evento) {
  # Entrada:
  # - modelo: Modelo de regresión logística ajustado.
  # - dd: Data frame con los datos para evaluar el modelo.
  # - nombreVar: Nombre de la variable objetivo binaria.
  # - ptoCorte: Punto de corte para clasificar las probabilidades en clases.
  # - evento: Valor de la clase positiva en la variable objetivo.
  #
  # Salida:
  # - Vector con medidas de rendimiento: Exactitud, Sensibilidad, Especificidad, Valor predictivo positivo y negativo.
  
  # Paso 1: Obtener las probabilidades predichas
  probs <- predict(modelo, newdata = dd, type = "response")
  
  # Paso 2: Clasificar las probabilidades según el punto de corte
  predicciones <- factor(
    ifelse(probs > ptoCorte, evento, setdiff(levels(dd[, nombreVar]), evento)),
    levels = levels(dd[, nombreVar])
  )
  
  # Depuración: Mostrar tabla de predicciones
  #print(table(predicciones))
  
  # Paso 3: Calcular la matriz de confusión
  cm <- confusionMatrix(data = predicciones, reference = dd[, nombreVar], positive = evento)
  
  # Paso 4: Extraer las medidas de rendimiento
  medidas <- c(cm$overall[1],cm$byClass[1:4])
  
  return(medidas)
}

# Genera una fórmula con todas las posibles interacciones entre variables, considerando interacciones con variables categóricas
formulaInteracciones <- function(data, posicion) {
  # Entrada:
  # - data: Data frame con las variables de entrada.
  # - posicion: Posición (índice) de la variable objetivo en el data frame.
  #
  # Salida:
  # - Una cadena de texto que representa una fórmula con todas las variables y sus interacciones.
  
  listaFactores <- c()  # Lista para almacenar índices de variables categóricas
  nombres <- names(data)
  
  # Paso 1: Iniciar la fórmula con la variable objetivo
  lista <- paste(nombres[posicion], '~')
  
  # Paso 2: Recorrer las variables para construir la fórmula
  for (i in setdiff(1:length(nombres), posicion)) {
    # Añadir la variable actual a la fórmula
    lista <- paste(lista, nombres[i], '+')
    
    # Si la variable es categórica, generar interacciones
    if (is.factor(data[[i]])) {
      listaFactores <- c(listaFactores, i)
      # Crear interacciones con variables restantes que no sean la variable objetivo ni factores ya procesados
      for (j in setdiff(1:length(nombres), c(posicion, listaFactores))) {
        lista <- paste(lista, nombres[i], ':', nombres[j], '+')
      }
    }
  }
  
  # Paso 3: Eliminar el último '+' sobrante
  lista <- substr(lista, 1, nchar(lista) - 1)
  
  # Retornar la fórmula completa
  return(lista)
}

modelEffectSizes <- function(Model, Print = TRUE, Digits = 4) {
  # Entrada:
  # - Model: Un objeto de modelo lineal ajustado (por ejemplo, usando lm()).
  # - Print: Un valor booleano. Si es TRUE, muestra los resultados en pantalla. Si es FALSE, sólo devuelve el resultado sin imprimir.
  # - Digits: Número de dígitos decimales para redondear los resultados impresos.
  #
  # Salida:
  # - Una lista con:
  #   - Efectos: Una matriz con los valores de SSR (suma de cuadrados de la regresión), grados de libertad, eta cuadrado parcial (pEta-sqr), y delta R² (dR-sqr) para cada efecto en el modelo.
  #   - SSE: Suma de cuadrados del error (residual).
  #   - SST: Suma de cuadrados total de la variable dependiente (DV).
  # 
  # Nota:
  #   - pEta-sqr: Eta cuadrado parcial mide la proporción de varianza explicada por cada efecto en relación con el error.
  #   - dR-sqr (delta R²): Mide el cambio en R² cuando se incluye un efecto específico en el modelo. Indica la
  #     contribución individual de cada variable a la varianza explicada total (SST) de la variable dependiente. Un
  #     valor más alto de dR-sqr para una variable implica una mayor importancia relativa en el modelo.
  
  # Verificar si el modelo incluye un intercepto
  # El atributo "intercept" del objeto Model$terms indica si el modelo tiene intercepto (1) o no (0).
  HasIntercept <- (attr(Model$terms, "intercept"))
  
  # Obtener tabla ANOVA de tipo III usando car::Anova()
  # car::Anova() realiza un ANOVA de tipo III, adecuado para modelos con factores categóricos.
  tANOVA <- Anova(Model, type = 3)  
  
  # Número de efectos en el modelo (excluyendo el error residual)
  nEffects <- nrow(tANOVA) - 1
  
  # Inicializar matriz para almacenar SSR, grados de libertad, eta cuadrado parcial y delta R²
  tSS <- matrix(NA, nEffects, 4)
  rownames(tSS) <- row.names(tANOVA)[1:nEffects]  # Nombres de los efectos
  colnames(tSS) <- c('SSR', 'df', 'pEta-sqr', 'dR-sqr')  # Nombres de las columnas
  
  # Calcular SSE (suma de cuadrados del error) y SST (suma de cuadrados total de la DV)
  SSE <- sum(residuals(Model)^2)
  SST <- sum((Model$model[, 1] - mean(Model$model[, 1]))^2)
  
  # Asignar SSR y grados de libertad de la tabla ANOVA a tSS
  tSS[1:nEffects, 1] <- tANOVA[1:nEffects, 1]  # Columna de SSR (Suma de cuadrados de cada efecto)
  tSS[1:nEffects, 2] <- tANOVA[1:nEffects, 2]  # Columna de df (grados de libertad para cada efecto)
  
  # Calcular eta cuadrado parcial (pEta-sqr) para cada efecto
  # pEta-sqr = SSR efecto / (SSR efecto + SSE)
  tSS[1:nEffects, 3] <- tSS[1:nEffects, 1] / (SSE + tSS[1:nEffects, 1])
  
  # Calcular delta R² (dR-sqr) solo si el modelo tiene intercepto y al menos dos efectos
  # dR-sqr = SSR efecto / SST (cambio en R²)
  # dR-sqr representa la cantidad de R² explicada adicionalmente por cada efecto individual en el modelo. Es útil
  # para identificar la importancia de cada variable en términos de su contribución al R² global del modelo.
  # Si el modelo no tiene intercepto, o si el efecto es el intercepto, delta R² no se calcula.
  if (HasIntercept && nEffects > 1) {
    tSS[2:nEffects, 4] <- tSS[2:nEffects, 1] / SST
  }
  
  # Crear una lista con los resultados, incluyendo SSE y SST
  Results <- list(Effects = tSS, SSE = SSE, SST = SST)
  
  # Si Print es TRUE, imprimir los resultados en pantalla
  if (Print) {
    # Imprimir llamada al modelo
    print(Model$call)
    cat('\n', 'Coeficientes\n', sep = '')
    
    # Imprimir la matriz de efectos redondeada a los decimales especificados
    print(round(Results$Effects, digits = Digits))
    
    # Imprimir SSE y SST con un decimal de precisión
    cat(sprintf('\nSuma de cuadrados de errores (SSE): %.1f\n', Results$SSE), sep = '')
    cat(sprintf('Suma de cuadrados total (SST): %.1f\n', Results$SST), sep = '')
  }
  
  # Devolver los resultados invisiblemente (sin mostrar en pantalla si Print = FALSE)
  invisible(Results)
}


validacion_cruzada_repetida <- function(num_folds, num_reps, modelos, data) {
  # Propósito:
  #   Esta función realiza una validación cruzada repetida en múltiples modelos de regresión lineal,
  #   manteniendo los nombres originales de los modelos. Evalúa el rendimiento de cada modelo en términos de R^2,
  #   calculando el promedio y la desviación estándar de R^2 en múltiples repeticiones de la validación cruzada,
  #   para proporcionar una estimación robusta del rendimiento y la estabilidad de cada modelo.
  #
  # Entrada:
  # - num_folds: Número de folds (grupos) para la validación cruzada (por ejemplo, 5 para validación cruzada 5-fold).
  # - num_reps: Número de repeticiones de la validación cruzada (por ejemplo, 20 para 20 repeticiones de la 5-fold).
  # - modelos: Una lista con los modelos a evaluar, nombrados con sus nombres originales (ejemplo: "modelo3", "modelo4", etc.).
  # - data: Conjunto de datos sobre el cual se realiza la validación cruzada.
  #
  # Salida:
  # - Un data frame con los resultados de R^2 para cada repetición y fold de cada modelo,
  #   que permite comparar la variabilidad y rendimiento promedio de cada modelo.
  #   Además, la función imprime:
  #   - Un boxplot de los valores de R^2 por modelo.
  #   - El R^2 medio y la desviación estándar de cada modelo.
  #   - El número de parámetros de cada modelo.
  
  # Inicializar una lista para almacenar los resultados de cada modelo
  lista_resultados <- list()
  
  # Realizar validación cruzada para cada modelo en la lista `modelos`
  for (nombre_modelo in names(modelos)) {
    # Obtener el modelo usando su nombre en la lista `modelos`
    modelo <- modelos[[nombre_modelo]]
    
    # Realizar la validación cruzada repetida usando el modelo y los parámetros especificados
    # Paso 1: Definir la fórmula del modelo actual con formula(modelo), que extrae la fórmula del objeto modelo.
    # Paso 2: Utilizar la función train() de la librería caret para entrenar el modelo.
    # - method = "lm" especifica que se usará un modelo de regresión lineal.
    # - trControl establece los parámetros de control de la validación cruzada.
    #     - method = "repeatedcv" indica que usaremos validación cruzada repetida.
    #     - number = num_folds especifica el número de folds, determinado por el argumento de entrada.
    #     - repeats = num_reps especifica el número de repeticiones.
    #     - returnResamp = "all" asegura que se devuelvan todos los resultados de las repeticiones.
    # Paso 3: Los resultados de cada repetición y fold se almacenan en modelo_vc$resample.
    modelo_vc <- train(
      formula(modelo),            # Fórmula del modelo actual
      data = data,                # Conjunto de datos a usar
      method = "lm",              # Método: regresión lineal
      trControl = trainControl(
        method = "repeatedcv",    # Tipo de validación: validación cruzada repetida
        number = num_folds,       # Número de folds en la validación cruzada
        repeats = num_reps,       # Número de repeticiones de la validación cruzada
        returnResamp = "all"      # Devuelve los resultados de todas las repeticiones
      )
    )
    
    # Guardar los resultados de la validación cruzada con el nombre original del modelo
    # Añadir una columna indicando el nombre original del modelo para identificar cada resultado.
    modelo_vc$resample$modelo <- nombre_modelo  
    lista_resultados[[nombre_modelo]] <- modelo_vc$resample  # Almacenar los resultados en la lista
  }
  
  # Combinar todos los resultados de los modelos en un solo data frame
  results <- do.call(rbind, lista_resultados)
  
  # Crear un boxplot de los valores de R^2 por modelo
  # Esto permite visualizar la distribución de R^2 para cada modelo, facilitando la comparación de su rendimiento.
  boxplot(Rsquared ~ modelo, data = results, main = "R^2 por Modelo",
          xlab = "Modelo", ylab = "R^2")
  
  # Calcular el R^2 medio para cada modelo usando aggregate
  # Esto muestra el rendimiento promedio de cada modelo, ayudando a identificar cuál es el mejor.
  r2_mean <- aggregate(Rsquared ~ modelo, data = results, mean)
  
  # Calcular la desviación estándar de R^2 para cada modelo
  # La desviación estándar indica la estabilidad del rendimiento del modelo en diferentes particiones y repeticiones.
  r2_sd <- aggregate(Rsquared ~ modelo, data = results, sd)
  
  # Mostrar los resultados de R^2 medio y desviación estándar
  cat("\nPromedio de R^2 por modelo:\n")
  print(r2_mean)
  
  cat("\nDesviación estándar de R^2 por modelo:\n")
  print(r2_sd)
  
  # Calcular y mostrar el número de parámetros para cada modelo
  # Se usa sapply() para calcular el número de coeficientes en cada modelo, lo cual es útil para evaluar la complejidad del modelo.
  num_parametros <- sapply(modelos, function(mod) length(coef(mod)))
  
  # Crear un data frame para mostrar el número de parámetros por modelo
  cat("\nNúmero de parámetros por modelo:\n")
  print(data.frame(Modelo = names(modelos), Num_Parametros = num_parametros))
  
  # Devolver el data frame de resultados para análisis adicional si se necesita
  return(results)
}

validacion_cruzada_logistica <- function(num_folds, num_reps, modelos, data) {
  # Propósito:
  #   Esta función realiza una validación cruzada repetida en múltiples modelos de regresión logística.
  #   Evalúa el rendimiento de cada modelo en términos del área bajo la curva ROC (AUC),
  #   calculando el promedio y la desviación estándar de AUC en múltiples repeticiones de la validación cruzada,
  #   para proporcionar una estimación robusta del rendimiento y la estabilidad de cada modelo.
  #
  # Parámetros de entrada:
  # - num_folds: Número de folds (grupos) para la validación cruzada (por ejemplo, 5 para validación cruzada 5-fold).
  # - num_reps: Número de repeticiones de la validación cruzada (por ejemplo, 20 para 20 repeticiones de la 5-fold).
  # - modelos: Una lista con los modelos de regresión logística a evaluar, nombrados con sus nombres originales
  #   (ejemplo: "modelo1", "modelo2", etc.). Cada elemento debe ser un objeto `glm` ya ajustado.
  # - data: Conjunto de datos sobre el cual se realiza la validación cruzada. Debe contener las variables explicativas y objetivo.
  #
  # Salida:
  # - results: Un data frame con los resultados de AUC para cada repetición y fold de cada modelo.
  #   Además, la función:
  #   - Crea un boxplot de los valores de AUC por modelo.
  #   - Imprime el AUC medio y la desviación estándar de cada modelo.
  #   - Imprime el número de parámetros de cada modelo.
  
  library(caret)
  library(pROC)
  
  # Inicializar una lista para almacenar los resultados de cada modelo
  lista_resultados <- list()
  
  # Realizar validación cruzada para cada modelo en la lista `modelos`
  for (nombre_modelo in names(modelos)) {
    # Obtener el modelo usando su nombre en la lista `modelos`
    modelo <- modelos[[nombre_modelo]]
    
    # Realizar la validación cruzada repetida usando el modelo y los parámetros especificados
    modelo_vc <- train(
      formula(modelo),            # Fórmula del modelo actual
      data = data,                # Conjunto de datos a usar
      method = "glm",             # Método: regresión logística
      family = "binomial",        # Familia binomial para clasificación
      metric = "ROC",             # Métrica de evaluación: AUC (curva ROC)
      trControl = trainControl(
        method = "repeatedcv",    # Tipo de validación: validación cruzada repetida
        number = num_folds,       # Número de folds en la validación cruzada
        repeats = num_reps,       # Número de repeticiones de la validación cruzada
        classProbs = TRUE,        # Necesario para calcular probabilidades
        summaryFunction = twoClassSummary, # Evaluar usando ROC, Sensibilidad y Especificidad
        returnResamp = "all"      # Devuelve los resultados de todas las repeticiones
      )
    )
    
    # Guardar los resultados de la validación cruzada con el nombre original del modelo
    modelo_vc$resample$modelo <- nombre_modelo  
    lista_resultados[[nombre_modelo]] <- modelo_vc$resample
  }
  
  # Combinar todos los resultados de los modelos en un solo data frame
  results <- do.call(rbind, lista_resultados)
  
  # Crear un boxplot de los valores de AUC por modelo
  boxplot(ROC ~ modelo, data = results, main = "AUC por Modelo",
          xlab = "Modelo", ylab = "AUC")
  
  # Calcular el AUC medio para cada modelo usando aggregate
  auc_mean <- aggregate(ROC ~ modelo, data = results, mean)
  
  # Calcular la desviación estándar de AUC para cada modelo
  auc_sd <- aggregate(ROC ~ modelo, data = results, sd)
  
  # Mostrar los resultados de AUC medio y desviación estándar
  cat("\nPromedio de AUC por modelo:\n")
  print(auc_mean)
  
  cat("\nDesviación estándar de AUC por modelo:\n")
  print(auc_sd)
  
  # Calcular y mostrar el número de parámetros para cada modelo
  num_parametros <- sapply(modelos, function(mod) length(coef(mod)))
  cat("\nNúmero de parámetros por modelo:\n")
  print(data.frame(Modelo = names(modelos), Num_Parametros = num_parametros))
  
  # Devolver el data frame de resultados para análisis adicional si se necesita
  return(results)
}

seleccion_aleatoria_variables <- function(data, formula_completa, var_objetivo, repeticiones = 100, proporcion = 0.8, criterio = "BIC") {
  # Propósito:
  #   Esta función realiza una selección aleatoria de variables utilizando el método Stepwise en múltiples submuestras.
  #   Cada submuestra selecciona variables de manera independiente a través de un procedimiento de selección Stepwise.
  #   La función devuelve los modelos generados y su frecuencia de repetición, permitiendo identificar los modelos
  #   que se repiten con mayor frecuencia y evaluar su rendimiento frente a otros modelos.
  #
  # Parámetros de entrada:
  # - data: Data frame completo de entrenamiento que incluye todas las variables (originales, transformadas e interacciones).
  # - formula_completa: Fórmula que incluye todas las posibles variables y sus interacciones.
  # - var_objetivo: Nombre de la variable objetivo (como una cadena de texto).
  # - repeticiones: Número de veces que se repite el procedimiento de selección en submuestras (por defecto, 100).
  # - proporcion: Proporción de datos de entrenamiento utilizada en cada submuestra (por defecto, 0.8).
  # - criterio: Criterio de selección utilizado, "AIC" o "BIC" (por defecto, "BIC").
  #
  # Salida:
  # - Un data frame con la frecuencia de aparición de cada modelo generado, ordenado de mayor a menor frecuencia.
  
  # Lista para almacenar los modelos generados en cada iteración
  modelosGenerados <- c()
  
  # Determinar el valor de k para el criterio de selección
  k_valor <- ifelse(criterio == "AIC", 2, log(nrow(data)))
  
  # Iterar el proceso de selección aleatoria de variables en múltiples submuestras
  for (i in 1:repeticiones) {
    set.seed(12345 + i)  # Fijar semilla para reproducibilidad
    
    # Crear una submuestra aleatoria de datos de acuerdo con la proporción especificada
    # Seleccionamos filas de data según la proporción (70% por defecto)
    subsample <- data[sample(1:nrow(data), round(proporcion * nrow(data)), replace = TRUE), ]
    
    # Definir el modelo nulo (solo el intercepto) y el modelo completo con todas las variables
    null <- lm(as.formula(paste(var_objetivo, "~ 1")), data = subsample)
    full <- lm(formula_completa, data = subsample)
    
    # Realizar selección de variables con Stepwise
    # - `scope` define el rango de modelos posibles (nulo como límite inferior, completo como límite superior).
    # - `direction = "both"` permite tanto la adición como eliminación de variables en cada paso.
    # - `trace = 0` desactiva la salida de cada paso en la consola.
    # - `k = k_valor` ajusta el criterio de selección (BIC por defecto).
    modeloAux <- step(null, scope = list(lower = null, upper = full), direction = "both", trace = 0, k = k_valor)
    
    # Almacenar el modelo seleccionado en esta iteración, ordenando los términos para que sean comparables
    modelo_formula <- paste(sort(unlist(strsplit(as.character(formula(modeloAux))[3], " [+] "))), collapse = "+")
    modelosGenerados <- c(modelosGenerados, modelo_formula)
  }
  
  # Calcular la frecuencia de aparición de cada modelo único
  # Esto permite identificar los modelos que se repiten con mayor frecuencia en las submuestras.
  modelo_frecuencia <- as.data.frame(table(modelosGenerados))
  
  # Ordenar los modelos por frecuencia en orden descendente
  modelo_frecuencia <- modelo_frecuencia[order(-modelo_frecuencia$Freq), ]
  
  # Renombrar columnas para mayor claridad
  colnames(modelo_frecuencia) <- c("Modelo", "Frecuencia")
  
  # Devolver la tabla de frecuencia de modelos
  return(modelo_frecuencia)
}

seleccion_aleatoria_variables_logit <- function(data, formula_completa, var_objetivo, repeticiones = 100, proporcion = 0.8, criterio = "BIC") {
  # Propósito:
  #   Esta función realiza una selección aleatoria de variables utilizando el método Stepwise en múltiples submuestras.
  #   Cada submuestra selecciona variables de manera independiente a través de un procedimiento de selección Stepwise.
  #   La función devuelve los modelos generados y su frecuencia de repetición, permitiendo identificar los modelos
  #   que se repiten con mayor frecuencia y evaluar su rendimiento frente a otros modelos.
  #
  # Parámetros de entrada:
  # - data: Data frame completo de entrenamiento que incluye todas las variables (originales, transformadas e interacciones).
  # - formula_completa: Fórmula que incluye todas las posibles variables y sus interacciones.
  # - var_objetivo: Nombre de la variable objetivo (como una cadena de texto).
  # - repeticiones: Número de veces que se repite el procedimiento de selección en submuestras (por defecto, 100).
  # - proporcion: Proporción de datos de entrenamiento utilizada en cada submuestra (por defecto, 0.8).
  # - criterio: Criterio de selección utilizado, "AIC" o "BIC" (por defecto, "BIC").
  #
  # Salida:
  # - Un data frame con la frecuencia de aparición de cada modelo generado, ordenado de mayor a menor frecuencia.
  
  # Lista para almacenar los modelos generados en cada iteración
  modelosGenerados <- c()
  
  # Determinar el valor de k para el criterio de selección
  k_valor <- ifelse(criterio == "AIC", 2, log(nrow(data)))
  
  # Iterar el proceso de selección aleatoria de variables en múltiples submuestras
  for (i in 1:repeticiones) {
    set.seed(1234 + i)  # Fijar semilla para reproducibilidad
    
    # Crear una submuestra utilizando createDataPartition para mantener la proporción de la variable objetivo
    trainIndex <- createDataPartition(data[[var_objetivo]], p = proporcion, list = FALSE)
    subsample <- data[trainIndex, ]
    
    # Definir el modelo nulo (solo el intercepto) y el modelo completo con todas las variables
    null <- glm(as.formula(paste(var_objetivo, "~ 1")), data = subsample, family = binomial)
    full <- glm(formula_completa, data = subsample, family = binomial)
    
    # Realizar selección de variables con Stepwise
    # - `scope` define el rango de modelos posibles (nulo como límite inferior, completo como límite superior).
    # - `direction = "both"` permite tanto la adición como eliminación de variables en cada paso.
    # - `trace = 0` desactiva la salida de cada paso en la consola.
    # - `k = k_valor` ajusta el criterio de selección (BIC por defecto).
    modeloAux <- tryCatch({
      step(null, scope = list(lower = null, upper = full), direction = "both", trace = 0, k = k_valor)
    }, error = function(e) {
      return(NULL)  # Manejar errores devolviendo NULL
    })
    
    # Si hubo un error, pasar a la siguiente iteración
    if (is.null(modeloAux)) next
    
    # Almacenar el modelo seleccionado en esta iteración, ordenando los términos para que sean comparables
    modelo_formula <- paste(sort(unlist(strsplit(as.character(formula(modeloAux))[3], " [+] "))), collapse = "+")
    modelosGenerados <- c(modelosGenerados, modelo_formula)
  }
  
  # Calcular la frecuencia de aparición de cada modelo único
  # Esto permite identificar los modelos que se repiten con mayor frecuencia en las submuestras.
  modelo_frecuencia <- as.data.frame(table(modelosGenerados))
  
  # Ordenar los modelos por frecuencia en orden descendente
  modelo_frecuencia <- modelo_frecuencia[order(-modelo_frecuencia$Freq), ]
  
  # Renombrar columnas para mayor claridad
  colnames(modelo_frecuencia) <- c("Modelo", "Frecuencia")
  
  # Devolver la tabla de frecuencia de modelos
  return(modelo_frecuencia)
}