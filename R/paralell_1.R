# Ejercico 1 de paralelización. Foreach + doParallel


# primero se identifica el numero de nucleos
parallel::detectCores()

library(foreach)
library(doParallel)

# Datos y parametros
n_repetitions <- 1e4
iris_data <- iris |>
  dplyr::filter(Species != "setosa")

# Numero maximo de nucleos del sistema
max_cores <- parallel::detectCores()   

# GUardado
resultados <- data.frame(
  nucleos  = integer(0),
  segundos = numeric(0)
)

# Bucle desde 2 hasta el maximo de cores
for (n_cores in 2:max_cores) {
  
  cat(sprintf("Probando con %d nucleos...\n", n_cores))
  
  # Registramos ese numero de cores
  registerDoParallel(cores = n_cores)
  
  # Corremos el bootstrap midiendo el tiempo
  tiempo <- system.time({
    res_coefs <- foreach(index = 1:n_repetitions) %dopar% {
      sample_individuals <- sample(85, 85, replace = TRUE)
      model_res <- glm(
        iris_data[sample_individuals, "Species"] ~ iris_data[sample_individuals, "Petal.Length"],
        family = binomial
      )
      coefficients(model_res)
    }
  })
  
  # necesario aprar el cluster
  stopImplicitCluster()
  
  # Guardamos el tiempo real (elapsed) de esta vuelta
  resultados <- rbind(
    resultados,
    data.frame(nucleos = n_cores, segundos = tiempo["elapsed"])
  )
}

# Resultados
print(resultados, row.names = FALSE)

# Grafico para ver la tendencia
plot(resultados$nucleos, resultados$segundos,
     type = "b", pch = 19,
     xlab = "Numero de nucleos",
     ylab = "Tiempo (segundos)",
     main = "Bootstrap: tiempo segun nucleos")

# Guardar el gráfico como imagen en la carpeta outputs (Ejercico final, paso 3) 
# Me aseguro de que exista la carpeta outputs/ dentro del proyecto
if (!dir.exists("outputs")) dir.create("outputs")

# Repito el mismo grafico pero volcandolo a un PNG en lugar de a la pantalla
png("outputs/benchmark_parallel_I.png", width = 800, height = 600)
plot(resultados$nucleos, resultados$segundos,
     type = "b", pch = 19,
     xlab = "Numero de nucleos",
     ylab = "Tiempo (segundos)",
     main = "Bootstrap: tiempo segun nucleos")
dev.off()

# Pregunta ¿Siempre mejoran los tiempos al aumentar el número de núcleos?

# En este caso no, ya que puede tomar el mismo tiempo usar 3, 4 u 8 nucleos y solo se ganan 4 segundos menos que
# usar solo dos nucleos por lo que mas nucleos no siempre significa tiempos de ejecución más cortos.



# Pregunta ¿puede soportar la memoria los ejemplos?

# Se puede, pero porque se trata de un conjunto de datos pequeño. Si se toma en cuenta que
# con mis 8 nucles se tendrían 8 copias del conjunto de datos a la vez, el ordenador puede soportar la carga, pero 
# si se trataran de datos metoerologicos como los del ejercicio anterior en el que tuve que suspender un proceso
# es muy proibable que no. Es necesario identificar cuando conviene paralelizar una tarea teniendo en cuenta lo anterior




## Segunda parte----------------


library(purrr)
library(mirai)

# Numero optimo de nucleos
n_optimo <- resultados$nucleos[which.min(resultados$segundos)]

# Metodo foreach + doParallel (el del ejercicio anterior)
registerDoParallel(cores = n_optimo)
t_foreach <- system.time({
  res_foreach <- foreach(index = 1:n_repetitions) %dopar% {
    sample_individuals <- sample(85, 85, replace = TRUE)
    model_res <- glm(
      iris_data[sample_individuals, "Species"] ~ iris_data[sample_individuals, "Petal.Length"],
      family = binomial
    )
    coefficients(model_res)
  }
})
stopImplicitCluster()

# Metodo B: purrr::map + in_parallel (mirai)

daemons(n_optimo)          
t_mirai <- system.time({
  res_mirai <- map(
    1:n_repetitions,
    in_parallel(
      \(index) {
        sample_individuals <- sample(85, 85, replace = TRUE)
        model_res <- glm(
          iris_data[sample_individuals, "Species"] ~ iris_data[sample_individuals, "Petal.Length"],
          family = binomial
        )
        coefficients(model_res)
      },
      iris_data = iris_data    
    )
  )
})
daemons(0)                 

# Comparacion de tiempos (elapsed = tiempo de reloj)
comparacion <- data.frame(
  metodo   = c("foreach+doParallel", "mirai+in_parallel"),
  segundos = c(t_foreach["elapsed"], t_mirai["elapsed"])
)
cat("Comparacion paso 4:")
print(comparacion, row.names = FALSE)

# Pregunta ¿hay alguna diferencia?

# Existen diferencias, si se utiliza el metodo foreach + do Parallel le toma 5.44 segundos, 
# mientras que usando purr y mirai aumenta dos segundos más (7.41). Se trata de una diferencia
# minima