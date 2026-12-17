#Con este script analizo las respuestas emocionales frente a jugar con cada una de las categorias.
library(reshape2)
library(stringr)
library(ez)
library(lme4)
library(lmerTest)
library(carData)
library(car)
library(emmeans)
library(ggplot2)
library(lmerTest)
library(cowplot)
library(ggpubr)
library(plotrix)
library(dplyr)
library(plyr)
library(knitr)
library(rmarkdown)


#----LEVANTO DATOS----
emocionales = read.csv("./emocionales/emocionales.csv")
emocionales$codigo=as.factor(emocionales$codigo)
psicologicos = read.csv("./psicologicos/psicologicos.csv")
cuestionarios = right_join(x=emocionales, y= psicologicos, by= "codigo")
cuestionarios <- cuestionarios %>% filter(cuestionarios$descartar==0)

#----FUNCION ANALISIS EMOCION bar plot----
analyse_emotion_estrellas <- function(name, col_ref) {
  col_emocion_desde = which(colnames(cuestionarios)==col_ref);
  col_emocion_hasta = col_emocion_desde + 3;
  col_beck_web = which(colnames(cuestionarios) == "Beck_web")

  emocion_wide = cuestionarios[,c(
    which(colnames(cuestionarios)=="codigo"),
    col_emocion_desde:col_emocion_hasta)];
  #Asegúrate de que la columna Beck_web existe en cuestionarios
  col_beck_web <- which(colnames(cuestionarios) == "Beck_web")
  if (length(col_beck_web) > 0) {
    emocion_wide <- cbind(emocion_wide, cuestionarios[, col_beck_web])
  } else {
    stop("La columna Beck_web no existe en el conjunto de datos cuestionarios.")
  }

  #If there is a N/A in one cell, remove participant in this analysis
  emocion_wide <- emocion_wide[complete.cases(emocion_wide),];

  colnames(emocion_wide) <- c("codigo", "una_estrella", "dos_estrellas", "tres_estrellas", "cuatro_estrellas", "Beck_web")
  emocion=melt(emocion_wide,id=c("codigo"))
  emocion$value = as.numeric(emocion$value)
  print(head(emocion))

  datosGrafico = ddply(emocion,c("variable"),summarize,media=mean(value,na.rm=T),sd = std.error(value,na.rm=T))
  graficoOutcome = ggplot(data = datosGrafico, mapping = aes(x = variable, y = media))
  graficoOutcome=graficoOutcome + geom_bar(stat = "identity", position = "dodge") + geom_errorbar(mapping = aes(x=variable,ymin=pmax(media-sd,0),ymax=media+sd),position = "dodge") +
 scale_x_discrete(labels=c("1 Estrella","2 Estrellas","3 Estrellas","4 Estrellas")) + ylab("Media Emocion Reportada") +   theme(axis.title.x=element_blank()) + scale_y_continuous(limits = c(-1,8)) + xlab("Number of stars of the rival")+ggtitle(name)


  plot(graficoOutcome)

  #anovaOutcome = ezANOVA(data=emocion, dv = value, wid = codigo,within = c("resultadoParticipante","resultadoCojugador"),between = clinico, type = 3, return_aov=TRUE)
  modelo <- lmer(data = emocion, value ~ variable + Beck_web + (1|codigo))
  #print("###### SUMMARY DE MODELO ######")
  #print(summary(modelo))
  anovaOutcome=Anova(modelo,type=3,test.statistic = "F")
  modelo.ref.grid = ref_grid(modelo)
  print("###### RESULTADO DE ANOVA ######")
  print(name)
  print(anovaOutcome)
  print("###### EMMEAN ESTRELLAS ######")
  pairwise.t.test(emocion$value,emocion$variable,p.adjust.method = "bonf",paired = TRUE)
  print(emmeans(modelo.ref.grid,pairwise~variable))
  return(list(modelo.ref.grid, plot(graficoOutcome)))
}

#----FUNCION ANALISIS EMOCION scater plot y barplot----
### Probando efecto del Beck web ###
colores_lineas <- c("green", "yellow", "orange", "red")  # Colores para 1,2,3,4 respectivamente
etiquetas_lineas <- c("1 estrella","2 estrellas","3 estrellas","4 estrellas")

analyse_emotion_estrellas <- function(name, col_ref) {
  col_emocion_desde <- which(colnames(cuestionarios) == col_ref)
  col_emocion_hasta <- col_emocion_desde + 3
  
  emocion_wide <- cuestionarios[, c(
    which(colnames(cuestionarios) == "codigo"),
    col_emocion_desde:col_emocion_hasta
  )]
  
  # If there is a N/A in one cell, remove participant in this analysis
  emocion_wide <- emocion_wide[complete.cases(emocion_wide),]
  
  colnames(emocion_wide) <- c("codigo", "1estrella","2estrellas","3estrellas","4estrellas")
  emocion = melt(emocion_wide, id = c("codigo"))
  emocion$value <- as.numeric(emocion$value)
  
  # Merge Beck_web from cuestionarios to emocion based on codigo
  emocion <- merge(emocion, cuestionarios[, c("codigo", "Beck_web", "sexo")], by = "codigo")
  # Definir los colores para las líneas de tendencia
  colores <- c("green", "yellow", "orange", "red")
  # Convertir la variable 'sexo' a factor para usarla como linetype
  emocion$sexo <- as.factor(emocion$sexo)
  
  #codigo para el grafico de barras
  datosGrafico <- ddply(emocion, "variable", summarize, media = mean(value, na.rm = TRUE), sd = std.error(value, na.rm = TRUE))
  graficoBarra <- ggplot(data = datosGrafico, aes(x = variable, y = media)) +
    geom_bar(stat = "identity", position = "dodge") +
    geom_errorbar(mapping = aes(x = variable, ymin = pmax(media - sd, 0), ymax = media + sd), position = "dodge") +
    scale_x_discrete(labels = c("1 Estrella", "2 Estrellas", "3 Estrellas", "4 Estrellas")) +
    ylab("Media Emocion Reportada") +
    theme(axis.title.x = element_blank()) +
    scale_y_continuous(limits = c(-1, 8)) +
    xlab("Number of stars of the rival") +
    ggtitle(name)
  
  plot(graficoBarra)
  # Código gráfico de dispersión con líneas de tendencia separadas por sexo y por variable
  graficoDispersion <- ggplot(data = emocion, aes(x = Beck_web, y = value, color = variable, )) + #linetype = sexo
    geom_point() +
    geom_smooth(method = "lm", formula = y ~ x, size = 1, alpha = 0.5, se = FALSE) +
    scale_color_manual(values = c("blue", "pink", "green", "orange", "red")) +  # Colores para las variables
    scale_linetype_manual(values = c("solid", "dashed")) +  # Tipo de línea para sexo (M y F)
    ylab("Valor Emoción") +
    theme_minimal() +  # Cambiar tema si lo deseas
    ggtitle("Gráfico de Dispersión con Líneas de Tendencia Separadas por Sexo y Variable")
  
  # Mostrar el gráfico corregido
  print(graficoDispersion)
 # Fit lineal model with random efect 
  modelo <- lmer(data = emocion, value ~ variable * Beck_web + (1|codigo))
  anovaOutcome <- Anova(modelo, type = 3, test.statistic = "F")
  modelo.ref.grid <- ref_grid(modelo)
  
  print("###### RESULTADO DE ANOVA ######")
  print(name)
  print(anovaOutcome)
  
  print("###### EMMEAN ESTRELLAS ######")
  pairwise.t.test(emocion$value, emocion$variable, p.adjust.method = "bonf", paired = TRUE)
  print(emmeans(modelo.ref.grid, pairwise ~ variable))
  
  return(list(modelo.ref.grid, plot(graficoOutcome)))
}

# ----FUNCION ANALISIS EMOCION SCATTER PLOT Y BARPLOT GENERALIZADA----


colores_lineas <- c("green", "yellow", "orange", "red")  # Colores para 1,2,3,4 respectivamente
etiquetas_lineas <- c("1", "2", "3", "4")

analyse_emotion_estrellas <- function(name, col_ref, variable_psicologica, mostrar_plots = TRUE) {
  # Verificación de datos requeridos
  if (!exists("cuestionarios", inherits = TRUE)) {
    stop("El objeto 'cuestionarios' no está disponible. Ejecuta la sección de carga de datos antes de llamar a la función.")
  }
  if (!(col_ref %in% colnames(cuestionarios))) {
    stop(paste0("La columna '", col_ref, "' no existe en 'cuestionarios'."))
  }
  if (!all(c("codigo", variable_psicologica, "sexo", "edad") %in% colnames(cuestionarios))) {
    stop("Faltan columnas requeridas en 'cuestionarios' (se esperan 'codigo', variable_psicologica, 'sexo', 'edad').")
  }
  
  col_emocion_desde <- which(colnames(cuestionarios) == col_ref)
  col_emocion_hasta <- col_emocion_desde + 3
  
  emocion_wide <- cuestionarios[, c(
    which(colnames(cuestionarios) == "codigo"),
    col_emocion_desde:col_emocion_hasta
  )]
  
  emocion_wide <- emocion_wide[complete.cases(emocion_wide), ]
  
  colnames(emocion_wide) <- c("codigo", "1estrella", "2estrellas", "3estrellas", "4estrellas")
  emocion <- melt(emocion_wide, id = c("codigo"))
  # Renombrar la columna de factor para coherencia con la función en inglés
  colnames(emocion)[colnames(emocion) == "variable"] <- "Rival"
  # Reetiquetar niveles para que en ejes/leyenda aparezca 1,2,3,4
  emocion$Rival <- factor(
    emocion$Rival,
    levels = c("1estrella", "2estrellas", "3estrellas", "4estrellas"),
    labels = c("1", "2", "3", "4")
  )
  emocion$value <- as.numeric(emocion$value)
  
  emocion <- merge(emocion, cuestionarios[, c("codigo", variable_psicologica, "sexo", "edad")], by = "codigo")
  emocion$sexo <- as.factor(emocion$sexo)
  emocion$edad <- as.numeric(as.character(emocion$edad))
  emocion[[variable_psicologica]] <- as.numeric(as.character(emocion[[variable_psicologica]]))
  emocion <- emocion[complete.cases(emocion[[variable_psicologica]], emocion$value), ]
  
  # Paleta manual adecuada para impresos/publicaciones (alta diferenciación y contraste)
  paleta_rival <- c("#1b9e77", "#d95f02", "#7570b3", "#e7298a")
  
  etiqueta_x_scatter <- if (identical(variable_psicologica, "PCA")) "Puntuación A–D" else variable_psicologica
  titulo_panel <- tools::toTitleCase(name)
  
  # Datos para gráfico de barras
  datosGrafico <- ddply(emocion, "Rival", summarize, media = mean(value, na.rm = TRUE), sd = std.error(value, na.rm = TRUE))
  
  graficoBarra <- ggplot(data = datosGrafico, aes(x = `Rival`, y = media)) +
    geom_bar(stat = "identity", position = "dodge", fill = "#6baed6") +
    geom_errorbar(aes(ymin = pmax(media - sd, 0), ymax = media + sd), width = 0.2, linewidth = 0.6) +
    xlab("Categoría del rival") +
    ylab("Nivel de emoción") +
    scale_y_continuous(limits = c(-1, 8)) +
    theme_minimal(base_size = 14) +
    theme(
      axis.text = element_text(size = 14),
      axis.title = element_text(size = 16)
    )
  
  if (mostrar_plots) {
    print(graficoBarra)
  }
  
  # Gráfico de dispersión
  graficoDispersion <- ggplot(data = emocion, aes(x = !!sym(variable_psicologica), y = value, color = `Rival`)) +
    geom_point(alpha = 0.12, size = 1.8) +
    geom_smooth(method = "lm", formula = y ~ x, linewidth = 0.8, alpha = 1.0, se = FALSE) +
    scale_color_manual(values = paleta_rival) +
    scale_y_continuous(limits = c(-1, 8)) +
    ylab("Nivel de emoción") +
    xlab(etiqueta_x_scatter) +
    labs(color = "Categoría del rival", title = titulo_panel) +
    theme_minimal(base_size = 15) +
    theme(
      plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
      axis.text = element_text(size = 14),
      axis.title = element_text(size = 15),
      legend.position = "none"
    )
  
  if (mostrar_plots) {
    print(graficoDispersion)
  }
  
  # Modelo mixto
  formula <- as.formula(paste("value ~ `Rival` *", variable_psicologica, "+ sexo + edad + (1 | codigo)"))
  modelo <- lmer(formula, data = emocion)
  anovaOutcome <- Anova(modelo, type = 3, test.statistic = "F")
  modelo.ref.grid <- ref_grid(modelo)
  
  # Figura combinada (barplot + scatter) lado a lado
  figuraCombinada <- cowplot::plot_grid(
    graficoBarra, graficoDispersion,
    ncol = 2, align = "h", rel_widths = c(1, 1)
  )
  if (mostrar_plots) {
    print(figuraCombinada)
  }
  
  print("###### RESULTADO DE ANOVA ######")
  print(name)
  print(anovaOutcome)
  
  print("###### EMMEAN RIVAL ######")
  pairwise.t.test(emocion$value, emocion$`Rival`, p.adjust.method = "bonf", paired = TRUE)
  print(emmeans(modelo.ref.grid, pairwise ~ `Rival`))
  
  print("##### EMTRENDS #####")
  pends = emtrends(modelo,~`Rival`,var=variable_psicologica)
  print(pends)
  print(contrast(pends,method="pairwise",adjust = "holm"))
  
  return(invisible(list(
    name = name,
    variable_psicologica = variable_psicologica,
    modelo.ref.grid = modelo.ref.grid,
    graficoDispersion = graficoDispersion,
    graficoBarra = graficoBarra,
    figuraCombinada = figuraCombinada
  )))
}

# ---- FIGURA MULTIPANEL PUBLICABLE (SCATTER PLOTS) ----
#
# Cada figura muestra, para una variable psicológica (Beck, LSAS, STAI-Estado,
# STAI-Rasgo o el puntaje de un PCA de ansiedad/depresión), cuatro paneles
# (uno por emoción: felicidad, alivio, vergüenza, nerviosismo).
# En cada panel, cada punto es un/a participante; el eje X es el puntaje de
# la variable psicológica y el eje Y la intensidad de la emoción reportada.
# El color indica la categoría del rival (1 a 4), la cual fue comunicada
# al participante mediante una calificación de 1 a 4 estrellas.

emociones_config <- list(
  list(name = "felicidad",   col_ref = "Felicidad_1estrella"),
  list(name = "alivio",      col_ref = "Alivio_1estrella"),
  list(name = "verguenza",   col_ref = "Vergüenza_1estrella"),
  list(name = "nerviosismo", col_ref = "Nerviosismo_1estrella")
)

# Nombres "bonitos" (con mayúscula/tilde) para usar en títulos de panel
emociones_labels <- c(
  felicidad   = "Felicidad",
  alivio      = "Alivio",
  verguenza   = "Vergüenza",
  nerviosismo = "Nerviosismo"
)

analizar_emociones_por_variable <- function(variable_psicologica, mostrar_plots = FALSE) {
  resultados <- lapply(emociones_config, function(cfg) {
    analyse_emotion_estrellas(
      name = cfg$name,
      col_ref = cfg$col_ref,
      variable_psicologica = variable_psicologica,
      mostrar_plots = mostrar_plots
    )
  })
  names(resultados) <- vapply(emociones_config, function(cfg) cfg$name, character(1))
  resultados
}

combinar_scatter_emociones_publicacion <- function(
    resultados,
    variable_psicologica,
    ncol = 2,
    guardar = TRUE,
    directorio = "./figuras/emociones_scatter",
    prefijo = "figura_dispersion_emociones"
) {
  if (length(resultados) == 0) {
    stop("No hay resultados para combinar.")
  }
  
  # Etiqueta del eje X según la variable psicológica en cuestión
  etiqueta_x <- switch(
    variable_psicologica,
    "BECK_SESION" = "Inventario de Depresión de Beck (BDI)",
    "LSAS_Total"  = "Escala de Ansiedad Social de Liebowitz (LSAS, puntaje total)",
    "STAI_ESTADO" = "Inventario de Ansiedad Estado-Rasgo (STAI-Estado)",
    "STAI_RASGO"  = "Inventario de Ansiedad Estado-Rasgo (STAI-Rasgo)",
    "PCA"         = "Puntuación A-D",
    variable_psicologica  # por defecto, usa el nombre tal cual
  )
  
  # Agregar título a cada panel con el nombre de la emoción correspondiente,
  # y homogeneizar etiqueta del eje X en cada gráfico individual
  graficos <- Map(function(res, nombre_emocion) {
    res$graficoDispersion +
      ggplot2::labs(
        title = emociones_labels[[nombre_emocion]],
        x = etiqueta_x,
        y = "Intensidad reportada"
      ) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(size = 16, face = "bold", hjust = 0.5),
        axis.text = ggplot2::element_text(size = 14),
        axis.title = ggplot2::element_text(size = 15)
      )
  }, resultados, names(resultados))
  
  # ---- Leyenda: qué color corresponde a cada categoría del rival ----
  # IMPORTANTE: estos mismos colores deben ser los que usa "graficoDispersion"
  # dentro de analyse_emotion_estrellas(). Si esa función arma su escala de
  # color de otra manera (paleta distinta, otros valores/niveles), esta
  # leyenda no va a coincidir con los puntos de los paneles.
  colores_rival <- c(
    "1" = "#1b9e77",
    "2" = "#d95f02",
    "3" = "#7570b3",
    "4" = "#e7298a"
  )
  
  grafico_leyenda <- ggplot(
    data = data.frame(
      Rival = factor(names(colores_rival), levels = names(colores_rival)),
      x = 1:4,
      y = 1
    ),
    aes(x = x, y = y, color = Rival)
  ) +
    geom_point(size = 5) +
    scale_color_manual(
      values = colores_rival,
      labels = c(
        "1" = "Rival 1 estrella",
        "2" = "Rival 2 estrellas",
        "3" = "Rival 3 estrellas",
        "4" = "Rival 4 estrellas"
      )
    ) +
    labs(color = "Categoría del rival") +
    guides(color = guide_legend(nrow = 1, override.aes = list(size = 5))) +
    theme_minimal(base_size = 15) +
    theme(
      legend.position = "bottom",
      legend.title = element_text(size = 15, face = "bold"),
      legend.text = element_text(size = 14)
    )
  
  # ---- Extracción robusta de la leyenda ----
  # cowplot::get_legend() falla (devuelve NULL o vacío) en versiones de
  # ggplot2 >= 3.5, porque el grob interno de la leyenda cambió de nombre.
  # Esta función prueba primero el método nuevo y si no existe usa el viejo.
  extraer_leyenda <- function(plot) {
    if ("get_plot_component" %in% getNamespaceExports("cowplot")) {
      legends <- cowplot::get_plot_component(plot, "guide-box", return_all = TRUE)
      idx_validos <- which(vapply(legends, function(x) !inherits(x, "zeroGrob"), logical(1)))
      if (length(idx_validos) > 0) {
        return(legends[[idx_validos[1]]])
      }
    }
    # Fallback (versiones antiguas de cowplot/ggplot2)
    cowplot::get_legend(plot)
  }
  
  leyenda <- extraer_leyenda(grafico_leyenda + theme(legend.box = "horizontal"))
  n_paneles <- length(graficos)
  etiquetas_paneles <- LETTERS[seq_len(n_paneles)]
  
  figura <- ggpubr::ggarrange(
    plotlist = graficos,
    ncol = ncol,
    nrow = ceiling(n_paneles / ncol),
    labels = etiquetas_paneles,
    font.label = list(size = 16, face = "bold"),
    common.legend = FALSE
  )
  
  figura_publicable <- cowplot::plot_grid(
    figura,
    leyenda,
    ncol = 1,
    rel_heights = c(1, 0.18)
  )
  
  if (guardar) {
    if (!dir.exists(directorio)) {
      dir.create(directorio, recursive = TRUE)
    }
    nombre_base <- file.path(directorio, paste0(prefijo, "_", variable_psicologica))
    ggsave(
      filename = paste0(nombre_base, ".png"),
      plot = figura_publicable,
      width = 10,
      height = 8.5,
      dpi = 300,
      bg = "white"
    )
    ggsave(
      filename = paste0(nombre_base, ".pdf"),
      plot = figura_publicable,
      width = 10,
      height = 8.5,
      device = cairo_pdf
    )
  }
  
  invisible(list(
    figura = figura_publicable,
    graficos = graficos,
    variable_psicologica = variable_psicologica
  ))
}

generar_figuras_dispersion_publicacion <- function(
    variables_psicologicas = c("BECK_SESION", "LSAS_Total", "STAI_ESTADO", "STAI_RASGO", "PCA"),
    mostrar_plots = FALSE,
    guardar = TRUE,
    directorio = "./figuras/emociones_scatter"
) {
  figuras <- lapply(variables_psicologicas, function(var_psi) {
    resultados <- analizar_emociones_por_variable(var_psi, mostrar_plots = mostrar_plots)
    combinar_scatter_emociones_publicacion(
      resultados = resultados,
      variable_psicologica = var_psi,
      guardar = guardar,
      directorio = directorio
    )
  })
  names(figuras) <- variables_psicologicas
  figuras
}

# ---- FUNCION ANALISIS EMOCION POR SUJETO----
analyse_emotion_stars_subject <- function(name, col_ref) {
  col_emocion_desde = which(colnames(cuestionarios)==col_ref);
  col_emocion_hasta = col_emocion_desde + 3;
  
  emocion_wide = cuestionarios[,c(
    which(colnames(cuestionarios)=="codigo"),
    col_emocion_desde:col_emocion_hasta)];
  
  #If there is a N/A in one cell, remove participant in this analysis
  emocion_wide <- emocion_wide[complete.cases(emocion_wide),];
  
  colnames(emocion_wide)<-c("codigo","una_estrella","dos_estrellas","tres_estrellas","cuatro_estrellas")
  emocion=melt(emocion_wide,id=c("codigo"))
  emocion$value = as.numeric(emocion$value)
  
  # Plot emotions
  datosGrafico = ddply(emocion,c("codigo","variable"),summarize,media=mean(value,na.rm=T),sd = std.error(value,na.rm=T))
  graficoOutcome = ggplot(data = datosGrafico, mapping = aes(x = variable, y = media, fill=variable))
  graficoOutcome=graficoOutcome + geom_bar(stat = "identity", position = "dodge") + 
    geom_errorbar(mapping = aes(x=variable,ymin=pmax(media-sd,0),ymax=media+sd),position = "dodge") +
    scale_x_discrete(labels=element_blank())+
    scale_fill_discrete(labels=c("1 estrella","2 estrellas","3 estrellas","4 estrellas")) + 
    ylab("Media Reporte Emocional") +   
    theme(axis.title.x=element_blank()) + 
    scale_y_continuous(limits = c(-1,8)) + 
    xlab("rival category")+
    ggtitle(name)+
    facet_wrap(~codigo)
  
  plot(graficoOutcome)
}

# Elijo la emocion que quiero analizar ----
# Análisis individual (descomenta la variable psicológica que quieras explorar)
# felicidad   <- analyse_emotion_estrellas("felicidad",   "Felicidad_1estrella", "BECK_SESION")
# alivio      <- analyse_emotion_estrellas("alivio",      "Alivio_1estrella", "BECK_SESION")
# verguenza   <- analyse_emotion_estrellas("verguenza",   "Vergüenza_1estrella", "BECK_SESION")
# nerviosismo <- analyse_emotion_estrellas("nerviosismo", "Nerviosismo_1estrella", "BECK_SESION")

# Figura multipanel publicable: 4 emociones x scatter plot por variable psicológica
figuras_dispersion_publicacion <- generar_figuras_dispersion_publicacion(
  variables_psicologicas = c("BECK_SESION", "LSAS_Total", "STAI_ESTADO", "STAI_RASGO", "PCA"),
  mostrar_plots = FALSE,
  guardar = TRUE,
  directorio = "./figuras/emociones_scatter"
)

# Ver una figura en pantalla (ejemplo: BECK)
print(figuras_dispersion_publicacion$BECK_SESION$figura)

# Solo una variable psicológica (ejemplo):
# resultados_beck <- analizar_emociones_por_variable("BECK_SESION", mostrar_plots = FALSE)
# figura_beck <- combinar_scatter_emociones_publicacion(resultados_beck, "BECK_SESION")
# print(figura_beck$figura)

# Elijo la emocion que quiero graficar, facetado por sujeto ----
# felicidad   <- analyse_emotion_stars_subject("felicidad",   "Felicidad_1estrella")
# alivio      <- analyse_emotion_stars_subject("alivio",      "Alivio_1estrella")
# verguenza   <- analyse_emotion_stars_subject("verguenza",   "Vergüenza_1estrella")
# nerviosismo <- analyse_emotion_stars_subject("nerviosismo", "Nerviosismo_1estrella")

