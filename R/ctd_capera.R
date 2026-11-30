# Perfiles CTD de Capera: lectura, interpolación de días vacíos y gráfico de contorno
# El archivo datos/ctd_capera.csv lo genera el script "analisis ctd capera.R"
# (promedio diario por profundidad, con los lances ya revisados).

ctd <- read.csv("datos/ctd_capera.csv")     # separado por comas, punto decimal
ctd$dia <- as.Date(ctd$dia)

# Superficie (0 m): se asume igual al primer bin (0,5 m), convención habitual en
# secciones oceanográficas, para que el gráfico parta en 0 m
sup <- ctd[ctd$prof == min(ctd$prof), ]
sup$prof <- 0
ctd <- rbind(sup, ctd)

dias_ctd       <- sort(unique(ctd$dia))                       # días medidos
todos_dias_ctd <- seq(min(dias_ctd), max(dias_ctd), by = "day")
profs_ctd      <- sort(unique(ctd$prof))

# Huecos más largos que esto (en días) no se interpolan: quedan en blanco
max_hueco <- 7

# Días que están dentro de un hueco demasiado largo entre dos lances
x_med  <- as.numeric(dias_ctd)
x_todo <- as.numeric(todos_dias_ctd)
k      <- findInterval(x_todo, x_med)               # lance anterior a cada día
hueco  <- ifelse(k >= 1 & k < length(x_med), x_med[pmin(k + 1, length(x_med))] - x_med[pmax(k, 1)], 0)
en_hueco_largo <- hueco > max_hueco & !(x_todo %in% x_med)

# Interpolar en el tiempo los días sin lance (una profundidad a la vez)
# Resultado: filas = todos los días, columnas = profundidades
interpolar_ctd <- function(var) {
  z <- tapply(ctd[[var]],
              list(factor(as.numeric(ctd$dia)), factor(ctd$prof)), mean)
  zi <- apply(z, 2, function(columna) {
    if (sum(!is.na(columna)) < 2) return(rep(NA_real_, length(todos_dias_ctd)))
    approx(x_med, columna, xout = x_todo)$y
  })
  zi[en_hueco_largo, ] <- NA                        # huecos largos en blanco
  zi
}

# Colores y niveles de cada variable (los mismos del script de análisis)
config_ctd <- list(
  temp    = list(titulo = "Temperatura", unidad = "°C",   niveles = seq(11, 18, 0.25),
                 colores = c("darkblue", "blue", "cyan", "yellow", "orange", "red")),
  sal     = list(titulo = "Salinidad",   unidad = "PSU",  niveles = seq(26, 33, 0.25),
                 colores = c("blue", "greenyellow", "yellow", "orange", "red")),
  oxigeno = list(titulo = "Oxígeno",     unidad = "mg/L", niveles = seq(5, 10, 0.25),
                 colores = c("blue", "deepskyblue", "lightblue", "springgreen", "green"))
)

# Convierte un vector de colores de R en una escala de colores de plotly
escala_plotly <- function(colores, n = 50) {
  hex <- colorRampPalette(colores)(n)
  Map(function(p, h) list(p, h), seq(0, 1, length.out = n), hex)
}

# Marcas de la escala de color: incluyen siempre el mínimo y el máximo, con un paso
# "limpio" que divide el rango en partes iguales (entre 4 y 8 marcas)
marcas <- function(niveles) {
  r <- range(niveles)
  for (paso in c(0.25, 0.5, 1, 2, 2.5, 5, 10)) {
    n <- diff(r) / paso
    if (abs(n - round(n)) < 1e-8 && round(n) + 1 <= 8) return(seq(r[1], r[2], by = paso))
  }
  pretty(r)                                      # por si ningún paso calza
}

# Un panel de contorno (fecha × profundidad)
panel_ctd <- function(var) {
  cf <- config_ctd[[var]]
  z  <- t(interpolar_ctd(var))            # plotly: filas = profundidad, columnas = fecha
  plot_ly(x = todos_dias_ctd, y = profs_ctd, z = z, type = "contour",
          colorscale = escala_plotly(cf$colores),
          zmin = min(cf$niveles), zmax = max(cf$niveles),
          contours = list(start = min(cf$niveles), end = max(cf$niveles),
                          size = diff(cf$niveles)[1], showlines = FALSE),
          colorbar = list(title = list(text = cf$unidad), thickness = 12, outlinewidth = 0,
                          tickmode = "array", tickvals = marcas(cf$niveles),
                          ticktext = sub(".", ",", as.character(marcas(cf$niveles)),
                                         fixed = TRUE)),
          hovertemplate = paste0("%{x|%d-%m-%Y}<br>%{y} m<br>%{z:.2f} ",
                                 cf$unidad, "<extra></extra>")) |>
    # Triángulos ▲ dentro del gráfico, apoyados en el borde inferior: días con lance.
    # Blancos con contorno oscuro para que se vean sobre cualquier color.
    add_markers(x = dias_ctd, y = rep(max(profs_ctd) - 0.035 * max(profs_ctd), length(dias_ctd)),
                inherit = FALSE, showlegend = FALSE,
                cliponaxis = FALSE,          # que el primer y último triángulo no se corten
                text = paste("Lance:", format(dias_ctd, "%d-%m-%Y")),
                hovertemplate = "%{text}<extra></extra>",
                marker = list(symbol = "triangle-up", size = 9, color = "#ffffff",
                              line = list(color = "#0e3b52", width = 1.2))) |>
    layout(yaxis = c(ejes, list(title = list(text = paste0(cf$titulo, " (", cf$unidad,
                                                           ")<br>Profundidad (m)"),
                                             font = list(size = 12)),
                                # 0 m en el borde superior y el fondo en el inferior
                                range = c(max(profs_ctd), 0), autorange = FALSE,
                                fixedrange = TRUE)))
}

# Después de armar el subplot: ubica cada escala de color al lado de su panel
# (centrada y con su misma altura)
alinear_escalas <- function(p) {
  p <- plotly_build(p)
  for (i in seq_along(p$x$data)) {
    tr <- p$x$data[[i]]
    if (!identical(tr$type, "contour")) next
    ya  <- if (is.null(tr$yaxis)) "y" else tr$yaxis
    eje <- sub("^y", "yaxis", ya)                  # "y2" -> "yaxis2"
    dom <- p$x$layout[[eje]]$domain
    p$x$data[[i]]$colorbar$y       <- mean(dom)
    p$x$data[[i]]$colorbar$len     <- diff(dom)
    p$x$data[[i]]$colorbar$yanchor <- "middle"
    p$x$data[[i]]$colorbar$lenmode <- "fraction"
  }
  p
}
