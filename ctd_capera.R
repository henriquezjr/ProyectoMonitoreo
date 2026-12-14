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

# --- Viento diario (archivo generado por "analisis viento.R") -------------------
# Se dibuja como agujas en el panel de Salinidad, solo en los días del periodo CTD.
# Si el archivo no existe, el CTD se dibuja igual, sin agujas.
archivo_viento <- "datos/viento_diario.csv"
viento_ref_kmh <- 30          # empuje equivalente a 30 km/h o más: aguja de tamaño máximo
y_viento       <- 0.8 * max(profs_ctd)   # profundidad (m) de la fila de agujas (80 % del fondo)
umbral_constancia <- 0.3      # constancia menor: viento variable (círculo en vez de aguja)
viento_dia <- NULL
if (file.exists(archivo_viento)) {
  v <- read.csv(archivo_viento)
  v$dia <- as.Date(v$dia)
  v <- v[v$dia >= min(dias_ctd) & v$dia <= max(dias_ctd) & !is.na(v$tau), ]
  if (nrow(v) > 0) {
    # Archivos antiguos sin constancia: todos los días como aguja
    if (!"constancia" %in% names(v)) { v$constancia <- 1; v$tau_total <- v$tau }
    v$variable <- !is.na(v$constancia) & v$constancia < umbral_constancia
    viento_dia <- v
  }
}
hay_viento <- !is.null(viento_dia)

# Tamaño de la aguja (px): escala fija de 8 a 24 px según la raíz del esfuerzo, que
# equivale a una velocidad. Desde viento_ref_kmh queda en el máximo.
tamano_aguja <- function(tau) {
  u_ref <- viento_ref_kmh / 3.6                       # km/h -> m/s
  8 + 16 * pmin(sqrt(tau) / u_ref, 1)
}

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

# Eje X con medio día de margen antes del primer muestreo y después del último,
# para que los triángulos de los bordes no queden sobre el eje. En esos márgenes el
# color repite el primer y el último día (como la franja de 0 a 0,5 m).
# Se usan textos "AAAA-MM-DD HH:MM" para evitar problemas de zona horaria.
medianoche <- as.POSIXct(paste(todos_dias_ctd, "00:00"), tz = "UTC")
x_ctd <- format(c(medianoche[1] - 43200, medianoche, medianoche[length(medianoche)] + 43200),
                "%Y-%m-%d %H:%M", tz = "UTC")
rango_x_ctd <- x_ctd[c(1, length(x_ctd))]

# Paletas cmocean (v3.0.3): thermal, haline y oxy, 17 colores equiespaciados de cada una.
# Van escritas aquí para no depender del paquete cmocean.
# En oxígeno, oxy se amarra a umbrales (ver escala_oxy): rojo bajo 2,8 mg/L
# (hipoxia), gris entre ambos y amarillo sobre 9,3 mg/L (saturación).
cmo_thermal <- c("#042333", "#082e54", "#19337c", "#39339e", "#563b9c", "#6d4694",
                 "#83508f", "#995889", "#b15f82", "#c96775", "#df7064", "#f07f50",
                 "#f99341", "#fcac3c", "#f9c641", "#f2e14d", "#e8fa5b")
cmo_haline  <- c("#2a186c", "#2e1d93", "#2034a2", "#0f4a98", "#0f5b90", "#1c6a8c",
                 "#297789", "#338588", "#3c9387", "#44a284", "#50b07e", "#61bf74",
                 "#7acb67", "#9ed65c", "#c4dd65", "#e3e67e", "#fdef9a")
cmo_oxy     <- c("#400505", "#5b070c", "#76050f", "#8d1508", "#5c5b5b", "#6b6a6a",
                 "#7a7a79", "#8a8a89", "#9b9a9a", "#acacab", "#bebebd", "#d1d1d0",
                 "#e6e5e4", "#f1fa5d", "#e9e032", "#e3c623", "#ddaf19")

# Colores y niveles de cada variable. Rangos elegidos para que la escala de color
# tenga marcas parejas (10-18, 26-34 y 2-10 se dividen en pasos de 2).
# Oxígeno parte en 2 mg/L para que se vea el umbral de hipoxia, con niveles cada
# 0,1 mg/L para que 2,8 y 9,3 sean bordes exactos entre colores.
# Estilo de las isolíneas: blancas sobre thermal y haline; oscuras sobre los grises de oxy
isolineas_blancas <- list(linea = "rgba(255,255,255,0.85)", texto = "#ffffff", tamano = 11)
isolineas_oscuras <- list(linea = "rgba(20,20,20,0.7)",     texto = "#1a1a1a", tamano = 11)

config_ctd <- list(
  temp    = list(titulo = "Temperatura", unidad = "°C",   niveles = seq(10, 18, 0.25),
                 colores = cmo_thermal, isolineas = isolineas_blancas),
  sal     = list(titulo = "Salinidad",   unidad = "PSU",  niveles = seq(26, 34, 0.25),
                 colores = cmo_haline, isolineas = isolineas_blancas),
  oxigeno = list(titulo = "Oxígeno",     unidad = "mg/L", niveles = seq(2, 10, 0.1),
                 colores = cmo_oxy, umbrales = c(hipoxia = 2.8, saturacion = 9.3),
                 isolineas = isolineas_oscuras)
)

# Convierte un vector de colores de R en una escala de colores de plotly
escala_plotly <- function(colores, n = 50) {
  hex <- colorRampPalette(colores)(n)
  Map(function(p, h) list(p, h), seq(0, 1, length.out = n), hex)
}

# Escala oxy amarrada a umbrales: los 4 rojos de cmo_oxy van del mínimo a la
# hipoxia, los 9 grises entre los umbrales y los 4 amarillos de la saturación al máximo
escala_oxy <- function(niveles, umbrales) {
  r <- range(niveles)
  p <- (umbrales - r[1]) / diff(r)                 # posición de cada umbral (0 a 1)
  tramo <- function(colores, desde, hasta, n) {
    Map(function(x, h) list(x, h), seq(desde, hasta, length.out = n), colorRampPalette(colores)(n))
  }
  c(tramo(cmo_oxy[1:4],  0,    p[1], 10),
    tramo(cmo_oxy[5:13], p[1], p[2], 40),
    tramo(cmo_oxy[14:17], p[2], 1,   10))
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
  z  <- cbind(z[, 1], z, z[, ncol(z)])    # medio día extra a cada lado
  p <- plot_ly(x = x_ctd, y = profs_ctd, z = z, type = "contour",
          name = paste0(cf$titulo, " (", cf$unidad, ")"),   # se usa como etiqueta del panel
          colorscale = if (is.null(cf$umbrales)) escala_plotly(cf$colores)
                       else escala_oxy(cf$niveles, cf$umbrales),
          zmin = min(cf$niveles), zmax = max(cf$niveles),
          contours = list(start = min(cf$niveles), end = max(cf$niveles),
                          size = diff(cf$niveles)[1], showlines = FALSE),
          colorbar = list(title = list(text = cf$unidad), thickness = 12, outlinewidth = 0,
                          tickmode = "array", tickvals = marcas(cf$niveles),
                          ticktext = sub(".", ",", as.character(marcas(cf$niveles)),
                                         fixed = TRUE)),
          hovertemplate = paste0("%{x|%d-%m-%Y}<br>%{y} m<br>%{z:.2f} ",
                                 cf$unidad, "<extra></extra>")) |>
    # Isolíneas con números cada 1 unidad (1 °C, 1 PSU, 1 mg/L), encima de los colores
    add_trace(x = x_ctd, y = profs_ctd, z = z, type = "contour", inherit = FALSE,
              name = "Isolíneas", showscale = FALSE, hoverinfo = "skip", showlegend = FALSE,
              contours = list(coloring = "none", showlabels = TRUE,
                              start = min(cf$niveles), end = max(cf$niveles), size = 1,
                              labelfont = list(size = cf$isolineas$tamano, color = cf$isolineas$texto)),
              line = list(color = cf$isolineas$linea, width = 1)) |>
    # Triángulos ▲ de los días con lance, con la base sobre el borde inferior (la
    # posición exacta se ajusta en JavaScript según el alto en píxeles del gráfico).
    # Azules en Salinidad (fondo claro) y blancos en Temperatura y Oxígeno.
    add_markers(x = dias_ctd, y = rep(max(profs_ctd), length(dias_ctd)),
                inherit = FALSE, showlegend = FALSE, name = "lances",
                cliponaxis = FALSE,          # que el primer y último triángulo no se corten
                text = paste("Muestreo:", format(dias_ctd, "%d-%m-%Y")),
                hovertemplate = "%{text}<extra></extra>",
                marker = list(symbol = "triangle-up", size = 9,
                              color = if (var == "sal") "#0e3b52" else "#ffffff",
                              line = list(width = 0)))
  # Viento en el panel de Salinidad, un símbolo por día:
  #  - aguja: apunta hacia donde empujó el viento en neto; su tamaño crece con el empuje
  #  - círculo: viento variable (la dirección cambió tanto que el empuje se anuló); su
  #    tamaño crece con el esfuerzo total del día, así un día ventoso se ve grande
  if (var == "sal" && hay_viento) {
    fecha_txt <- format(viento_dia$dia, "%d-%m-%Y")
    kmh_txt   <- paste0(round(viento_dia$vel_media_kmh), " km/h")
    ag <- viento_dia[!viento_dia$variable, ]
    ci <- viento_dia[viento_dia$variable, ]
    if (nrow(ag) > 0) {
      p <- add_markers(p, x = ag$dia, y = rep(y_viento, nrow(ag)),
                       inherit = FALSE, showlegend = FALSE, name = "viento",
                       cliponaxis = FALSE,
                       text = paste0(fecha_txt[!viento_dia$variable], " · ", kmh_txt[!viento_dia$variable]),
                       hovertemplate = "%{text}<extra></extra>",
                       # En plotly la aguja ("arrow") se dibuja con la punta en el punto;
                       # JavaScript la corre para que quede centrada en el día
                       marker = list(symbol = "arrow", angle = ag$dir_hacia,
                                     size = tamano_aguja(ag$tau),
                                     color = "#ffffff",
                                     line = list(color = "#0e3b52", width = 1.4)))
    }
    if (nrow(ci) > 0) {
      p <- add_markers(p, x = ci$dia, y = rep(y_viento, nrow(ci)),
                       inherit = FALSE, showlegend = FALSE, name = "viento_variable",
                       cliponaxis = FALSE,
                       text = paste0(fecha_txt[viento_dia$variable], " · ",
                                     kmh_txt[viento_dia$variable], " · variable"),
                       hovertemplate = "%{text}<extra></extra>",
                       marker = list(symbol = "circle", size = tamano_aguja(ci$tau_total) * 0.7,
                                     color = "#ffffff",
                                     line = list(color = "#0e3b52", width = 1.4)))
    }
  }
  p |>
    layout(yaxis = c(ejes, list(title = list(text = "Profundidad (m)",
                                             font = list(size = 12)),
                                # 0 m en el borde superior y el fondo en el inferior
                                range = c(max(profs_ctd), 0), autorange = FALSE,
                                fixedrange = TRUE)))
}

# Después de armar el subplot: ubica cada escala de color al lado de su panel
# (centrada y con su misma altura) y escribe el nombre de la variable sobre el
# borde superior izquierdo del panel
alinear_escalas <- function(p) {
  p <- plotly_build(p)
  etiquetas <- list()
  for (i in seq_along(p$x$data)) {
    tr <- p$x$data[[i]]
    # Solo los contornos de colores (las isolíneas no tienen escala de color)
    if (!identical(tr$type, "contour") || isFALSE(tr$showscale)) next
    ya  <- if (is.null(tr$yaxis)) "y" else tr$yaxis
    eje <- sub("^y", "yaxis", ya)                  # "y2" -> "yaxis2"
    dom <- p$x$layout[[eje]]$domain
    p$x$data[[i]]$colorbar$y       <- mean(dom)
    p$x$data[[i]]$colorbar$len     <- diff(dom)
    p$x$data[[i]]$colorbar$yanchor <- "middle"
    p$x$data[[i]]$colorbar$lenmode <- "fraction"
    dom_x <- p$x$layout[[sub("^y", "xaxis", ya)]]$domain
    # Nombre de la variable afuera, sobre el borde superior izquierdo del panel
    etiquetas[[length(etiquetas) + 1]] <- list(
      text = paste0("<b>", tr$name, "</b>"), x = dom_x[1], y = dom[2] + 0.005,
      xref = "paper", yref = "paper", xanchor = "left", yanchor = "bottom",
      showarrow = FALSE, font = list(size = 12, color = "#0e3b52"))
  }
  p$x$layout$annotations <- c(p$x$layout$annotations, etiquetas)
  p
}