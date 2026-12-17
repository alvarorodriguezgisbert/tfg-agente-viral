# revisar_piloto.R  -  Comprobaciones del piloto de 3 días
# Ejecútalo con la carpeta del repositorio como directorio de trabajo
# (la que contiene la carpeta "datos").
#
# Basado en la versión de Pedro. Cambios:
#  - video_id se lee como texto y cada resultado se imprime (sale también con Source).
#  - 2: además de la mediana, cuenta los huecos de más de 90 minutos y dice dónde están.
#  - 3: mide mediciones por hora de seguimiento (debe salir cerca de 1), porque contar
#       mediciones por vídeo penaliza a los vídeos que se descubrieron al final.
#  - 5: añade la regla de idioma acordada con Pedro (audio y, si falta, texto) y los directos.
#  - 7 (nuevo): estimación de la cuota gastada por día a partir de los datos.

leer <- function(sub, ...) {
  archivos <- list.files(file.path("datos", sub), pattern = "\\.csv$",
                         full.names = TRUE)
  if (length(archivos) == 0) stop("No hay archivos en datos/", sub,
                                  ". ¿Está bien el directorio de trabajo?")
  do.call(rbind, lapply(archivos, read.csv, fileEncoding = "UTF-8", ...))
}
videos     <- leer("videos",     colClasses = c(video_id = "character"))
mediciones <- leer("mediciones", colClasses = c(video_id = "character"))
canales    <- leer("canales")
a_fecha    <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
vacio      <- function(x) is.na(x) | x == ""

cat("\n1. Vídeos nuevos por día de publicación (UTC). Esperamos unos 90-100 en los días completos;\n",
    "  el primer y el último día del piloto salen incompletos.\n")
print(table(substr(videos$publicado, 1, 10)))

cat("\n2. Ejecuciones (esperamos unas 72 en 3 días, cada unos 60 minutos)\n")
ejecuciones <- sort(unique(a_fecha(mediciones$medido)))
cat("Número de ejecuciones:", length(ejecuciones), "\n")
if (length(ejecuciones) > 1) {
  minutos <- as.numeric(diff(ejecuciones), units = "mins")
  print(summary(minutos))
  huecos <- which(minutos > 90)
  cat("Huecos de más de 90 minutos:", length(huecos), "\n")
  if (length(huecos) > 0) {
    print(data.frame(desde   = format(ejecuciones[huecos], tz = "UTC"),
                     hasta   = format(ejecuciones[huecos + 1], tz = "UTC"),
                     minutos = round(minutos[huecos])))
  }
} else {
  cat("Solo hay una ejecución: todavía no se pueden calcular intervalos.\n")
}

cat("\n3. Mediciones por hora de seguimiento (debe salir cerca de 1)\n")
n_med  <- tapply(mediciones$horas, mediciones$video_id, length)
tramo  <- tapply(mediciones$horas, mediciones$video_id, function(h) max(h) - min(h))
seguidos <- tramo >= 12   # solo vídeos seguidos al menos 12 horas
if (any(seguidos)) {
  por_hora <- (n_med[seguidos] - 1) / tramo[seguidos]
  cat("Vídeos seguidos 12 horas o más:", sum(seguidos), "\n")
  print(summary(as.vector(por_hora)))
} else {
  cat("Ningún vídeo lleva todavía 12 horas de seguimiento.\n")
}
cat("Mediciones por vídeo (orientativo; depende de cuándo se descubrió cada uno):\n")
print(summary(as.vector(n_med)))

cat("\n4. Horas desde la publicación hasta la primera medición (esperamos entre 0 y 3)\n")
primera <- tapply(mediciones$horas, mediciones$video_id, min)
print(summary(as.vector(primera)))

cat("\n5. Idioma, Shorts y directos\n")
idioma <- ifelse(vacio(videos$idioma_audio), videos$idioma_texto, videos$idioma_audio)
cat("En español según el audio (de los que lo declaran):",
    round(mean(startsWith(as.character(videos$idioma_audio), "es"), na.rm = TRUE), 3), "\n")
cat("No declaran idioma del audio:", round(mean(vacio(videos$idioma_audio)), 3), "\n")
cat("En español con la regla acordada (audio y, si falta, texto):",
    round(mean(startsWith(as.character(idioma), "es"), na.rm = TRUE), 3), "\n")
cat("Sin ningún idioma declarado (quedarían en NA):", round(mean(vacio(idioma)), 3), "\n")
cat("Shorts (3 min o menos):", round(mean(videos$duracion_seg <= 180, na.rm = TRUE), 3), "\n")
cat("Directos o estrenos programados (emision live/upcoming):",
    sum(videos$emision %in% c("live", "upcoming")), "\n")

cat("\n6. Duplicados (las dos cifras deben ser 0)\n")
print(sum(duplicated(videos$video_id)))
print(sum(duplicated(mediciones[, c("video_id", "medido")])))

cat("\n7. Cuota estimada a partir de los datos (compárala con las líneas «Cuota» del registro)\n")
# Por ejecución: 100 por la búsqueda (se supone una sola página) + 1 por cada bloque
# de 50 vídeos nuevos, de 50 canales nuevos y de 50 vídeos medidos
# Cada ejecución se identifica por su momento de medición. Las fichas guardan el
# momento en que empezó la ejecución (unos segundos antes), así que cada ficha se
# asigna a la primera medición posterior.
ej_tiempos <- ejecuciones
ejecucion_de <- function(x) findInterval(as.numeric(a_fecha(x)) - 0.5,
                                         as.numeric(ej_tiempos)) + 1
n_ej     <- length(ej_tiempos)
contar   <- function(x) tabulate(ejecucion_de(x), nbins = n_ej)
medidos  <- tabulate(match(a_fecha(mediciones$medido), ej_tiempos), nbins = n_ej)
nuevos_v <- contar(videos$descubierto)
nuevos_c <- contar(canales$descubierto)
por_ejecucion <- 100 + ceiling(nuevos_v / 50) + ceiling(nuevos_c / 50) +
                 ceiling(medidos / 50)
por_dia <- tapply(por_ejecucion, format(ej_tiempos, "%Y-%m-%d", tz = "UTC"), sum)
cat("Unidades estimadas por día (UTC; el primer y el último día salen incompletos):\n")
print(por_dia)
cat("Media por ejecución:", round(mean(por_ejecucion), 1),
    "unidades | Límite diario: 10.000\n")
