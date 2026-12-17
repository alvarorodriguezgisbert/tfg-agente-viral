# revisar_piloto.R  -  Comprobaciones del piloto de 3 días
# Ejecútalo con la carpeta del repositorio como directorio de trabajo
# (la que contiene la carpeta "datos").
# Cambios respecto a la versión original: video_id se lee como texto,
# la media de Shorts ignora los NA y cada resultado se imprime con print()
# para que salga también al usar el botón Source.

leer <- function(sub, ...) {
  archivos <- list.files(file.path("datos", sub), pattern = "\\.csv$",
                         full.names = TRUE)
  do.call(rbind, lapply(archivos, read.csv, fileEncoding = "UTF-8", ...))
}
videos     <- leer("videos",     colClasses = c(video_id = "character"))
mediciones <- leer("mediciones", colClasses = c(video_id = "character"))
canales    <- leer("canales")
a_fecha    <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

cat("\n1. Vídeos nuevos por día de publicación (esperamos unos 90-100)\n")
print(table(substr(videos$publicado, 1, 10)))

cat("\n2. Ejecuciones y minutos entre ejecuciones consecutivas\n")
ejecuciones <- sort(unique(a_fecha(mediciones$medido)))
print(length(ejecuciones))
print(summary(as.numeric(diff(ejecuciones), units = "mins")))

cat("\n3. Mediciones por vídeo (unas 24 por día de vida)\n")
print(summary(as.vector(table(mediciones$video_id))))

cat("\n4. Horas desde la publicación hasta la primera medición\n")
primera <- tapply(mediciones$horas, mediciones$video_id, min)
print(summary(primera))

cat("\n5. Idioma y Shorts\n")
cat("En español (de los que lo declaran):",
    mean(startsWith(as.character(videos$idioma_audio), "es"), na.rm = TRUE), "\n")
cat("No declaran idioma del audio:", mean(is.na(videos$idioma_audio)), "\n")
cat("Shorts (3 min o menos):", mean(videos$duracion_seg <= 180, na.rm = TRUE), "\n")

cat("\n6. Duplicados (las dos cifras deben ser 0)\n")
print(sum(duplicated(videos$video_id)))
print(sum(duplicated(mediciones[, c("video_id", "medido")])))
