# =====================================================================
#  recolector.R  -  TFG Agente viral
#
#  Se ejecuta cada hora en GitHub Actions y hace cuatro cosas:
#    1. Busca los vídeos del nicho publicados en las últimas horas.
#    2. Guarda la ficha de los vídeos que todavía no tenía.
#    3. Guarda la ficha de los canales que todavía no tenía.
#    4. Mide visitas, likes y comentarios de todos los vídeos que
#       tienen menos de 7 días.
#
#  Regla de oro: cada ejecución escribe archivos NUEVOS con la fecha y
#  la hora en el nombre. Nunca se modifica un archivo antiguo.
# =====================================================================

library(httr2)

# ---- Configuración ---------------------------------------------------
nicho            <- "IA para trabajar"
horas_ventana    <- 3   # busca vídeos publicados en las últimas 3 horas
dias_seguimiento <- 7   # mide cada vídeo durante sus primeros 7 días
carpeta          <- "datos"
# ----------------------------------------------------------------------

clave <- Sys.getenv("YOUTUBE_API_KEY")
if (clave == "") stop("No encuentro la clave YOUTUBE_API_KEY.")

# Todas las fechas se guardan en UTC y en formato ISO: 2026-12-01T14:17:03Z
ahora     <- Sys.time()
iso       <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
desde_iso <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
marca     <- format(ahora, "%Y-%m-%d_%H%M%S", tz = "UTC")  # nombre de los archivos

for (sub in c("videos", "canales", "mediciones")) {
  dir.create(file.path(carpeta, sub), recursive = TRUE, showWarnings = FALSE)
}

# ---- Funciones auxiliares ---------------------------------------------

# Pregunta a la API y lleva la cuenta de la cuota gastada
cuota <- 0
yt <- function(recurso, ...) {
  cuota <<- cuota + if (recurso == "search") 100 else 1
  request("https://www.googleapis.com/youtube/v3") |>
    req_url_path_append(recurso) |>
    req_url_query(key = clave, ...) |>
    req_retry(max_tries = 3) |>      # reintenta si YouTube falla un momento
    req_perform() |>
    resp_body_json()
}

# Devuelven NA cuando YouTube no da el dato
dato  <- function(x) if (is.null(x)) NA else as.numeric(x)
texto <- function(x) if (is.null(x)) NA else as.character(x)

# Pasa la duración de YouTube ("PT12M35S") a segundos
a_segundos <- function(duracion) {
  if (is.null(duracion)) return(NA)
  parte <- function(letra) {
    m <- regmatches(duracion, regexpr(paste0("[0-9]+", letra), duracion))
    if (length(m) == 0) 0 else as.numeric(sub(letra, "", m))
  }
  parte("H") * 3600 + parte("M") * 60 + parte("S")
}

# La API admite como mucho 50 ids por llamada: se piden de 50 en 50
pedir_por_ids <- function(recurso, partes, ids) {
  items  <- list()
  bloques <- split(ids, ceiling(seq_along(ids) / 50))
  for (b in bloques) {
    r <- yt(recurso, part = partes, id = paste(b, collapse = ","))
    items <- c(items, r$items)
  }
  items
}

# Lee y junta todos los CSV de una subcarpeta (NULL si aún no hay ninguno)
leer_carpeta <- function(sub) {
  archivos <- list.files(file.path(carpeta, sub), pattern = "\\.csv$",
                         full.names = TRUE)
  if (length(archivos) == 0) return(NULL)
  do.call(rbind, lapply(archivos, read.csv, colClasses = "character",
                        fileEncoding = "UTF-8"))
}

# Guarda una tabla en un archivo nuevo con la marca de esta ejecución
guardar <- function(tabla, sub) {
  write.csv(tabla, file.path(carpeta, sub, paste0(marca, ".csv")),
            row.names = FALSE, fileEncoding = "UTF-8")
}

# =====================================================================
# PASO 1. Buscar los vídeos publicados en las últimas horas
# =====================================================================
# order = "date": los más recientes, NO los más vistos (evita el sesgo de
# supervivencia). La ventana de 3 horas cubre los retrasos de YouTube al
# indexar y las ejecuciones que GitHub retrase o se salte.
encontrados <- character(0)
token   <- NULL
paginas <- 0
repeat {
  r <- yt("search", part = "id", q = nicho, type = "video",
          order = "date", maxResults = 50,
          publishedAfter = iso(ahora - horas_ventana * 3600),
          relevanceLanguage = "es", pageToken = token)
  encontrados <- c(encontrados,
                   vapply(r$items, function(x) x$id$videoId, character(1)))
  paginas <- paginas + 1
  token   <- r$nextPageToken
  # Solo se pide otra página si esta venía llena (cada página cuesta 100)
  if (is.null(token) || length(r$items) < 50 || paginas == 3) break
}
encontrados <- unique(encontrados)

# =====================================================================
# PASO 2. Ficha de los vídeos nuevos (datos que no cambian)
# =====================================================================
fichas_previas <- leer_carpeta("videos")
conocidos <- if (is.null(fichas_previas)) character(0) else fichas_previas$video_id
ids_nuevos <- setdiff(encontrados, conocidos)

ficha_video <- function(v) data.frame(
  video_id        = v$id,
  descubierto     = iso(ahora),
  publicado       = v$snippet$publishedAt,
  canal_id        = v$snippet$channelId,
  canal           = v$snippet$channelTitle,
  titulo          = v$snippet$title,
  descripcion     = gsub("[\r\n]+", " ", texto(v$snippet$description)),
  etiquetas       = paste(unlist(v$snippet$tags), collapse = "|"),
  categoria       = texto(v$snippet$categoryId),
  idioma_audio    = texto(v$snippet$defaultAudioLanguage),
  idioma_texto    = texto(v$snippet$defaultLanguage),
  emision         = texto(v$snippet$liveBroadcastContent),  # none / live / upcoming
  duracion_seg    = a_segundos(v$contentDetails$duration),
  alta_definicion = identical(v$contentDetails$definition, "hd"),
  subtitulos      = identical(v$contentDetails$caption, "true"),
  # as.character(): si el vídeo no tiene temas, basename(NULL) daba error
  # y tumbaba la ejecución entera; así queda una cadena vacía
  temas           = paste(basename(as.character(unlist(v$topicDetails$topicCategories))),
                          collapse = "|"),
  para_ninos      = isTRUE(v$status$madeForKids)
)

fichas_nuevas <- NULL
if (length(ids_nuevos) > 0) {
  items <- pedir_por_ids("videos", "snippet,contentDetails,topicDetails,status",
                         ids_nuevos)
  if (length(items) > 0) {
    fichas_nuevas <- do.call(rbind, lapply(items, ficha_video))
    guardar(fichas_nuevas, "videos")
  }
}

# =====================================================================
# PASO 3. Ficha de los canales nuevos
# =====================================================================
canales_previos <- leer_carpeta("canales")
canales_conocidos <- if (is.null(canales_previos)) character(0) else canales_previos$canal_id
canales_nuevos <- setdiff(unique(fichas_nuevas$canal_id), canales_conocidos)

ficha_canal <- function(ca) data.frame(
  canal_id       = ca$id,
  descubierto    = iso(ahora),
  suscriptores   = dato(ca$statistics$subscriberCount),  # NA si los oculta
  videos_canal   = dato(ca$statistics$videoCount),
  vistas_canal   = dato(ca$statistics$viewCount),
  creacion_canal = texto(ca$snippet$publishedAt),
  pais_canal     = texto(ca$snippet$country),
  # Lista de subidas del canal: servirá para calcular su mediana de visitas
  lista_subidas  = texto(ca$contentDetails$relatedPlaylists$uploads)
)

n_canales <- 0
if (length(canales_nuevos) > 0) {
  items <- pedir_por_ids("channels", "snippet,statistics,contentDetails",
                         canales_nuevos)
  if (length(items) > 0) {
    tabla <- do.call(rbind, lapply(items, ficha_canal))
    guardar(tabla, "canales")
    n_canales <- nrow(tabla)
  }
}

# =====================================================================
# PASO 4. Medir todos los vídeos que tienen menos de 7 días
# =====================================================================
fichas <- leer_carpeta("videos")   # ya incluye los nuevos de esta hora
n_medidos <- 0
if (!is.null(fichas)) {
  edad_dias <- as.numeric(difftime(ahora, desde_iso(fichas$publicado),
                                   units = "days"))
  activos <- unique(fichas$video_id[edad_dias <= dias_seguimiento])

  if (length(activos) > 0) {
    items   <- pedir_por_ids("videos", "statistics", activos)
    momento <- Sys.time()
    publicado_de <- function(id) desde_iso(fichas$publicado[match(id, fichas$video_id)])

    medicion <- function(v) data.frame(
      video_id    = v$id,
      medido      = iso(momento),
      horas       = round(as.numeric(difftime(momento, publicado_de(v$id),
                                              units = "hours")), 2),
      vistas      = dato(v$statistics$viewCount),
      likes       = dato(v$statistics$likeCount),       # NA si los oculta
      comentarios = dato(v$statistics$commentCount)     # NA si están cerrados
    )

    if (length(items) > 0) {
      tabla <- do.call(rbind, lapply(items, medicion))
      guardar(tabla, "mediciones")
      n_medidos <- nrow(tabla)
    }
    perdidos <- length(activos) - n_medidos
    if (perdidos > 0) message("Aviso: ", perdidos,
                              " vídeos ya no están disponibles (borrados o privados).")
  }
}

# ---- Resumen de la ejecución (aparece en el registro de GitHub) ------
cat(sprintf(
  "[%s] Encontrados: %d | Vídeos nuevos: %d | Canales nuevos: %d | Medidos: %d | Cuota: %d unidades\n",
  iso(ahora), length(encontrados), NROW(fichas_nuevas), n_canales, n_medidos, cuota))
