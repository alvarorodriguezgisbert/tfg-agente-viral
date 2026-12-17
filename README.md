# TFG · Agente de IA para detectar vídeos virales de YouTube

Trabajo Fin de Grado de Álvaro Rodríguez Gisbert (Facultad de Ciencias Económicas y Empresariales, CEU), curso 2026-2027.

Este repositorio contiene el **recolector automático**: un programa en R que GitHub Actions ejecuta cada hora. Busca los vídeos nuevos del nicho «IA para trabajar» publicados en las últimas 3 horas, guarda su ficha y la de su canal, y mide sus visitas, likes y comentarios cada hora durante sus primeros 7 días.

| Archivo | Qué hace |
|---|---|
| `recolector.R` | El programa que recoge los datos |
| `.github/workflows/recolector.yml` | Las instrucciones para que GitHub lo ejecute cada hora (minuto 17, UTC) |
| `revisar_piloto.R` | Comprobaciones del piloto de 3 días |
| `datos/videos/` | Una fila por vídeo (se escribe una vez) |
| `datos/canales/` | Una fila por canal (se escribe una vez) |
| `datos/mediciones/` | Una fila por vídeo y hora |

Cada ejecución escribe archivos nuevos con la fecha y la hora UTC en el nombre y nunca modifica uno antiguo. La clave de la API de YouTube se guarda como secreto del repositorio (`YOUTUBE_API_KEY`) y no aparece en ningún archivo.
