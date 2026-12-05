paquetes <- c("readxl", "dplyr", "stringr", "lubridate", "readr")
instalados <- paquetes %in% rownames(installed.packages())
if (any(!instalados)) {
  install.packages(paquetes[!instalados], repos = "https://cloud.r-project.org")
}

library(readxl)
library(dplyr)
library(stringr)
library(lubridate)
library(readr)

ruta_entrada <- if (file.exists("dataset_sucio.xlsx")) {
  "dataset_sucio.xlsx"
} else if (file.exists("../dataset_sucio.xlsx")) {
  "../dataset_sucio.xlsx"
} else {
  stop("No se encontró 'dataset_sucio.xlsx' en la raíz del proyecto.")
}

dir_raiz <- dirname(normalizePath(ruta_entrada))
ruta_salida_rds <- file.path(dir_raiz, "datos_limpios_ventas.rds")
ruta_salida_csv <- file.path(dir_raiz, "datos_limpios_ventas.csv")

df_bruto <- read_excel(ruta_entrada, sheet = "Datos_sucios")

cat("Filas originales:", nrow(df_bruto), "| Columnas:", ncol(df_bruto), "\n")
cat("IDs únicos iniciales:", n_distinct(df_bruto$id_transaccion), "\n")
cat("IDs duplicados detectados:", sum(duplicated(df_bruto$id_transaccion)), "\n")

df_unico <- df_bruto %>%
  mutate(
    id_transaccion = str_trim(as.character(id_transaccion)),
    conteo_na = rowSums(is.na(across(everything())))
  ) %>%
  arrange(id_transaccion, conteo_na) %>%
  distinct(id_transaccion, .keep_all = TRUE) %>%
  select(-conteo_na)

df_sintactico <- df_unico %>%
  mutate(
    precio_unitario_clp = as.numeric(
      str_replace_all(as.character(precio_unitario_clp), "[\\$\\.\\s]", "")
    ),
    cantidad = as.numeric(cantidad),
    descuento_pct = as.numeric(descuento_pct),
    venta_neta_clp = as.numeric(venta_neta_clp),
    dias_entrega = as.numeric(dias_entrega),
    unidades_stock_disponible = as.numeric(unidades_stock_disponible),
    satisfaccion_1a5 = as.numeric(satisfaccion_1a5),
    fecha_compra = as.Date(
      parse_date_time(str_trim(as.character(fecha_compra)), orders = c("ymd", "dmy"))
    )
  )

normalizar_region <- function(x) {
  x_clean <- str_to_lower(str_squish(as.character(x)))
  case_when(
    is.na(x_clean) | x_clean == "" ~ "No informada",
    str_detect(x_clean, "metropolitana|\\brm\\b") ~ "Metropolitana",
    str_detect(x_clean, "valparaiso|valparaíso") ~ "Valparaíso",
    str_detect(x_clean, "bio\\s*bio|biobío|bío\\s*bío") ~ "Biobío",
    str_detect(x_clean, "araucania|araucanía") ~ "La Araucanía",
    str_detect(x_clean, "maule") ~ "Maule",
    str_detect(x_clean, "higgins") ~ "O'Higgins",
    str_detect(x_clean, "coquimbo") ~ "Coquimbo",
    str_detect(x_clean, "antofagasta") ~ "Antofagasta",
    str_detect(x_clean, "los lagos") ~ "Los Lagos",
    str_detect(x_clean, "los rios|los ríos") ~ "Los Ríos",
    str_detect(x_clean, "tarapaca|tarapacá") ~ "Tarapacá",
    str_detect(x_clean, "atacama") ~ "Atacama",
    str_detect(x_clean, "ñuble|nuble") ~ "Ñuble",
    str_detect(x_clean, "aysen|aysén") ~ "Aysén",
    str_detect(x_clean, "magallanes") ~ "Magallanes",
    str_detect(x_clean, "arica") ~ "Arica y Parinacota",
    TRUE ~ str_to_title(x_clean)
  )
}

df_consistente <- df_sintactico %>%
  mutate(
    producto = str_squish(as.character(producto)),
    categoria = str_to_sentence(str_squish(as.character(categoria))),
    categoria = case_when(
      str_to_lower(categoria) %in% c("electrodomesticos", "electrodomésticos") ~ "Electrodomésticos",
      str_to_lower(categoria) %in% c("tecnologia", "tecnología") ~ "Tecnología",
      TRUE ~ categoria
    ),
    region = normalizar_region(region),
    canal_venta = case_when(
      str_to_lower(str_squish(as.character(canal_venta))) %in% c("web") ~ "Web",
      str_to_lower(str_squish(as.character(canal_venta))) %in% c("app", "app movil", "app móvil") ~ "App móvil",
      str_to_lower(str_squish(as.character(canal_venta))) %in% c("tienda", "tienda fisica", "tienda física") ~ "Tienda física",
      str_to_lower(str_squish(as.character(canal_venta))) %in% c("marketplace") ~ "Marketplace",
      TRUE ~ str_squish(as.character(canal_venta))
    ),
    estado_pedido = case_when(
      str_to_lower(str_squish(as.character(estado_pedido))) == "entregado" ~ "Entregado",
      str_to_lower(str_squish(as.character(estado_pedido))) == "cancelado" ~ "Cancelado",
      str_to_lower(str_squish(as.character(estado_pedido))) == "devuelto" ~ "Devuelto",
      str_to_lower(str_squish(as.character(estado_pedido))) %in% c("en transito", "en tránsito") ~ "En tránsito",
      str_to_lower(str_squish(as.character(estado_pedido))) %in% c("en preparacion", "en preparación") ~ "En preparación",
      TRUE ~ str_squish(as.character(estado_pedido))
    ),
    medio_pago = str_squish(as.character(medio_pago)),
    segmento_cliente = str_squish(as.character(segmento_cliente)),
    campana = str_squish(as.character(campana)),
    es_cliente_nuevo = case_when(
      str_to_lower(str_squish(as.character(es_cliente_nuevo))) %in% c("si", "sí") ~ "Sí",
      str_to_lower(str_squish(as.character(es_cliente_nuevo))) == "no" ~ "No",
      TRUE ~ str_squish(as.character(es_cliente_nuevo))
    )
  )

df_contable <- df_consistente %>%
  mutate(
    desc_invalido = is.na(descuento_pct) | descuento_pct < 0 | descuento_pct > 1,
    cant_invalida = is.na(cantidad) | cantidad <= 0 | cantidad == 99,
    descuento_pct = if_else(
      desc_invalido & !cant_invalida & precio_unitario_clp > 0,
      round(1 - (venta_neta_clp / (cantidad * precio_unitario_clp)), 4),
      descuento_pct
    ),
    cantidad = if_else(
      cant_invalida & precio_unitario_clp > 0 & !is.na(descuento_pct) & descuento_pct < 1,
      round(venta_neta_clp / (precio_unitario_clp * (1 - descuento_pct))),
      cantidad
    )
  ) %>%
  select(-desc_invalido, -cant_invalida)

df_completitud <- df_contable %>%
  mutate(
    dias_entrega = if_else(dias_entrega < 0 | dias_entrega > 30, NA_real_, dias_entrega),
    satisfaccion_1a5 = if_else(satisfaccion_1a5 < 1 | satisfaccion_1a5 > 5, NA_real_, satisfaccion_1a5),
    region = if_else(is.na(region) | region == "", "No informada", region),
    medio_pago = if_else(is.na(medio_pago) | medio_pago == "", "No informado", medio_pago),
    segmento_cliente = if_else(is.na(segmento_cliente) | segmento_cliente == "", "No informado", segmento_cliente),
    campana = if_else(is.na(campana) | campana == "", "Sin campaña", campana),
    canal_venta = if_else(is.na(canal_venta) | canal_venta == "", "No informado", canal_venta),
    estado_pedido = if_else(is.na(estado_pedido) | estado_pedido == "", "No informado", estado_pedido),
    es_cliente_nuevo = if_else(is.na(es_cliente_nuevo) | es_cliente_nuevo == "", "No informado", es_cliente_nuevo)
  )

meses_es <- c(
  "Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio",
  "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre"
)

df_limpio <- df_completitud %>%
  mutate(
    mes_compra = factor(month(fecha_compra), levels = 1:12, labels = meses_es, ordered = TRUE),
    categoria = factor(categoria),
    region = factor(region),
    canal_venta = factor(canal_venta),
    campana = factor(campana),
    medio_pago = factor(medio_pago),
    estado_pedido = factor(estado_pedido),
    segmento_cliente = factor(segmento_cliente),
    es_cliente_nuevo = factor(es_cliente_nuevo)
  )

stopifnot(
  nrow(df_limpio) == 2925,
  n_distinct(df_limpio$id_transaccion) == 2925,
  all(year(df_limpio$fecha_compra) == 2025)
)

venta_teorica <- round(df_limpio$cantidad * df_limpio$precio_unitario_clp * (1 - df_limpio$descuento_pct))
diferencia_clp <- sum(abs(df_limpio$venta_neta_clp - venta_teorica))
stopifnot(diferencia_clp == 0)

saveRDS(df_limpio, file = ruta_salida_rds)
write_csv(df_limpio, file = ruta_salida_csv)

cat("Registros únicos finales:", nrow(df_limpio), "\n")
cat("Duplicados remanentes:", sum(duplicated(df_limpio$id_transaccion)), "\n")
cat("Rango de fechas:", as.character(min(df_limpio$fecha_compra)), "a", as.character(max(df_limpio$fecha_compra)), "\n")
cat("Venta neta total auditada: $", format(sum(df_limpio$venta_neta_clp), big.mark = ".", decimal.mark = ","), "CLP\n")
cat("Diferencia contable total: $", diferencia_clp, "CLP\n")
cat("Registros válidos en dias_entrega:", sum(!is.na(df_limpio$dias_entrega)), "(NA:", sum(is.na(df_limpio$dias_entrega)), ")\n")
cat("Registros válidos en satisfaccion_1a5:", sum(!is.na(df_limpio$satisfaccion_1a5)), "(NA:", sum(is.na(df_limpio$satisfaccion_1a5)), ")\n")
