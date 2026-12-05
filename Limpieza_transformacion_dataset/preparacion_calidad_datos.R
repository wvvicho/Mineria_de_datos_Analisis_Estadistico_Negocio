library(readxl)
library(dplyr)
library(stringr)
library(lubridate)

datos_crudos <- read_excel("../dataset_sucio.xlsx", sheet = "Datos_sucios")

nrow(datos_crudos)
ncol(datos_crudos)
sum(duplicated(datos_crudos$id_transaccion))
colSums(is.na(datos_crudos))

datos_limpios <- datos_crudos %>%
  mutate(conteo_na = rowSums(is.na(.))) %>%
  arrange(id_transaccion, conteo_na) %>%
  distinct(id_transaccion, .keep_all = TRUE) %>%
  select(-conteo_na) %>%
  mutate(
    precio_unitario_clp = as.numeric(str_replace_all(as.character(precio_unitario_clp), "[\\$\\s\\.]", "")),
    fecha_compra = as.Date(parse_date_time(as.character(fecha_compra), orders = c("ymd", "dmy"))),
    region = str_trim(as.character(region)),
    region = case_when(
      is.na(region) | region == "NA" ~ "No informada",
      region %in% c("metropolitana", "Reg. Metropolitana") ~ "Metropolitana",
      region == "Valparaiso" ~ "Valparaíso",
      region == "Bio Bio" ~ "Biobío",
      TRUE ~ region
    ),
    canal_venta = str_trim(as.character(canal_venta)),
    canal_venta = case_when(
      canal_venta == "App" ~ "App móvil",
      canal_venta == "Tienda" ~ "Tienda física",
      canal_venta %in% c("web", "WEB") ~ "Web",
      TRUE ~ canal_venta
    ),
    estado_pedido = str_trim(as.character(estado_pedido)),
    estado_pedido = case_when(
      estado_pedido == "cancelado" ~ "Cancelado",
      estado_pedido == "EN TRANSITO" ~ "En tránsito",
      estado_pedido == "entregado" ~ "Entregado",
      TRUE ~ estado_pedido
    ),
    medio_pago = ifelse(is.na(medio_pago), "No informado", str_trim(as.character(medio_pago))),
    segmento_cliente = ifelse(is.na(segmento_cliente), "No informado", str_trim(as.character(segmento_cliente))),
    campana = ifelse(is.na(campana), "Sin campaña", str_trim(as.character(campana))),
    desc_implicito = round(1 - (venta_neta_clp / (cantidad * precio_unitario_clp)), 2),
    descuento_pct = ifelse(
      (is.na(descuento_pct) | descuento_pct < 0 | descuento_pct > 1) &
        cantidad > 0 & cantidad <= 20 & desc_implicito >= 0 & desc_implicito <= 1,
      desc_implicito,
      descuento_pct
    ),
    cant_implicita = round(venta_neta_clp / (precio_unitario_clp * (1 - descuento_pct))),
    cantidad = ifelse(
      (cantidad <= 0 | cantidad > 20) & cant_implicita >= 1 & cant_implicita <= 20,
      as.integer(cant_implicita),
      as.integer(cantidad)
    ),
    dias_entrega = ifelse(dias_entrega < 0 | dias_entrega > 30, NA, dias_entrega),
    satisfaccion_1a5 = ifelse(satisfaccion_1a5 < 1 | satisfaccion_1a5 > 5, NA, satisfaccion_1a5),
    mes_compra = floor_date(fecha_compra, "month"),
    across(c(categoria, region, canal_venta, medio_pago, estado_pedido, segmento_cliente, campana, es_cliente_nuevo), as.factor)
  ) %>%
  select(-desc_implicito, -cant_implicita)

nrow(datos_limpios)
colSums(is.na(datos_limpios))
summary(datos_limpios)

saveRDS(datos_limpios, "../datos_limpios_ventas.rds")
write.csv(datos_limpios, "../datos_limpios_ventas.csv", row.names = FALSE, fileEncoding = "UTF-8")
