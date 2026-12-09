library(tidyverse) 
library(broom) 
library(car)
library(lmtest)
library(sandwich) 
library(pROC)

librerias <- c("tidyverse", "broom", "car", "lmtest", "sandwich", "pROC")

#install.packages(librerias, repos = "https://cloud.r-project.org")

df <- read_csv("datos_limpios_ventas.csv") |>
  mutate(campana = relevel(factor(campana), ref = "Sin campaña"),
         across(c(categoria, canal_venta, segmento_cliente), factor),
         problema = as.integer(estado_pedido %in% c("Cancelado", "Devuelto")))

ventas_efectivas <- filter(df, problema == 0) 

modelo_inicial <- lm(log(venta_neta_clp) ~ categoria + canal_venta + segmento_cliente + descuento_pct ,
                     data = ventas_efectivas) #modelo sin tener en cuenta si hubo o no campaña en esa venta

modelo_campaña <- update(modelo_inicial, . ~ . + campana) #se actualiza el modelo inicial ahora teniendo en cuenta la presencia de alguna campaña

anova(modelo_inicial, modelo_campaña)                                 
tidy(modelo_campaña, conf.int = TRUE) |>
  mutate(efecto_pct = (exp(estimate) - 1) * 100)   
glance(modelo_campaña)                                     
coeftest(modelo_campaña, vcov = vcovHC(modelo_campaña, type = "HC3")) 

vif(modelo_campaña)                                        
bptest(modelo_campaña)                                     
par(mfrow = c(2, 2)) 
plot(modelo_campaña)                 
which(cooks.distance(modelo_campaña) > 4 / nrow(ventas_efectivas)) |> length()   
crPlots(modelo_campaña, terms = ~ descuento_pct)


pedidos_resueltos <- filter(df, estado_pedido %in% c("Entregado", "Cancelado", "Devuelto"))

g1 <- glm(problema ~ campana + categoria + canal_venta + segmento_cliente + descuento_pct,
          data = pedidos_resueltos, family = binomial)
g0 <- update(g1, . ~ . - campana)

anova(g0, g1, test = "Chisq")                  
tidy(g1, conf.int = TRUE, exponentiate = TRUE) 
vif(g1)
auc(roc(pedidos_resueltos$problema, fitted(g1)))       
1 - logLik(g1) / logLik(update(g1, . ~ 1))


#Exportar resultados de modelos para PowerBI

coef_lm <- tidy(modelo_campaña, conf.int = TRUE) |>
  mutate(
    efecto_pct = (exp(estimate) - 1) * 100,
    ic_inf_pct = (exp(conf.low) - 1) * 100,
    ic_sup_pct = (exp(conf.high) - 1) * 100
  )

write_csv(coef_lm, "modelo_lineal_campana.csv")

coef_glm <- tidy(g1, conf.int = TRUE, exponentiate = TRUE)
write_csv(coef_glm, "modelo_logistico_problema.csv")

metricas_resumen <- tibble(
  modelo = c("LM_Campana", "GLM_Problema"),
  r2_o_pseudo_r2 = c(
    glance(modelo_campaña)$r.squared,
    as.numeric(1 - logLik(g1) / logLik(update(g1, . ~ 1)))
  ),
  auc_roc = c(NA_real_, as.numeric(auc(roc(pedidos_resueltos$problema, fitted(g1))))),
  n_observaciones = c(nrow(ventas_efectivas), nrow(pedidos_resueltos)),
  n_influyentes_cook = c(
    sum(cooks.distance(modelo_campaña) > 4 / nrow(ventas_efectivas)),
    NA_integer_
  ),
  fecha_analisis = Sys.Date()
)

write_csv(metricas_resumen, "metricas_modelos.csv")