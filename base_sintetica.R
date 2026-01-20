################################################################################
# En este script creamos una bbdd sintética sobre opinión pública
################################################################################

rm(list=ls())

aqui <- "D:/CURSOS/CompuSocScience/ChatGPTparaCienciasSociales/IA_investigacion_cs_soc/"

# =========================================================
# Generar mini-encuesta sintética (Tabla A + Tabla B) en R
# - N = 1000 personas, H = 200 hogares
# - Missingness cercano a lo pedido + algo MNAR
# - Inconsistencias pequeñas para ejercicios de calidad
# =========================================================

set.seed(42)

N <- 1000
H <- 200

# Helpers --------------------------------------------------
clip <- function(x, lo, hi) pmin(pmax(x, lo), hi)

mask_missing <- function(n, frac) runif(n) < frac

apply_missing <- function(x, frac) {
  m <- runif(length(x)) < frac
  x[m] <- NA
  x
}

# ----------------------------------------------------------
# Tabla B: hogar
# ----------------------------------------------------------
id_hogar <- sprintf("H%04d", 1:H)
hogar <- data.frame(
  id_hogar = id_hogar,
  stringsAsFactors = FALSE
)

# zona: 1 urbano, 2 rural
hogar$zona <- sample(c(1,2), size = H, replace = TRUE, prob = c(0.80, 0.20))

# tamano_hogar 1..5 (depende de zona)
tam_probs_urban <- c(0.18,0.30,0.26,0.18,0.08)
tam_probs_rural <- c(0.10,0.22,0.28,0.24,0.16)

hogar$tamano_hogar <- sapply(hogar$zona, function(z) {
  if (z == 1) sample(1:5, 1, prob = tam_probs_urban) else sample(1:5, 1, prob = tam_probs_rural)
})

hogar$jefe_hogar_sexo <- sample(c(1,2), size = H, replace = TRUE, prob = c(0.48,0.52))

hogar$jefe_hogar_educ <- sapply(hogar$zona, function(z) {
  if (z == 2) sample(1:3, 1, prob = c(0.40,0.42,0.18)) else sample(1:3, 1, prob = c(0.28,0.46,0.26))
})

# ingreso_hogar (continuo positivo) con lognormal + multiplicadores
base <- rlnorm(H, meanlog = 13.2, sdlog = 0.55)
educ_mult <- c(`1`=0.8, `2`=1.0, `3`=1.35)[as.character(hogar$jefe_hogar_educ)]
zona_mult <- ifelse(hogar$zona == 1, 1.05, 0.95)
size_mult <- 1 + (hogar$tamano_hogar - 1) * 0.08

hogar$ingreso_hogar <- clip(base * educ_mult * zona_mult * size_mult, 80000, 12000000)

# tenencia_vivienda 1..3
hogar$tenencia_vivienda <- sapply(hogar$zona, function(z) {
  if (z == 2) sample(1:3, 1, prob = c(0.58,0.34,0.08)) else sample(1:3, 1, prob = c(0.45,0.47,0.08))
})

# Missingness (Tabla B)
hogar$tamano_hogar       <- apply_missing(hogar$tamano_hogar, 0.03)
hogar$jefe_hogar_sexo    <- apply_missing(hogar$jefe_hogar_sexo, 0.02)
hogar$jefe_hogar_educ    <- apply_missing(hogar$jefe_hogar_educ, 0.07)
hogar$ingreso_hogar      <- apply_missing(hogar$ingreso_hogar, 0.08)
hogar$tenencia_vivienda  <- apply_missing(hogar$tenencia_vivienda, 0.10)
hogar$zona               <- apply_missing(hogar$zona, 0.05)

# ----------------------------------------------------------
# Tabla A: encuesta_persona
# ----------------------------------------------------------
persona <- data.frame(
  id_persona = sprintf("P%05d", 1:N),
  stringsAsFactors = FALSE
)

# Asignar personas a hogares: usar tamano_hogar (si NA, fallback)
fallback_sizes <- sample(1:5, H, replace = TRUE, prob = tam_probs_urban)
hh_sizes <- hogar$tamano_hogar
hh_sizes[is.na(hh_sizes)] <- fallback_sizes[is.na(hh_sizes)]
hh_sizes <- as.integer(hh_sizes)

# Ajustar para que sumen N
sizes <- hh_sizes
while (sum(sizes) != N) {
  diff <- N - sum(sizes)
  idx <- sample(1:H, 1)
  if (diff > 0 && sizes[idx] < 8) sizes[idx] <- sizes[idx] + 1
  if (diff < 0 && sizes[idx] > 1) sizes[idx] <- sizes[idx] - 1
}

assign_ids <- rep(id_hogar, times = sizes)
assign_ids <- sample(assign_ids, length(assign_ids), replace = FALSE)
persona$id_hogar <- assign_ids

# ola y region como character (tal como pediste)
persona$ola <- as.character(sample(c(1,2), N, replace = TRUE))
persona$region <- as.character(sample(c(1,2,3), N, replace = TRUE, prob = c(0.38,0.34,0.28)))

# peso_muestral discreto [0.4,4] con 1 decimal
persona$peso_muestral <- sprintf("%.1f", runif(N, 0.4, 4.0))

# estrato (50) y conglomerado (400) como character
persona$estrato <- sprintf("E%02d", sample(1:50, N, replace = TRUE))
persona$conglomerado <- sprintf("C%03d", sample(1:400, N, replace = TRUE))

# sexo 0/1
persona$sexo <- sample(c(0,1), N, replace = TRUE, prob = c(0.48,0.52))

# zona por persona (desde hogar) para correlaciones
zona_map <- hogar$zona
names(zona_map) <- hogar$id_hogar
zona_persona <- zona_map[persona$id_hogar]
zona_persona[is.na(zona_persona)] <- 1

# edad 18-99, rural algo mayor
age_base <- rnorm(N, mean = 42, sd = 16) + ifelse(zona_persona == 2, 3.5, 0)
persona$edad <- as.integer(clip(round(age_base), 18, 99))

# clase_AIM 1..7 (character), basado en latent SES
ses_latent <- rnorm(N) + (persona$sexo * 0.05) + (persona$edad - 40)/120
q <- quantile(ses_latent, probs = c(0, .08, .18, .32, .50, .68, .84, 1.0), na.rm = TRUE)
aim <- cut(ses_latent, breaks = q, include.lowest = TRUE, labels = FALSE)
persona$clase_AIM <- as.character(aim)

# nivel_educ 1..3 (ordinal), depende de AIM y edad
aim_num <- aim
p_high <- 0.12 + (7-aim_num)/20 + clip((persona$edad-25)/200, 0, 0.12)
p_mid  <- 0.52 - (7-aim_num)/30
u <- runif(N)
nivel <- ifelse(u < p_high, 3, ifelse(u < p_high + p_mid, 2, 1))
persona$nivel_educ <- nivel

# situacion_laboral 1..3 (trabaja/cesante/inactivo) depende edad
age <- persona$edad
work_p <- clip(0.72 - pmax(age-55,0)/90, 0.20, 0.80)
inactive_p <- clip(pmax(age-60,0)/70, 0.00, 0.55) + 0.08
unemp_p <- clip(1 - work_p - inactive_p, 0.05, 0.60)
tot <- work_p + unemp_p + inactive_p
work_p <- work_p/tot; unemp_p <- unemp_p/tot; inactive_p <- inactive_p/tot

r <- runif(N)
situ <- ifelse(r < work_p, 1, ifelse(r < work_p + unemp_p, 2, 3))
persona$situacion_laboral <- situ

# ingreso_personal discreto 0..8,000,000 depende de labor + AIM + educ
base_inc <- rlnorm(N, meanlog = 12.6, sdlog = 0.7)
aim_mult <- (8-aim_num)/7 * 0.8 + 0.6
educ_mult <- c(`1`=0.75, `2`=1.0, `3`=1.35)[as.character(nivel)]
labor_mult <- ifelse(situ==1, 1.0, ifelse(situ==2, 0.45, 0.30))
inc <- clip(base_inc * aim_mult * educ_mult * labor_mult, 0, 8000000)
persona$ingreso_personal <- as.integer(round(inc/1000)*1000)

# migrante 0/1 depende de region
reg <- as.integer(persona$region)
mig_p <- ifelse(reg==3, 0.12, ifelse(reg==2, 0.08, 0.06))
persona$migrante <- as.integer(runif(N) < mig_p)

# interes_politica 0..3 depende de educ y edad
interest_lat <- -0.2 + (nivel-1)*0.55 + (age-30)/60 + rnorm(N, 0, 0.8)
cuts <- quantile(interest_lat, probs = c(0.22,0.50,0.78), na.rm = TRUE)
interes <- as.integer(cut(interest_lat, breaks = c(-Inf, cuts, Inf), labels = 0:3))
persona$interes_politica <- interes

# ideologia_1a5 1..5 depende AIM y region
ideo_lat <- rnorm(N) + (aim_num-4)*0.15 + (reg-2)*0.10
cuts5 <- quantile(ideo_lat, probs = c(0.2,0.4,0.6,0.8), na.rm = TRUE)
ideo <- as.integer(cut(ideo_lat, breaks = c(-Inf, cuts5, Inf), labels = 1:5))
persona$ideologia_1a5 <- ideo

# identificacion_partidaria 0/1 depende interes
pid_p <- clip(0.20 + interes*0.18, 0.15, 0.85)
persona$identificacion_partidaria <- as.integer(runif(N) < pid_p)

# voto_probable 1..3 depende ideologia
pA <- clip(0.55 - (ideo-3)*0.18, 0.10, 0.80)
pB <- clip(0.35 + (ideo-3)*0.18, 0.10, 0.80)
pI <- clip(1 - pA - pB, 0.05, 0.60)
tot <- pA+pB+pI
pA <- pA/tot; pB <- pB/tot; pI <- pI/tot
v <- runif(N)
persona$voto_probable <- ifelse(v < pA, 1, ifelse(v < pA+pB, 2, 3))

# Confianzas 1..5 correlacionadas
trust_lat <- rnorm(N) + (3-ideo)*0.12 + (interes-1.2)*0.05
cuts_tr <- quantile(trust_lat, probs = c(0.2,0.4,0.6,0.8), na.rm = TRUE)
persona$confianza_gobierno <- as.integer(cut(trust_lat + rnorm(N,0,0.35), breaks=c(-Inf,cuts_tr,Inf), labels=1:5))
persona$confianza_congreso <- as.integer(cut(trust_lat + rnorm(N,0,0.45), breaks=c(-Inf,cuts_tr,Inf), labels=1:5))
persona$confianza_medios   <- as.integer(cut(trust_lat + rnorm(N,0,0.55), breaks=c(-Inf,cuts_tr,Inf), labels=1:5))

# victima_delito_12m 0/1
vict_p <- ifelse(reg==1, 0.18, ifelse(reg==2, 0.14, 0.11))
persona$victima_delito_12m <- as.integer(runif(N) < vict_p)

# percepcion_inseguridad 1..5 depende victimización
insec_lat <- rnorm(N) + persona$victima_delito_12m*0.9 + ifelse(reg==1,0.2,0)
cuts_insec <- quantile(insec_lat, probs = c(0.2,0.4,0.6,0.8), na.rm = TRUE)
persona$percepcion_inseguridad <- as.integer(cut(insec_lat, breaks=c(-Inf,cuts_insec,Inf), labels=1:5))

# salud_mental_autorrep 1..5 depende inseguridad y cesantía
mh_lat <- rnorm(N) + (persona$percepcion_inseguridad-3)*0.25 + ifelse(situ==2,0.35,0) + ifelse(situ==3,0.15,0)
cuts_mh <- quantile(mh_lat, probs = c(0.2,0.4,0.6,0.8), na.rm = TRUE)
persona$salud_mental_autorrep <- as.integer(cut(mh_lat, breaks=c(-Inf,cuts_mh,Inf), labels=1:5))

# satisfaccion_vida 1..5 inversa a salud mental, positiva a ingreso
sat_lat <- rnorm(N) - (persona$salud_mental_autorrep-3)*0.35 + log1p(persona$ingreso_personal)*0.08
cuts_sat <- quantile(sat_lat, probs = c(0.2,0.4,0.6,0.8), na.rm = TRUE)
persona$satisfaccion_vida <- as.integer(cut(sat_lat, breaks=c(-Inf,cuts_sat,Inf), labels=1:5))

# prioridad_pais 1..8 con sesgos simples
prior <- integer(N)
for (i in 1:N) {
  if (!is.na(persona$percepcion_inseguridad[i]) && persona$percepcion_inseguridad[i] >= 4 && runif(1) < 0.45) {
    prior[i] <- 2
  } else if (!is.na(persona$ingreso_personal[i]) && persona$ingreso_personal[i] < 400000 && runif(1) < 0.35) {
    prior[i] <- 1
  } else if (!is.na(persona$migrante[i]) && persona$migrante[i]==0 && reg[i]==3 && runif(1) < 0.25) {
    prior[i] <- 5
  } else {
    prior[i] <- sample(1:8, 1, prob=c(0.18,0.20,0.14,0.10,0.10,0.12,0.10,0.06))
  }
}
persona$prioridad_pais <- prior

# hijos / pareja con lógica
p_hijos <- clip((age-22)/55, 0.05, 0.78)
persona$tiene_hijos <- as.integer(runif(N) < p_hijos)

persona$n_hijos <- 0L
for (i in 1:N) {
  if (persona$tiene_hijos[i] == 1) {
    lam <- 1.4 + (age[i]-30)/40 + ifelse(zona_persona[i]==2, 0.35, 0)
    lam <- clip(lam, 0.8, 3.2)
    k <- rpois(1, lam)
    persona$n_hijos[i] <- as.integer(clip(k, 1, 8))
  }
}

p_pareja <- clip(0.45 + (age-25)/90 - ifelse(situ==2,0.07,0), 0.10, 0.85)
persona$tiene_pareja <- as.integer(runif(N) < p_pareja)

persona$convive_con_pareja <- 0L
for (i in 1:N) {
  if (persona$tiene_pareja[i] == 1) {
    p_conv <- clip(0.55 + (age[i]-30)/120, 0.20, 0.90)
    persona$convive_con_pareja[i] <- as.integer(runif(1) < p_conv)
  }
}

# ----------------------------------------------------------
# Missingness (Tabla A) - cercano a tasas pedidas + MNAR
# ----------------------------------------------------------
persona$edad[mask_missing(N, 0.05)] <- NA
persona$sexo[mask_missing(N, 0.02)] <- NA

m <- mask_missing(N, 0.07) | (persona$interes_politica <= 1 & mask_missing(N, 0.06))
persona$nivel_educ[m] <- NA

m <- mask_missing(N, 0.18) | (persona$ingreso_personal < 300000 & mask_missing(N, 0.12))
persona$situacion_laboral[m] <- NA

m <- mask_missing(N, 0.08) | (situ != 1 & mask_missing(N, 0.20))
persona$ingreso_personal[m] <- NA

persona$clase_AIM[mask_missing(N, 0.07)] <- NA
persona$migrante[mask_missing(N, 0.04)] <- NA

m <- mask_missing(N, 0.12) | (age < 25 & mask_missing(N, 0.12))
persona$interes_politica[m] <- NA

m <- mask_missing(N, 0.08) | (interes == 0 & mask_missing(N, 0.20)) | (is.na(persona$interes_politica) & mask_missing(N, 0.10))
persona$ideologia_1a5[m] <- NA

m <- mask_missing(N, 0.16) | (interes <= 1 & mask_missing(N, 0.24))
persona$identificacion_partidaria[m] <- NA

m <- mask_missing(N, 0.14) | (persona$ola == "2" & mask_missing(N, 0.12)) | (interes == 0 & mask_missing(N, 0.22))
persona$voto_probable[m] <- NA

persona$confianza_gobierno[mask_missing(N, 0.12)] <- NA
persona$confianza_congreso[mask_missing(N, 0.14)] <- NA
persona$confianza_medios[mask_missing(N, 0.07)] <- NA

persona$prioridad_pais[mask_missing(N, 0.03)] <- NA
persona$victima_delito_12m[mask_missing(N, 0.02)] <- NA

m <- mask_missing(N, 0.05) | (is.na(persona$victima_delito_12m) & mask_missing(N, 0.06))
persona$percepcion_inseguridad[m] <- NA

persona$salud_mental_autorrep[mask_missing(N, 0.08)] <- NA
persona$satisfaccion_vida[mask_missing(N, 0.10)] <- NA
persona$tiene_hijos[mask_missing(N, 0.03)] <- NA
persona$n_hijos[mask_missing(N, 0.02)] <- NA
persona$tiene_pareja[mask_missing(N, 0.02)] <- NA
persona$convive_con_pareja[mask_missing(N, 0.03)] <- NA

# ----------------------------------------------------------
# Inconsistencias intencionales (pequeñas) para checks
# ----------------------------------------------------------
# 0.8%: tiene_hijos==0 pero n_hijos>0
idx <- which(persona$tiene_hijos == 0 & !is.na(persona$n_hijos))
if (length(idx) > 0) {
  bad <- sample(idx, size = max(1, floor(0.008*N)))
  persona$n_hijos[bad] <- sample(1:3, length(bad), replace = TRUE)
}

# 0.6%: tiene_pareja==0 pero convive==1
idx <- which(persona$tiene_pareja == 0 & !is.na(persona$convive_con_pareja))
if (length(idx) > 0) {
  bad <- sample(idx, size = max(1, floor(0.006*N)))
  persona$convive_con_pareja[bad] <- 1
}

# 0.5%: edades fuera de rango
bad <- sample(1:N, size = max(1, floor(0.005*N)))
persona$edad[bad] <- sample(c(16,17,100,101), length(bad), replace = TRUE)

# ----------------------------------------------------------
# Diccionario (CSV)
# ----------------------------------------------------------
dictionary <- data.frame(
  tabla = c(
    rep("encuesta_persona", 30),
    rep("hogar", 7)
  ),
  variable = c(
    "id_persona","id_hogar","ola","region","peso_muestral","estrato","conglomerado",
    "edad","sexo","nivel_educ","situacion_laboral","ingreso_personal","clase_AIM","migrante",
    "interes_politica","ideologia_1a5","identificacion_partidaria","voto_probable",
    "confianza_gobierno","confianza_congreso","confianza_medios",
    "prioridad_pais","victima_delito_12m","percepcion_inseguridad","salud_mental_autorrep",
    "satisfaccion_vida","tiene_hijos","n_hijos","tiene_pareja","convive_con_pareja",
    "id_hogar","tamano_hogar","jefe_hogar_sexo","jefe_hogar_educ","ingreso_hogar","tenencia_vivienda","zona"
  ),
  tipo = c(
    "character","character","character","character","numeric","character","character",
    "integer","integer","ordinal","integer","integer","character","integer",
    "ordinal","ordinal","integer","integer",
    "ordinal","ordinal","ordinal",
    "integer","integer","ordinal","ordinal",
    "ordinal","integer","integer","integer","integer",
    "character","integer","integer","ordinal","numeric","integer","integer"
  ),
  descripcion = c(
    "ID único persona","ID hogar (join)","Ola (1/2)","Región (1/2/3)","Ponderador 0.4–4.0",
    "Estrato muestral","Conglomerado/PSU",
    "Edad (con algunos errores intencionales)","Sexo (0/1)","Educación (1=baja,2=media,3=alta)",
    "Laboral (1=trabaja,2=cesante,3=inactivo)","Ingreso personal mensual (CLP)",
    "NSE AIM (1..7; 1≈AB … 7≈E)","Migrante (0/1)",
    "Interés política (0–3)","Ideología (1–5)","Identificación partidaria (0/1)","Voto probable (1–3)",
    "Confianza gobierno (1–5)","Confianza congreso (1–5)","Confianza medios (1–5)",
    "Principal problema (1–8)","Victimización 12m (0/1)","Percepción inseguridad (1–5)",
    "Salud mental autorrep. (1–5)","Satisfacción vida (1–5)","Tiene hijos (0/1)",
    "Número de hijos (0–8; con inconsistencias pequeñas)","Tiene pareja (0/1)","Convive con pareja (0/1; con inconsistencias pequeñas)",
    "ID hogar (llave)","Tamaño hogar (1–5)","Sexo jefe/a (1/2)",
    "Educación jefe/a (1–3)","Ingreso hogar (CLP, continuo)","Tenencia (1=propia,2=arrendada,3=otra)","Zona (1=urbana,2=rural)"
  ),
  stringsAsFactors = FALSE
)

# ----------------------------------------------------------
# Guardar CSVs
# ----------------------------------------------------------
write.csv(persona, paste0(aqui,"/encuesta_persona.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(hogar, paste0(aqui,"/hogar.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(dictionary, paste0(aqui,"/data_dictionary.csv"), row.names = FALSE, fileEncoding = "UTF-8")

cat("Listo: encuesta_persona.csv, hogar.csv, data_dictionary.csv\n")


