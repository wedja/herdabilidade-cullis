# Pacotes
library(readxl)
library(dplyr)
library(lme4)
library(tibble)
library(openxlsx)

# 1) Importa dados e organiza
df <- read_excel("dados.xlsx", sheet = "2023") %>%
  rename(
    block = bloc,
    genotype = trat,
    nc = NC,
    dm = DM,
    bm = BM,
    fal = FAL,
    am = AM,
    ne = NE,
    pm = PM
  )

# 2) Corrige colunas numéricas
num_cols <- c("nc","dm","bm","fal","am","ne","pm")

df[num_cols] <- lapply(df[num_cols], function(x) {
  x2 <- as.character(x)
  x2[x2 == "-"] <- NA
  x2 <- gsub(",", ".", x2)
  x2 <- as.numeric(x2)
  round(x2, 2)
})

# 3) Converte fatores
df <- df %>%
  mutate(
    block = as.factor(block),
    genotype = as.factor(genotype)
  )

# 4) Função para herdabilidade de Cullis por variável
calc_cullis <- function(var_name){
  form <- as.formula(paste(var_name, "~ 1 + (1|block) + (1|genotype)"))
  mod  <- lmer(form, data = df)
  
  # variância genética
  vc <- as.data.frame(VarCorr(mod))
  sigma_g2 <- vc[vc$grp=="genotype","vcov"]
  
  # Prediction Error Variance (PEV) médio
  ranef_trat <- ranef(mod, condVar = TRUE)$genotype
  pev <- attr(ranef_trat, "postVar")[1,1,] 
  PEV_medio <- mean(pev)
  
  # Herdabilidade de Cullis
  H2_Cullis <- 1 - (PEV_medio / sigma_g2)
  
  tibble(
    Variavel = var_name,
    Sigma_g2 = sigma_g2,
    PEV_medio = PEV_medio,
    H2_Cullis = H2_Cullis
  )
}

# 5) Aplicar a todas as variáveis numéricas
resultados_cullis <- lapply(num_cols, calc_cullis) %>% bind_rows()

# 6) Exportar para Excel
write.xlsx(resultados_cullis, "herdabilidade_cullis_todas_variaveis_planta.xlsx")

# Visualizar no console
print(resultados_cullis)
