# Puxando as livrarias necessárias
library(tidyverse)
library(here)
library(glmmTMB)
library(DHARMa)

# Lendo os dados
ufc_data <- read.csv(here::here("Dados", "ufc_data.csv"))

# Filtrando o necessário para conduzir a análise
ufc_data_beyong_r1 <- ufc_data %>% 
  filter(Round > 1,
         !is.na(sig_str_landed_r1_Diff))

# Criando o boxplot
boxplot_r1 <- ggplot(ufc_data_beyong_r1, aes(x = Gender, y = sig_str_landed_r1_Diff, fill = Gender)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_boxplot(outlier.shape = NA, alpha = 0.9, width = 0.5, staplewidth = 0.4) +
  geom_jitter(width = 0.15, alpha = 0.3, size = 1) +
  labs(x = NULL,
       y = "Diferença de golpes significativos no R1 (vencedor − perdedor)") +
  theme_classic() +
  theme(legend.position = "none")

# Salvando o boxplot
ggsave(here::here("ibagens", "boxplot_sig_str_r1_genero.png"),
       plot = boxplot_r1, width = 6, height = 5, dpi = 300)

# Criando o modelo
m_t <- glmmTMB(sig_str_landed_r1_Diff ~ Gender,
               family = t_family(), # para lidar com outliers
               data = ufc_data_beyong_r1)

# análise de resíudos do modelo
res <- simulateResiduals(m_t)
plotResiduals(res, form = ufc_data_beyong_r1$Gender)
testCategorical(res, catPred = ufc_data_beyong_r1$Gender)

summary(m_t)
confint(m_t)

# Salvando os resultados do modelo
## O modelo em si:
saveRDS(m_t, here("modelos", "m_t_sig_str_r1_genero.rds"))

## O output do modelo:
capture.output(
  summary(m_t),
  confint(m_t),
  testCategorical(res, catPred = model.frame(m_t)$Gender),
  file = here("modelos", "m_t_sig_str_r1_genero_resultados.txt")
)

# Salvando a análise dos resíduos:
## Geral:
png(here("ibagens", "residuos_dharma_geral.png"),
    width = 2400, height = 1200, res = 300)
plot(res)
dev.off()

## Por gênero:
png(here("ibagens", "residuos_dharma_genero.png"),
    width = 2400, height = 1600, res = 300)
plotResiduals(res, form = model.frame(m_t)$Gender)
dev.off()
