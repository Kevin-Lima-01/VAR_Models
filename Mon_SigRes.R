# Atividade 1 - Econo Aplicada - Kevin Lima


###---### - Estabelecendo os Pacotes
rm(list=ls())
set.seed(123)

# Pacotes
###---###
# install.packages("minqa")
# install.packages("mvnfast")
# install.packages("C:/Users/KEVIN/Desktop/Lições FGV/6 Semestre/Econo Aplicada/ex1/HI_0.5_fixed3.tar.gz", repos = NULL, type = "source")
# install.packages("C:/Users/KEVIN/Desktop/Lições FGV/6 Semestre/Econo Aplicada/ex1/VARsignR_0.1.2.tar.gz", repos = NULL, type = "source")
###---###
library(minqa)
library(mvnfast)
library(HI)
library(VARsignR)
library(readxl)
library(ggplot2)
library(gridExtra)
library(dplyr)
library(tidyr)
library(corrplot)
library(psych)
library(vars)
library(tseries)
library(svars)
library(xtable)
library(stargazer)
library(tidyverse)
library(zoo)
library(tstools)
library(dynlm)
library(Quandl)
library(grid)
library(devtools)
library(httr)


###---### - Arrumando a Base
# Estabelecendo a base
df <- read_excel("C:/Users/KEVIN/Desktop/Lições FGV/6 Semestre/Econo Aplicada/ex1/data_ea1_uhlig.xlsx")
df$date <- as.Date(paste0(floor(df$dates), "-", 
                             (df$dates - floor(df$dates)) * 4 * 3 + 1, "-01"))
df$dates <- NULL
df_long <- df %>%
  dplyr::select(-date) %>%  
  pivot_longer(cols = everything(), names_to = "Variavel", values_to = "Valor") %>%
  group_by(Variavel) %>%
  mutate(Time = row_number()) %>%
  ungroup()

# Logaritimizar todas as variavies menos as taxas
ldf <- df
varl <- setdiff(names(df), c("date", "FFD", "spread"))
ldf[varl] <- log(ldf[varl])
ldf_long <- ldf %>%
  dplyr::select(-date) %>%  
  pivot_longer(cols = everything(), names_to = "Variavel", values_to = "Valor") %>%
  group_by(Variavel) %>%
  mutate(Time = row_number()) %>%
  ungroup()

###---### - Descritivas
# Variavies normais
summary(df)
describe(df[, -1])
dfstar <- as.data.frame(df)
stargazer(dfstar, type = "latex", title = "Estatísticas Descritivas Normais")

plots_list <- list()
variaveis <- names(df)[names(df) != "date"]
for (variavel in variaveis) {
  p <- ggplot(df, aes(x = date, y = !!sym(variavel))) +
    geom_line(color = "steelblue", size = 0.8) +
    labs(title = paste("Evolução do", variavel),
         x = "Data", y = variavel) +
    theme_minimal() +
    theme(plot.title = element_text(size = 10),
          axis.text = element_text(size = 8))
  
  plots_list[[variavel]] <- p
}
n_cols <- 3  
grid.arrange(grobs = plots_list, ncol = n_cols)
cor_matrix <- cor(df[, -which(names(df) == "date")], use = "complete.obs")
corrplot(cor_matrix, 
         method = "color",
         type = "upper",
         tl.cex = 0.8,
         tl.col = "black",
         addCoef.col = "black",
         number.cex = 0.7,
         title = "",
         mar = c(0, 0, 2, 0))

# Variaveis log
summary(ldf)
describe(ldf[, -1])
ldfstar <- as.data.frame(ldf)
stargazer(ldfstar, type = "latex", title = "Estatísticas Descritivas Logaritmizadas")

plots_list <- list()
variaveis <- names(ldf)[names(ldf) != "date"]
for (variavel in variaveis) {
  p <- ggplot(ldf, aes(x = date, y = !!sym(variavel))) +
    geom_line(color = "steelblue", size = 0.8) +
    labs(title = paste("Evolução do", variavel),
         x = "Data", y = variavel) +
    theme_minimal() +
    theme(plot.title = element_text(size = 10),
          axis.text = element_text(size = 8))
  
  plots_list[[variavel]] <- p
}
n_cols <- 3  
grid.arrange(grobs = plots_list, ncol = n_cols)
cor_matrix <- cor(ldf[, -which(names(ldf) == "date")], use = "complete.obs")
corrplot(cor_matrix, 
         method = "color",
         type = "upper",
         tl.cex = 0.8,
         tl.col = "black",
         addCoef.col = "black",
         number.cex = 0.7,
         title = "",
         mar = c(0, 0, 2, 0))


###---### - Modelo Uhlig
### Residuos VAR e Estacionariedade
varp <- cbind(
  GDP = ldf$GDP,
  Deflator = ldf$Deflator,
  Commodity = ldf$Commodity,
  FFD = ldf$FFD,
  NonReserves = ldf$NonReserves,
  TotReserves = ldf$TotReserves
)
cat("Teste de Estacionariedade (ADF) - Valores-p:\n") # Averiguar estacionariedade, não necessario, paper trabalha com um VAR é estimado diretamente em níveis
for(i in 1:ncol(varp)) {
  test_result <- adf.test(na.omit(varp[, i]))
  cat(sprintf("%s: %.4f\n", colnames(varp)[i], test_result$p.value))
}

modp <- VAR(varp, p = 4, type = "none") # Consideramos lags 4, base trimestral, similar ao paper que trabalha com lag 12 mas base mensal
summary(modp)

residualsp <- residuals(modp)
residual_plots <- list()
for(i in 1:ncol(residualsp)) {
  residual_df <- data.frame(
    Time = 1:nrow(residualsp),
    Residual = residualsp[, i],
    Variable = colnames(residualsp)[i]
  )
  
  residual_plots[[i]] <- ggplot(residual_df, aes(x = Time, y = Residual)) +
    geom_line(color = "steelblue", size = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    labs(title = paste("Resíduos -", colnames(residualsp)[i]),
         x = "Tempo", y = "Resíduos") +
    theme_minimal() +
    theme(plot.title = element_text(size = 11))
}
grid.arrange(grobs = residual_plots, ncol = 3)

cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residualsp)) {
  test <- tseries::adf.test(na.omit(residualsp[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residualsp)[i],
                                     ADF_Statistic = test$statistic,
                                     P_Value = test$p.value))
}
print(resultados_adf, row.names = FALSE)

cat("\nTeste de Autocorrelação Serial (Ljung-Box):\n")
serial_test <- serial.test(modp, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)

cat("\nTeste de Normalidade (Jarque-Bera):\n")
normality_test <- normality.test(modp)
print(normality_test)
# Residuos parecem ser bem comportados

### Aplicando Cholesky
choleskyp <- id.chol(modp)

create_plot <- function (selection_index) {
  plot (mb.boot (choleskyp , n.ahead = 40 , nboot = 1000) ,
         lowerq = 0.16 , 
         upperq = 0.84 , 
         distr = "gaussian",
         selection = c(selection_index , 4)) +
    theme_minimal ( base_size = 12) +
    theme (
      axis.text = element_text (size = 10) ,
      axis.title = element_text (size = 10) ,
      panel.grid = element_line (size = 0.5) ,
      panel.border = element_rect (color = " black ", fill = NA , size = 1)
    )
}
plots <- lapply (1:6 , create_plot)
grid.arrange (grobs = plots , ncol = 2)

# Decomposição da variancia
fevd_vars <- vars::fevd(modp, n.ahead = 20)
horizontes <- c(4, 8, 12, 20)  
tabela_formatada <- data.frame(
  Variável = colnames(varp),
  Contrib_4Q = numeric(6),
  Contrib_8Q = numeric(6),
  Contrib_12Q = numeric(6),
  Contrib_20Q = numeric(6)
)
for(i in 1:6) {
  tabela_formatada$Contrib_4Q[i] <- round(fevd_vars[[i]][4, 4] * 100, 2)   
  tabela_formatada$Contrib_8Q[i] <- round(fevd_vars[[i]][8, 4] * 100, 2)   
  tabela_formatada$Contrib_12Q[i] <- round(fevd_vars[[i]][12, 4] * 100, 2) 
  tabela_formatada$Contrib_20Q[i] <- round(fevd_vars[[i]][20, 4] * 100, 2) 
}
cat("DECOMPOSIÇÃO DA VARIÂNCIA - CHOQUE DE JUROS (FFD)\n")
cat("=================================================\n\n")
print(tabela_formatada, row.names = FALSE)

### Restrição de Sinais
tsp <- ts(ldf[, c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves")],
                   start = c(year(min(ldf$date)), quarter(min(ldf$date))),
                   end = c(year(max(ldf$date)), quarter(max(ldf$date))),
                   frequency = 4)

res1 <- c(+4, -3, -2, -5)
modsign1 <- uhlig.reject(Y = tsp,
                            nlags = 4,
                            draws = 1000,
                            subdraws = 1000,
                            nkeep = 1000,
                            KMIN = 1,
                            KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                            constrained = res1,
                            constant = FALSE,
                            steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
tit1 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = tit1 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = tit1,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)


###---### - Modelo Novo
#### Analise Residuos sem Spread
varu1 <- cbind(
  GDP = ldf$GDP,
  Deflator = ldf$Deflator,
  Commodity = ldf$Commodity,
  FFD = ldf$FFD,
  NonReserves = ldf$NonReserves,
  TotReserves = ldf$TotReserves,
  Consumption = ldf$Consumption,
  Investment = ldf$Investment
)
cat("Teste de Estacionariedade (ADF) - Valores-p:\n") # Averiguar estacionariedade, não necessario, paper trabalha com um VAR é estimado diretamente em níveis
for(i in 1:ncol(varu1)) {
  test_result <- adf.test(na.omit(varu1[, i]))
  cat(sprintf("%s: %.4f\n", colnames(varu1)[i], test_result$p.value))
}

modp <- VAR(varu1, p = 4, type = "none") # Consideramos lags 4, base trimestral, similar ao paper que trabalha com lag 12 mas base mensal
summary(modp)

residualsp <- residuals(modp)
residual_plots <- list()
for(i in 1:ncol(residualsp)) {
  residual_df <- data.frame(
    Time = 1:nrow(residualsp),
    Residual = residualsp[, i],
    Variable = colnames(residualsp)[i]
  )
  
  residual_plots[[i]] <- ggplot(residual_df, aes(x = Time, y = Residual)) +
    geom_line(color = "steelblue", size = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    labs(title = paste("Resíduos -", colnames(residualsp)[i]),
         x = "Tempo", y = "Resíduos") +
    theme_minimal() +
    theme(plot.title = element_text(size = 11))
}
grid.arrange(grobs = residual_plots, ncol = 3)

cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residualsp)) {
  test <- tseries::adf.test(na.omit(residualsp[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residualsp)[i],
                                     ADF_Statistic = test$statistic,
                                     P_Value = test$p.value))
}
print(resultados_adf, row.names = FALSE)

cat("\nTeste de Autocorrelação Serial (Ljung-Box):\n")
serial_test <- serial.test(modp, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)

cat("\nTeste de Normalidade (Jarque-Bera):\n")
normality_test <- normality.test(modp)
print(normality_test)

### Restrição consumo
tsu1 <- ts(ldf[, c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment")],
          start = c(year(min(ldf$date)), quarter(min(ldf$date))),
          end = c(year(max(ldf$date)), quarter(max(ldf$date))),
          frequency = 4)

resu1 <- c(+4, -3, -2, -5, -7)
modsign1 <- uhlig.reject(Y = tsu1,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu1,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu1 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu1 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu1,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição investimento
resu2 <- c(+4, -3, -2, -5, -8)
modsign1 <- uhlig.reject(Y = tsu1,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu2,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu1 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu1 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu1,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição investimento e consumo
resu3 <- c(+4, -3, -2, -5, -7, -8)
modsign1 <- uhlig.reject(Y = tsu1,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu3,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu1 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu1 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu1,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição normais
resu4 <- c(+4, -3, -2, -5)
modsign1 <- uhlig.reject(Y = tsu1,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu4,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu1 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu1 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu1,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

#### Analise Residuos com Spread
varu2 <- cbind(
  GDP = ldf$GDP,
  Deflator = ldf$Deflator,
  Commodity = ldf$Commodity,
  FFD = ldf$FFD,
  NonReserves = ldf$NonReserves,
  TotReserves = ldf$TotReserves,
  Consumption = ldf$Consumption,
  Investment = ldf$Investment,
  spread = ldf$spread
)
varu2 <- na.omit(varu2)
cat("Teste de Estacionariedade (ADF) - Valores-p:\n") # Averiguar estacionariedade, não necessario, paper trabalha com um VAR é estimado diretamente em níveis
for(i in 1:ncol(varu2)) {
  test_result <- adf.test(na.omit(varu2[, i]))
  cat(sprintf("%s: %.4f\n", colnames(varu2)[i], test_result$p.value))
}

modp <- VAR(varu2, p = 4, type = "none") # Consideramos lags 4, base trimestral, similar ao paper que trabalha com lag 12 mas base mensal
summary(modp)

residualsp <- residuals(modp)
residual_plots <- list()
for(i in 1:ncol(residualsp)) {
  residual_df <- data.frame(
    Time = 1:nrow(residualsp),
    Residual = residualsp[, i],
    Variable = colnames(residualsp)[i]
  )
  
  residual_plots[[i]] <- ggplot(residual_df, aes(x = Time, y = Residual)) +
    geom_line(color = "steelblue", size = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    labs(title = paste("Resíduos -", colnames(residualsp)[i]),
         x = "Tempo", y = "Resíduos") +
    theme_minimal() +
    theme(plot.title = element_text(size = 11))
}
grid.arrange(grobs = residual_plots, ncol = 3)

cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residualsp)) {
  test <- tseries::adf.test(na.omit(residualsp[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residualsp)[i],
                                     ADF_Statistic = test$statistic,
                                     P_Value = test$p.value))
}
print(resultados_adf, row.names = FALSE)

cat("\nTeste de Autocorrelação Serial (Ljung-Box):\n")
serial_test <- serial.test(modp, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)

cat("\nTeste de Normalidade (Jarque-Bera):\n")
normality_test <- normality.test(modp)
print(normality_test)

### Restrição original
tsu2 <- ts(ldf[, c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")],
           start = c(year(min(ldf$date)), quarter(min(ldf$date))),
           end = c(year(max(ldf$date)), quarter(max(ldf$date))),
           frequency = 4)
tsu2 <- na.omit(tsu2)
resu5 <- c(+4, -3, -2, -5)
modsign1 <- uhlig.reject(Y = tsu2,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu5,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu2 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu2 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu2,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição spread
resu6 <- c(+4, -3, -2, -5, +9)
modsign1 <- uhlig.reject(Y = tsu2,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu6,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu2 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu2 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu2,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição consumo
resu7 <- c(+4, -3, -2, -5, -7)
modsign1 <- uhlig.reject(Y = tsu2,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu7,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu2 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu2 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu2,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição invest
resu8 <- c(+4, -3, -2, -5, -8)
modsign1 <- uhlig.reject(Y = tsu2,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu8,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu2 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu2 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu2,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição consumo e invest
resu9 <- c(+4, -3, -2, -5, -7, -8)
modsign1 <- uhlig.reject(Y = tsu2,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu9,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu2 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu2 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu2,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição consumo e spread
resu10 <- c(+4, -3, -2, -5, -7, +9)
modsign1 <- uhlig.reject(Y = tsu2,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu10,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu2 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu2 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu2,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição invest e spread
resu11 <- c(+4, -3, -2, -5, -8, +9)
modsign1 <- uhlig.reject(Y = tsu2,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu11,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu2 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu2 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu2,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)

### Restrição consumo, invest e spread
resu12 <- c(+4, -3, -2, -5, -7, -8, +9)
modsign1 <- uhlig.reject(Y = tsu2,
                         nlags = 4,
                         draws = 1000,
                         subdraws = 1000,
                         nkeep = 1000,
                         KMIN = 1,
                         KMAX = 2, # Como no paper, trabalhos com uma restrição de k=5 (6 meses), ou 2 trimestres
                         constrained = resu12,
                         constant = FALSE,
                         steps = 20) # 5 anos ou 60 meses ou 20 trimestres, seguindo o paper 
titu2 <- c("GDP", "Deflator", "Commodity", "FFD", "NonReserves", "TotReserves", "Consumption", "Investment", "spread")
irfplot ( irfdraws = modsign1$IRFS ,
          type = "median",
          labels = titu2 ,
          save = FALSE ,
          bands = c(0.16 , 0.84) ,
          grid = FALSE ,
          bw = TRUE )

# Decomposição de Variancia com restrição de sinais
IRF_sign <- modsign1$IRFS
irf_magnitude <- apply(IRF_sign, c(2, 3), function(x) mean(abs(x)))
fevd_conservative <- t(apply(irf_magnitude, 1, function(x) x / sum(x) * 100))
tabela_conservative <- data.frame(
  Variável = titu2,
  Contrib_4Q = round(fevd_conservative[4, ], 2),
  Contrib_8Q = round(fevd_conservative[8, ], 2),
  Contrib_12Q = round(fevd_conservative[12, ], 2),
  Contrib_20Q = round(fevd_conservative[20, ], 2)
)
cat("DECOMPOSIÇÃO CONSERVADORA\n")
cat("=========================\n\n")
print(tabela_conservative, row.names = FALSE)