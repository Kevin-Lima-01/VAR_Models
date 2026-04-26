# Atividade 2 - Econo Aplicada - Kevin Lima


###---### - Estabelecendo os Pacotes
rm(list=ls())
set.seed(123)

# Pacotes
###---###
#url <- "https://raw.githubusercontent.com/anguyen1210/var-tools/master/R/extract_varirf.R"
#temp_file <- tempfile(fileext = ".R")
#download.file(url, temp_file)
#source(temp_file)
###---###
library(tidyverse)
library(stargazer)
library(dplyr)
library(Quandl)
library(tstools)
library(zoo)
library(dynlm)
library(vars)
library(svars)
library(gridExtra)
library(aTSA)
library(devtools)
library(grid)
library(ggplot2)
library(tseries)
library(lubridate)
library(remotes)
#remotes::install_github("angusmoore/varexternalinstrument")
library(varexternalinstrument)
library(sandwich)
library(lmtest)
#install_github("martinbaumgaertner/varexternal")
library(varexternal)
library(openxlsx)
library(psych)
library(corrplot)
library(ggcorrplot)
library(reshape2)
library(forecast)
library(modelsummary)

###---### - Estabelecendo as bases
df_var <- read.xlsx("C:/Users/KEVIN/Desktop/Lições FGV/6 Semestre/Econo Aplicada/ex2/data_ea2_gk.xlsx", sheet = 1)
df_ins <- read.xlsx("C:/Users/KEVIN/Desktop/Lições FGV/6 Semestre/Econo Aplicada/ex2/data_ea2_gk.xlsx", sheet = 2)


if(!"dates" %in% names(df_var)) {
  df_var$dates <- with(df_var, ymd(paste(year, month, 1, sep="-")))
}
if(!"dates" %in% names(df_ins)) {
  df_ins$dates <- with(df_ins, ymd(paste(year, month, 1, sep="-")))
}

colunas_numericas_var <- names(df_var)[sapply(df_var, is.numeric)]
colunas_numericas_var <- setdiff(colunas_numericas_var, c("year", "month"))
df_var_numeric <- df_var[, colunas_numericas_var]
colunas_numericas_ins <- names(df_ins)[sapply(df_ins, is.numeric)]
colunas_numericas_ins <- setdiff(colunas_numericas_ins, c("year", "month"))
df_ins_numeric <- df_ins[, colunas_numericas_ins]

variaveis_long <- df_var[, colunas_numericas_var, drop = FALSE]
variaveis_long$dates <- df_var$dates
variaveis_long <- variaveis_long %>%
  pivot_longer(cols = -dates, names_to = "variavel", values_to = "valor")
instrumentos_long <- df_ins[, colunas_numericas_ins, drop = FALSE]
instrumentos_long$dates <- df_ins$dates
instrumentos_long <- instrumentos_long %>%
  pivot_longer(cols = -dates, names_to = "instrumento", values_to = "valor")

df_combinado <- merge(df_var, df_ins, by = "dates", suffixes = c("_var", "_ins"))
colunas_numericas_combinadas <- names(df_combinado)[sapply(df_combinado, is.numeric)]
df_combinado_numeric <- df_combinado[, colunas_numericas_combinadas]


###---### - Descritivas
# Summary e estatisticas
summary(df_var)
cat("ESTATÍSTICAS DESCRITIVAS DAS VARIÁVEIS PRINCIPAIS\n")
cat("=", strrep("=", 60), "\n\n")
estatisticas_var <- df_var[, colunas_numericas_var, drop = FALSE] %>%
  psych::describe() %>%
  as.data.frame() %>%
  round(4)
colunas_desejadas <- c("mean", "sd", "min", "max", "median", "skew", "kurtosis", "n")
estatisticas_var <- estatisticas_var[, colnames(estatisticas_var) %in% colunas_desejadas]
print(estatisticas_var)
stargazer(df_var_numeric, type = "latex")

summary(df_ins)
cat("\nESTATÍSTICAS DESCRITIVAS DOS INSTRUMENTOS\n")
cat("=", strrep("=", 50), "\n\n")
estatisticas_ins <- df_ins[, colunas_numericas_ins, drop = FALSE] %>%
  psych::describe() %>%
  as.data.frame() %>%
  round(4)
estatisticas_ins <- estatisticas_ins[, colnames(estatisticas_ins) %in% colunas_desejadas]
print(estatisticas_ins)
stargazer(df_ins_numeric, type = "latex")

# Graficos seriais
theme_econometric <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14,
                                margin = margin(b = 15)),
      plot.subtitle = element_text(hjust = 0.5, size = 11, color = "gray30"),
      axis.title = element_text(face = "bold"),
      axis.text = element_text(size = 10),
      panel.grid.major = element_line(color = "gray90", size = 0.3),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(fill = NA, color = "black", size = 0.8),
      strip.background = element_rect(fill = "#2C3E50", color = "black"),
      strip.text = element_text(color = "white", face = "bold", size = 11),
      legend.position = "none",
      plot.margin = margin(15, 15, 15, 15)
    )
}
nomes_variaveis <- c(
  "logcpi" = "Índice de Preços (log)",
  "logip" = "Produção Industrial (log)", 
  "gs1" = "Taxa de Juros 1 Ano",
  "gs2" = "Taxa de Juros 2 Anos",
  "cm5yr" = "Taxa 5 Anos",
  "cm10yr" = "Taxa 10 Anos", 
  "cm5f5" = "Forward 5x5",
  "ebp" = "Prêmio de Risco Bancário",
  "mortg_spread_m" = "Spread de Hipoteca",
  "cp3m_spread_m" = "Spread CP 3 Meses",
  "ff_exp1yr" = "Expectativa FF 1 Ano",
  "ff" = "Federal Funds Rate"
)
plot_var_facet1 <- ggplot(variaveis_long, aes(x = dates, y = valor)) +
  geom_line(color = "#2E86AB", size = 0.7, alpha = 0.8) +
  geom_smooth(method = "loess", color = "#E63946", se = FALSE, size = 1.2) +
  labs(title = "SÉRIES TEMPORAIS DAS VARIÁVEIS MACROECONÔMICAS",
       subtitle = "Linha azul: Série original | Linha vermelha: Tendência",
       x = "Período", y = "Valor") +
  theme_econometric() +
  facet_wrap(~variavel, scales = "free_y", labeller = as_labeller(nomes_variaveis)) +
  scale_x_date(date_breaks = "4 years", date_labels = "%Y")
print(plot_var_facet1)
plot_var_facet2 <- ggplot(variaveis_long, aes(x = dates, y = valor)) +
  geom_line(color = "#2E86AB", size = 0.7, alpha = 0.8) +
  labs(title = "SÉRIES TEMPORAIS DAS VARIÁVEIS MACROECONÔMICAS",
       x = "Período", y = "Valor") +
  theme_econometric() +
  facet_wrap(~variavel, scales = "free_y", labeller = as_labeller(nomes_variaveis)) +
  scale_x_date(date_breaks = "4 years", date_labels = "%Y")
print(plot_var_facet2)

nomes_instrumentos <- c(
  "ff1_tc" = "FF 1 Mês (TC)",
  "ff4_tc" = "FF 4 Meses (TC)", 
  "ed2_tc" = "ED 2 Meses (TC)",
  "ed3_tc" = "ED 3 Meses (TC)", 
  "ed4_tc" = "ED 4 Meses (TC)"
)
plot_ins_facet1 <- ggplot(instrumentos_long, aes(x = dates, y = valor)) +
  geom_line(color = "#2E86AB", size = 0.7) +
  geom_point(color = "#2E86AB", size = 1, alpha = 0.6) +
  labs(title = "SÉRIES TEMPORAIS DOS INSTRUMENTOS DE IDENTIFICAÇÃO",
       subtitle = "Instrumentos de política monetária",
       x = "Período", y = "Valor") +
  theme_econometric() +
  facet_wrap(~instrumento, scales = "free_y", labeller = as_labeller(nomes_instrumentos)) +
  scale_x_date(date_breaks = "4 years", date_labels = "%Y")
print(plot_ins_facet1)
plot_ins_facet2 <- ggplot(instrumentos_long, aes(x = dates, y = valor)) +
  geom_line(color = "#2E86AB", size = 0.7) +
  labs(title = "SÉRIES TEMPORAIS DOS INSTRUMENTOS",
       subtitle = "Instrumentos de política monetária",
       x = "Período", y = "Valor") +
  theme_econometric() +
  facet_wrap(~instrumento, scales = "free_y", labeller = as_labeller(nomes_instrumentos)) +
  scale_x_date(date_breaks = "4 years", date_labels = "%Y")
print(plot_ins_facet2)

# Correlações
cat("MATRIZ DE CORRELAÇÃO - VARIÁVEIS (INTRABASE)\n")
cat("=", strrep("=", 50), "\n\n")
matriz_cor_var <- cor(df_var_numeric, use = "complete.obs")
print(round(matriz_cor_var, 3))
corrplot_var <- ggcorrplot(matriz_cor_var,
                           method = "circle",
                           type = "lower",
                           lab = TRUE,
                           lab_size = 3,
                           colors = c("#E46726", "white", "#6D9EC1"),
                           title = "Matriz de Correlação - Variáveis Macroeconômicas",
                           ggtheme = theme_minimal())
print(corrplot_var)

cat("\nMATRIZ DE CORRELAÇÃO - INSTRUMENTOS (INTRABASE)\n")
cat("=", strrep("=", 50), "\n\n")
matriz_cor_ins <- cor(df_ins_numeric, use = "complete.obs")
print(round(matriz_cor_ins, 3))
corrplot_ins <- ggcorrplot(matriz_cor_ins,
                           method = "circle",
                           type = "lower",
                           lab = TRUE,
                           lab_size = 3,
                           colors = c("#E46726", "white", "#6D9EC1"),
                           title = "Matriz de Correlação - Instrumentos",
                           ggtheme = theme_minimal())
print(corrplot_ins)

cat("\nMATRIZ DE CORRELAÇÃO - VARIÁVEIS vs INSTRUMENTOS (INTERBASES)\n")
cat("=", strrep("=", 60), "\n\n")
var_cols <- grep("_var$|^log|^gs|^cm|^ebp|^mortg|^cp3m|^ff_exp|^ff$", 
                 names(df_combinado_numeric), value = TRUE)
var_cols <- unique(var_cols)
var_cols <- var_cols[!grepl("year|month", var_cols)]
ins_cols <- grep("_ins$|_tc$|^ff[0-9]|^ed[0-9]", names(df_combinado_numeric), value = TRUE)
ins_cols <- unique(ins_cols)
ins_cols <- ins_cols[!grepl("year|month", ins_cols)]
cat("Variáveis incluídas na análise:\n")
print(var_cols)
cat("\nInstrumentos incluídos na análise:\n")
print(ins_cols)
matriz_cor_inter <- cor(df_combinado_numeric[, var_cols], 
                        df_combinado_numeric[, ins_cols], 
                        use = "complete.obs")
print(round(matriz_cor_inter, 3))
if ("ff" %in% var_cols) {
  cat("\nCORRELAÇÕES ESPECÍFICAS DA VARIÁVEL ff:\n")
  ff_correlations <- matriz_cor_inter["ff", ]
  print(round(ff_correlations, 3))
}
corrplot_inter <- ggcorrplot(matriz_cor_inter,
                             method = "circle",
                             lab = TRUE,
                             lab_size = 2.5,
                             colors = c("#E46726", "white", "#6D9EC1"),
                             title = "Correlação entre Variáveis e Instrumentos",
                             ggtheme = theme_minimal()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(corrplot_inter)


###---### - Residuos Cholesky
# Averiguando residuos de um VAR
variaveis_var <- c("logip", "logcpi", "gs1", "ebp")
dados_var <- df_var_numeric[, variaveis_var]

info_crit <- VARselect(dados_var, lag.max = 24, type = "const")
print(info_crit$selection) 

num_lags <- info_crit$selection["AIC(n)"] # Pelo criteiro AIC, fazemos como o paper e selecionamos o modelo que minimiza, p=7.
modelo_var <- VAR(dados_var, p = 12, type = "const") # Todavia, o lag que melhor replica os achados é p=12, escolhemos 12 para indicar o efeito do ano
residuos <- residuals(modelo_var)

# Graficos
par(mar = c(4, 4, 3, 2) + 0.1)  
par(mgp = c(2, 0.5, 0))       
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos)) {
  if (i == 1) {
    plot(residuos[, i], 
         main = paste("Resíduos -", colnames(residuos)[i]),
         ylab = "Resíduos", 
         xlab = "Tempo", 
         type = "l",
         col = "#2E86AB",
         lwd = 1.5,
         cex.main = 0.9,
         cex.lab = 0.8,
         cex.axis = 0.8)
  } else {
    plot(residuos[, i], 
         main = paste("Resíduos -", colnames(residuos)[i]),
         ylab = "Resíduos", 
         xlab = "Tempo", 
         type = "l",
         col = "#2E86AB",
         lwd = 1.5,
         cex.main = 0.9,
         cex.lab = 0.8,
         cex.axis = 0.8)
  }
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}

par(mfrow = c(2, 2), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
for(i in 1:ncol(residuos)) {
  plot(residuos[, i], 
       main = paste("Resíduos -", colnames(residuos)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))

# Teste ADF
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos)) {
  test <- tseries::adf.test(na.omit(residuos[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)

# Teste LB
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos)) {
  cat("Variável:", colnames(residuos)[i], "\n")
  teste_lb <- Box.test(residuos[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos)[i]]] <- teste_lb
  print(teste_lb)
}

cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)

# Teste JB
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos)) {
  cat("Variável:", colnames(residuos)[i], "\n")
  teste_jb <- jarque.bera.test(residuos[, i])
  jarque_bera_results[[colnames(residuos)[i]]] <- teste_jb
  print(teste_jb)
}

cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var)
print(normality_test)


###---### - Restrição Cholesky
cholesky_identification <- id.chol(modelo_var)
cat("Ordem das variáveis no VAR:\n")
print(colnames(cholesky_identification$y))
cat("gs1 está na posição:", which(colnames(cholesky_identification$y) == "gs1"), "\n")
variaveis <- colnames(cholesky_identification$y)
posicao_gs1 <- which(variaveis == "gs1")

irf_choque_monetario <- irf(modelo_var, 
                            impulse = "gs1", 
                            response = variaveis,
                            n.ahead = 50,
                            ortho = TRUE,
                            boot = TRUE,
                            ci = 0.95,
                            runs = 2000, # Assumimos um bootstrap entre 1000 e 10000
                            seed = 123)
plot_irf_simples <- function(irf_obj, resposta_var, titulo) {
  dados <- data.frame(
    periodo = 1:length(irf_obj$irf$gs1[, resposta_var]),
    irf = irf_obj$irf$gs1[, resposta_var],
    lower = irf_obj$Lower$gs1[, resposta_var],
    upper = irf_obj$Upper$gs1[, resposta_var]
  )
  ggplot(dados, aes(x = periodo)) +
    geom_hline(yintercept = 0, color = "black", linetype = "dashed", size = 0.5) +
    geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#2E86AB", alpha = 0.3) +
    geom_line(aes(y = irf), color = "#E63946", size = 1.2) +
    labs(title = titulo,
         x = "Horizonte (meses)",
         y = "Resposta") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 12, hjust = 0.5, face = "bold"),
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(color = "black", fill = NA)
    )
}

irf_producao <- plot_irf_simples(irf_choque_monetario, "logip", 
                                 "Produção Industrial (logip)")
irf_inflacao <- plot_irf_simples(irf_choque_monetario, "logcpi",
                                 "Inflação (logcpi)")
irf_juros <- plot_irf_simples(irf_choque_monetario, "gs1",
                              "Taxa de Juros (gs1)")
irf_risco <- plot_irf_simples(irf_choque_monetario, "ebp",
                              "Prêmio de Risco (ebp)")
grid_irfs <- grid.arrange(
  irf_producao + theme(plot.title = element_text(size = 11)),
  irf_inflacao + theme(plot.title = element_text(size = 11)),
  irf_juros + theme(plot.title = element_text(size = 11)),
  irf_risco + theme(plot.title = element_text(size = 11)),
  ncol = 2,
  top = textGrob("",
                 gp = gpar(fontsize = 14, fontface = "bold", col = "#2C3E50")),
  bottom = textGrob("",
                    gp = gpar(fontsize = 10, col = "#666666"))
)


###---### - Primeiro estagio da regressão de instrumento
# Taxa de 1 ano
resj <- residuos[, 3]
reg_ins <- df_ins[-(1:12),] # Ajuste relativo aos residuos, removemos o numero de variavies associadas ao lag
mod1 <- lm(resj ~ 0 + ff1_tc, data = reg_ins)
mod2 <- lm(resj ~ 0 + ff4_tc, data = reg_ins)
mod3 <- lm(resj ~ 0 + ed4_tc, data = reg_ins)
mod4 <- lm(resj ~ 0 + ff4_tc + ed4_tc, data = reg_ins)
mod5 <- lm(resj ~ 0 + ff1_tc + ff4_tc + ed2_tc + ed3_tc + ed4_tc, data = reg_ins)
stargazer(
  mod1, mod2, mod3, mod4, mod5,
  type = "text",  
  title = "Tabela 3: Efeitos dos Instrumentos de Alta Frequência nos Resíduos do VAR",
  dep.var.labels = "Resíduo da Taxa de 1 Ano",
  covariate.labels = c("FF1", "FF4", "ED2", "ED3", "ED4"),
  omit.stat = c("ser", "f", "adj.rsq"), 
  no.space = TRUE,
  align = TRUE,
  column.labels = c("(1)", "(2)", "(3)", "(4)", "(5)"),
  model.numbers = FALSE,
  notes = "Estatísticas t robustas entre parênteses. *** p<0.01, ** p<0.05, * p<0.1."
)

# Taxa de 2 anos
variaveis_var_alt <- c("logip", "logcpi", "gs2", "ebp")
dados_var_alt <- df_var_numeric[, variaveis_var_alt]
modelo_var_alt <- VAR(dados_var_alt, p = 12, type = "const") 
residuos_alt <- residuals(modelo_var_alt)
resj_alt <- residuos_alt[,3]
mod1_alt <- lm(resj_alt ~ 0 + ff1_tc, data = reg_ins)
mod2_alt <- lm(resj_alt ~ 0 + ff4_tc, data = reg_ins)
mod3_alt <- lm(resj_alt ~ 0 + ed4_tc, data = reg_ins)
mod4_alt <- lm(resj_alt ~ 0 + ff4_tc + ed4_tc, data = reg_ins)
mod5_alt <- lm(resj_alt ~ 0 + ff1_tc + ff4_tc + ed2_tc + ed3_tc + ed4_tc, data = reg_ins)
stargazer(
  mod1_alt, mod2_alt, mod3_alt, mod4_alt, mod5_alt,
  type = "text",  
  title = "Tabela 3: Efeitos dos Instrumentos de Alta Frequência nos Resíduos do VAR",
  dep.var.labels = "Resíduo da Taxa de 2 Ano",
  covariate.labels = c("FF1", "FF4", "ED2", "ED3", "ED4"),
  omit.stat = c("ser", "f", "adj.rsq"), 
  no.space = TRUE,
  align = TRUE,
  column.labels = c("(1)", "(2)", "(3)", "(4)", "(5)"),
  model.numbers = FALSE,
  notes = "Estatísticas t robustas entre parênteses. *** p<0.01, ** p<0.05, * p<0.1."
)

# Grafico coletivo
stargazer(
  mod1, mod2, mod3, mod4, mod5,
  type = "latex",  
  title = "Tabela 3: Efeitos dos Instrumentos de Alta Frequência nos Resíduos do VAR",
  dep.var.labels = "Resíduo da Taxa de 1 Ano",
  covariate.labels = c("FF1", "FF4", "ED2", "ED3", "ED4"),
  omit.stat = c("ser", "f", "adj.rsq"), 
  no.space = TRUE,
  align = TRUE,
  column.labels = c("(1)", "(2)", "(3)", "(4)", "(5)"),
  model.numbers = FALSE,
  notes = "Estatísticas t robustas entre parênteses. *** p<0.01, ** p<0.05, * p<0.1."
)
stargazer(
  mod1_alt, mod2_alt, mod3_alt, mod4_alt, mod5_alt,
  type = "latex",  
  title = "Tabela 3: Efeitos dos Instrumentos de Alta Frequência nos Resíduos do VAR",
  dep.var.labels = "Resíduo da Taxa de 2 Ano",
  covariate.labels = c("FF1", "FF4", "ED2", "ED3", "ED4"),
  omit.stat = c("ser", "f", "adj.rsq"), 
  no.space = TRUE,
  align = TRUE,
  column.labels = c("(1)", "(2)", "(3)", "(4)", "(5)"),
  model.numbers = FALSE,
  notes = "Estatísticas t robustas entre parênteses. *** p<0.01, ** p<0.05, * p<0.1."
)

###---### - Regressão Instrumental (Base)
# Ajustes Iniciais
ff4_instrument <- na.trim(df_ins$ff4_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1990)
dados_var_filtrado <- dados_var_filtrado[, variaveis_var, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1990, 1),
                   frequency = 12)
ff4_filtrado <- ff4_instrument[!is.na(ff4_instrument)]

# Gerando o VAR
var_bas <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,
  0.95,
  0,
  3,
  0.1,
  50,
  ci_type = c("msw"),
  print_wald = T,
  instrument_name="monetary shock"
)  

# Graficos
sh.col <- "black"
names(sh.col) <- c("monetary shock")
plots <- pretty_irf(
  data = list(var_bas$irfs),
  shock_names = "monetary shock",
  pretty_names = c("IP", "CPI", "1Y Bond Yield", "EBP"),
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos <- c("Produção Industrial (logip)", "Inflação (logcpi)", "Taxa de Juros (gs1)", "Prêmio de Risco (ebp)")
plots_list <- plot(plots)
for (i in 1:4) {
  plots_list[[i]] <- plots_list[[i]] + ggtitle(titulos[i])
}
final_plot <- (plots_list[[1]] | plots_list[[2]]) /
  (plots_list[[3]] | plots_list[[4]]) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot)


###---### - Regressão Instrumental (Spread)
# Ajustes Iniciais
variaveis_var_novas <- c("logip", "logcpi", "gs1", "ebp", "mortg_spread_m", "cp3m_spread_m")
ff4_instrument <- na.trim(df_ins$ff4_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1990)
dados_var_filtrado <- dados_var_filtrado[, variaveis_var_novas, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1990, 1),
                   frequency = 12)
ff4_filtrado <- ff4_instrument[!is.na(ff4_instrument)]

# Gerando o VAR
var_bas_novo <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,          
  0.95,        
  0,           
  3,           
  0.1,         
  50,          
  ci_type = c("msw"),
  print_wald = TRUE,
  instrument_name = "monetary shock"
)  

# Graficos
sh.col <- "black"
names(sh.col) <- c("monetary shock")
pretty_names_novas <- c("IP", "CPI", "1Y Bond Yield", "EBP", "Mortgage Spread", "CP 3M Spread")
plots_novo <- pretty_irf(
  data = list(var_bas_novo$irfs),
  shock_names = "monetary shock",
  pretty_names = pretty_names_novas,
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos_novos <- c("Produção Industrial (logip)", 
                   "Inflação (logcpi)", 
                   "Taxa de Juros (gs1)", 
                   "Excesso de prêmio de título (ebp)",
                   "Spread de Hipoteca (mortg_spread_m)",
                   "Propagação de papel comercial (cp3m_spread_m)")
plots_list_novo <- plot(plots_novo)
for (i in 1:6) {
  plots_list_novo[[i]] <- plots_list_novo[[i]] + ggtitle(titulos_novos[i])
}
final_plot_novo <- (plots_list_novo[[1]] | plots_list_novo[[2]]) /
  (plots_list_novo[[3]] | plots_list_novo[[4]]) /
  (plots_list_novo[[5]] | plots_list_novo[[6]]) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot_novo)

# Residuos
modelo_var2 <- VAR(dados_var_ts, p = 12, type = "const") 
residuos2 <- residuals(modelo_var2)
par(mar = c(4, 4, 3, 2) + 0.1)  
par(mgp = c(2, 0.5, 0))       
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  if (i == 1) {
    plot(residuos2[, i], 
         main = paste("Resíduos -", colnames(residuos2)[i]),
         ylab = "Resíduos", 
         xlab = "Tempo", 
         type = "l",
         col = "#2E86AB",
         lwd = 1.5,
         cex.main = 0.9,
         cex.lab = 0.8,
         cex.axis = 0.8)
  } else {
    plot(residuos2[, i], 
         main = paste("Resíduos -", colnames(residuos2)[i]),
         ylab = "Resíduos", 
         xlab = "Tempo", 
         type = "l",
         col = "#2E86AB",
         lwd = 1.5,
         cex.main = 0.9,
         cex.lab = 0.8,
         cex.axis = 0.8)
  }
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(2, 3), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  plot(residuos2[, i], 
       main = paste("Resíduos -", colnames(residuos2)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos2)) {
  test <- tseries::adf.test(na.omit(residuos2[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos2)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_lb <- Box.test(residuos2[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos2)[i]]] <- teste_lb
  print(teste_lb)
}
cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var2, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_jb <- jarque.bera.test(residuos2[, i])
  jarque_bera_results[[colnames(residuos2)[i]]] <- teste_jb
  print(teste_jb)
}
cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var2)
print(normality_test)


###---### - Regressão Instrumental (FF)
# Ajustes Iniciais
variaveis_var_novas <- c("logip", "logcpi", "gs1", "ebp", "mortg_spread_m", "cp3m_spread_m", "ff")
ff4_instrument <- na.trim(df_ins$ff4_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1990)
dados_var_filtrado <- dados_var_filtrado[, variaveis_var_novas, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1990, 1),
                   frequency = 12)
ff4_filtrado <- ff4_instrument[!is.na(ff4_instrument)]

# Gerando o VAR 
var_bas_novo <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,          
  0.95,        
  0,           
  3,           
  0.1,         
  50,          
  ci_type = c("msw"),
  print_wald = TRUE,
  instrument_name = "monetary shock"
)  

# Graficos 
sh.col <- "black"
names(sh.col) <- c("monetary shock")
pretty_names_novas <- c("IP", "CPI", "1Y Bond Yield", "EBP", "Mortgage Spread", "CP 3M Spread", "Federal Funds Rate")
plots_novo <- pretty_irf(
  data = list(var_bas_novo$irfs),
  shock_names = "monetary shock",
  pretty_names = pretty_names_novas,
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos_novos <- c("Produção Industrial (logip)", 
                   "Inflação (logcpi)", 
                   "Taxa de Juros (gs1)", 
                   "Excesso de prêmio de título (ebp)",
                   "Spread de Hipoteca (mortg_spread_m)",
                   "Propagação de papel comercial (cp3m_spread_m)",
                   "Federal Funds Rate (ff)")
plots_list_novo <- plot(plots_novo)
for (i in 1:7) {
  plots_list_novo[[i]] <- plots_list_novo[[i]] + ggtitle(titulos_novos[i])
}
final_plot_novo <- (plots_list_novo[[1]] | plots_list_novo[[2]] | plots_list_novo[[3]]) /
  (plots_list_novo[[4]] | plots_list_novo[[5]] | plots_list_novo[[6]]) /
  (plots_list_novo[[7]] | plot_spacer() | plot_spacer()) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot_novo)

# Residuos 
modelo_var2 <- VAR(dados_var_ts, p = 12, type = "const") 
residuos2 <- residuals(modelo_var2)
par(mfrow = c(3, 3), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  plot(residuos2[, i], 
       main = paste("Resíduos -", colnames(residuos2)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos2)) {
  test <- tseries::adf.test(na.omit(residuos2[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos2)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_lb <- Box.test(residuos2[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos2)[i]]] <- teste_lb
  print(teste_lb)
}
cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var2, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_jb <- jarque.bera.test(residuos2[, i])
  jarque_bera_results[[colnames(residuos2)[i]]] <- teste_jb
  print(teste_jb)
}
cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var2)
print(normality_test)


###---### - Regressão Instrumental (gs2)
# Ajustes Iniciais
variaveis_var_novas <- c("logip", "logcpi", "gs1", "ebp", "mortg_spread_m", "cp3m_spread_m", "gs2")
ff4_instrument <- na.trim(df_ins$ff4_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1990)
dados_var_filtrado <- dados_var_filtrado[, variaveis_var_novas, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1990, 1),
                   frequency = 12)
ff4_filtrado <- ff4_instrument[!is.na(ff4_instrument)]

# Gerando o VAR 
var_bas_novo <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,          
  0.95,        
  0,           
  3,           
  0.1,         
  50,          
  ci_type = c("msw"),
  print_wald = TRUE,
  instrument_name = "monetary shock"
)  

# Graficos 
sh.col <- "black"
names(sh.col) <- c("monetary shock")
pretty_names_novas <- c("IP", "CPI", "1Y Bond Yield", "EBP", "Mortgage Spread", "CP 3M Spread", "2Y Bond Yield")
plots_novo <- pretty_irf(
  data = list(var_bas_novo$irfs),
  shock_names = "monetary shock",
  pretty_names = pretty_names_novas,
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos_novos <- c("Produção Industrial (logip)", 
                   "Inflação (logcpi)", 
                   "Taxa de Juros (gs1)", 
                   "Excesso de prêmio de título (ebp)",
                   "Spread de Hipoteca (mortg_spread_m)",
                   "Propagação de papel comercial (cp3m_spread_m)",
                   "2Y Bond Yield (gs2)")
plots_list_novo <- plot(plots_novo)
for (i in 1:7) {
  plots_list_novo[[i]] <- plots_list_novo[[i]] + ggtitle(titulos_novos[i])
}
final_plot_novo <- (plots_list_novo[[1]] | plots_list_novo[[2]] | plots_list_novo[[3]]) /
  (plots_list_novo[[4]] | plots_list_novo[[5]] | plots_list_novo[[6]]) /
  (plots_list_novo[[7]] | plot_spacer() | plot_spacer()) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot_novo)

# Residuos 
modelo_var2 <- VAR(dados_var_ts, p = 12, type = "const") 
residuos2 <- residuals(modelo_var2)
par(mfrow = c(3, 3), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  plot(residuos2[, i], 
       main = paste("Resíduos -", colnames(residuos2)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos2)) {
  test <- tseries::adf.test(na.omit(residuos2[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos2)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_lb <- Box.test(residuos2[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos2)[i]]] <- teste_lb
  print(teste_lb)
}
cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var2, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_jb <- jarque.bera.test(residuos2[, i])
  jarque_bera_results[[colnames(residuos2)[i]]] <- teste_jb
  print(teste_jb)
}
cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var2)
print(normality_test)


###---### - Regressão Instrumental (cm5yr)
# Ajustes Iniciais
variaveis_var_novas <- c("logip", "logcpi", "gs1", "ebp", "mortg_spread_m", "cp3m_spread_m", "cm5yr")
ff4_instrument <- na.trim(df_ins$ff4_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1990)
dados_var_filtrado <- dados_var_filtrado[, variaveis_var_novas, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1990, 1),
                   frequency = 12)
ff4_filtrado <- ff4_instrument[!is.na(ff4_instrument)]

# Gerando o VAR 
var_bas_novo <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,          
  0.95,        
  0,           
  3,           
  0.1,         
  50,          
  ci_type = c("msw"),
  print_wald = TRUE,
  instrument_name = "monetary shock"
)  

# Graficos 
sh.col <- "black"
names(sh.col) <- c("monetary shock")
pretty_names_novas <- c("IP", "CPI", "1Y Bond Yield", "EBP", "Mortgage Spread", "CP 3M Spread", "5Y Bond Yield")
plots_novo <- pretty_irf(
  data = list(var_bas_novo$irfs),
  shock_names = "monetary shock",
  pretty_names = pretty_names_novas,
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos_novos <- c("Produção Industrial (logip)", 
                   "Inflação (logcpi)", 
                   "Taxa de Juros (gs1)", 
                   "Excesso de prêmio de título (ebp)",
                   "Spread de Hipoteca (mortg_spread_m)",
                   "Propagação de papel comercial (cp3m_spread_m)",
                   "5Y Bond Yield (cm5yr)")
plots_list_novo <- plot(plots_novo)
for (i in 1:7) {
  plots_list_novo[[i]] <- plots_list_novo[[i]] + ggtitle(titulos_novos[i])
}
final_plot_novo <- (plots_list_novo[[1]] | plots_list_novo[[2]] | plots_list_novo[[3]]) /
  (plots_list_novo[[4]] | plots_list_novo[[5]] | plots_list_novo[[6]]) /
  (plots_list_novo[[7]] | plot_spacer() | plot_spacer()) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot_novo)

# Residuos 
modelo_var2 <- VAR(dados_var_ts, p = 12, type = "const") 
residuos2 <- residuals(modelo_var2)
par(mfrow = c(3, 3), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  plot(residuos2[, i], 
       main = paste("Resíduos -", colnames(residuos2)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos2)) {
  test <- tseries::adf.test(na.omit(residuos2[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos2)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_lb <- Box.test(residuos2[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos2)[i]]] <- teste_lb
  print(teste_lb)
}
cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var2, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_jb <- jarque.bera.test(residuos2[, i])
  jarque_bera_results[[colnames(residuos2)[i]]] <- teste_jb
  print(teste_jb)
}
cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var2)
print(normality_test)


###---### - Regressão Instrumental (cm10yr)
# Ajustes Iniciais
variaveis_var_novas <- c("logip", "logcpi", "gs1", "ebp", "mortg_spread_m", "cp3m_spread_m", "cm10yr")
ff4_instrument <- na.trim(df_ins$ff4_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1990)
dados_var_filtrado <- dados_var_filtrado[, variaveis_var_novas, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1990, 1),
                   frequency = 12)
ff4_filtrado <- ff4_instrument[!is.na(ff4_instrument)]

# Gerando o VAR 
var_bas_novo <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,          
  0.95,        
  0,           
  3,           
  0.1,         
  50,          
  ci_type = c("msw"),
  print_wald = TRUE,
  instrument_name = "monetary shock"
)  

# Graficos 
sh.col <- "black"
names(sh.col) <- c("monetary shock")
pretty_names_novas <- c("IP", "CPI", "1Y Bond Yield", "EBP", "Mortgage Spread", "CP 3M Spread", "10Y Bond Yield")
plots_novo <- pretty_irf(
  data = list(var_bas_novo$irfs),
  shock_names = "monetary shock",
  pretty_names = pretty_names_novas,
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos_novos <- c("Produção Industrial (logip)", 
                   "Inflação (logcpi)", 
                   "Taxa de Juros (gs1)", 
                   "Excesso de prêmio de título (ebp)",
                   "Spread de Hipoteca (mortg_spread_m)",
                   "Propagação de papel comercial (cp3m_spread_m)",
                   "10Y Bond Yield (cm10yr)")
plots_list_novo <- plot(plots_novo)
for (i in 1:7) {
  plots_list_novo[[i]] <- plots_list_novo[[i]] + ggtitle(titulos_novos[i])
}
final_plot_novo <- (plots_list_novo[[1]] | plots_list_novo[[2]] | plots_list_novo[[3]]) /
  (plots_list_novo[[4]] | plots_list_novo[[5]] | plots_list_novo[[6]]) /
  (plots_list_novo[[7]] | plot_spacer() | plot_spacer()) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot_novo)

# Residuos 
modelo_var2 <- VAR(dados_var_ts, p = 12, type = "const") 
residuos2 <- residuals(modelo_var2)
par(mfrow = c(3, 3), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  plot(residuos2[, i], 
       main = paste("Resíduos -", colnames(residuos2)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos2)) {
  test <- tseries::adf.test(na.omit(residuos2[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos2)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_lb <- Box.test(residuos2[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos2)[i]]] <- teste_lb
  print(teste_lb)
}
cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var2, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_jb <- jarque.bera.test(residuos2[, i])
  jarque_bera_results[[colnames(residuos2)[i]]] <- teste_jb
  print(teste_jb)
}
cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var2)
print(normality_test)

###---### - Regressão Instrumental (cm5f5)
# Ajustes Iniciais
variaveis_var_novas <- c("logip", "logcpi", "gs1", "ebp", "mortg_spread_m", "cp3m_spread_m", "cm5f5")
ff4_instrument <- na.trim(df_ins$ff4_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1990)
dados_var_filtrado <- dados_var_filtrado[, variaveis_var_novas, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1990, 1),
                   frequency = 12)
ff4_filtrado <- ff4_instrument[!is.na(ff4_instrument)]

# Gerando o VAR 
var_bas_novo <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,          
  0.95,        
  0,           
  3,           
  0.1,         
  50,          
  ci_type = c("msw"),
  print_wald = TRUE,
  instrument_name = "monetary shock"
)  

# Graficos 
sh.col <- "black"
names(sh.col) <- c("monetary shock")
pretty_names_novas <- c("IP", "CPI", "1Y Bond Yield", "EBP", "Mortgage Spread", "CP 3M Spread", "Taxa de juros futura de 5 anos para títulos de 5 a 10 anos")
plots_novo <- pretty_irf(
  data = list(var_bas_novo$irfs),
  shock_names = "monetary shock",
  pretty_names = pretty_names_novas,
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos_novos <- c("Produção Industrial (logip)", 
                   "Inflação (logcpi)", 
                   "Taxa de Juros (gs1)", 
                   "Excesso de prêmio de título (ebp)",
                   "Spread de Hipoteca (mortg_spread_m)",
                   "Propagação de papel comercial (cp3m_spread_m)",
                   "Taxa de juros futura de 5 anos para títulos de 5 a 10 anos (cm5f5)")
plots_list_novo <- plot(plots_novo)
for (i in 1:7) {
  plots_list_novo[[i]] <- plots_list_novo[[i]] + ggtitle(titulos_novos[i])
}
final_plot_novo <- (plots_list_novo[[1]] | plots_list_novo[[2]] | plots_list_novo[[3]]) /
  (plots_list_novo[[4]] | plots_list_novo[[5]] | plots_list_novo[[6]]) /
  (plots_list_novo[[7]] | plot_spacer() | plot_spacer()) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot_novo)

# Residuos 
modelo_var2 <- VAR(dados_var_ts, p = 12, type = "const") 
residuos2 <- residuals(modelo_var2)
par(mfrow = c(3, 3), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  plot(residuos2[, i], 
       main = paste("Resíduos -", colnames(residuos2)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos2)) {
  test <- tseries::adf.test(na.omit(residuos2[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos2)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_lb <- Box.test(residuos2[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos2)[i]]] <- teste_lb
  print(teste_lb)
}
cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var2, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_jb <- jarque.bera.test(residuos2[, i])
  jarque_bera_results[[colnames(residuos2)[i]]] <- teste_jb
  print(teste_jb)
}
cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var2)
print(normality_test)


###---### - Regressão Instrumental (Foward Guidance)
# Ajustes Iniciais
variaveis_var_novas <- c("logip", "logcpi", "ff", "ebp", "mortg_spread_m", "cp3m_spread_m")
ff4_instrument <- na.trim(df_ins$ff1_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1988 & (year(dates) > 1988 | month(dates) >= 11))
dados_var_filtrado <- dados_var_filtrado[, variaveis_var_novas, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1988, 11),
                   frequency = 12)
ff4_filtrado <- ff4_instrument[!is.na(ff4_instrument)]

# Gerando o VAR
var_bas_novo <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,          
  0.95,        
  0,           
  3,           
  0.1,         
  50,          
  ci_type = c("msw"),
  print_wald = TRUE,
  instrument_name = "monetary shock"
)  

# Graficos
sh.col <- "black"
names(sh.col) <- c("monetary shock")
pretty_names_novas <- c("IP", "CPI", "Federal Funds Rate", "EBP", "Mortgage Spread", "CP 3M Spread")
plots_novo <- pretty_irf(
  data = list(var_bas_novo$irfs),
  shock_names = "monetary shock",
  pretty_names = pretty_names_novas,
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos_novos <- c("Produção Industrial (logip)", 
                   "Inflação (logcpi)", 
                   "Federal Funds Rate (ff)", 
                   "Excesso de prêmio de título (ebp)",
                   "Spread de Hipoteca (mortg_spread_m)",
                   "Propagação de papel comercial (cp3m_spread_m)")
plots_list_novo <- plot(plots_novo)
for (i in 1:6) {
  plots_list_novo[[i]] <- plots_list_novo[[i]] + ggtitle(titulos_novos[i])
}
final_plot_novo <- (plots_list_novo[[1]] | plots_list_novo[[2]]) /
  (plots_list_novo[[3]] | plots_list_novo[[4]]) /
  (plots_list_novo[[5]] | plots_list_novo[[6]]) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot_novo)

# Residuos
modelo_var2 <- VAR(dados_var_ts, p = 12, type = "const") 
residuos2 <- residuals(modelo_var2)
par(mar = c(4, 4, 3, 2) + 0.1)  
par(mgp = c(2, 0.5, 0))       
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  if (i == 1) {
    plot(residuos2[, i], 
         main = paste("Resíduos -", colnames(residuos2)[i]),
         ylab = "Resíduos", 
         xlab = "Tempo", 
         type = "l",
         col = "#2E86AB",
         lwd = 1.5,
         cex.main = 0.9,
         cex.lab = 0.8,
         cex.axis = 0.8)
  } else {
    plot(residuos2[, i], 
         main = paste("Resíduos -", colnames(residuos2)[i]),
         ylab = "Resíduos", 
         xlab = "Tempo", 
         type = "l",
         col = "#2E86AB",
         lwd = 1.5,
         cex.main = 0.9,
         cex.lab = 0.8,
         cex.axis = 0.8)
  }
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(2, 3), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  plot(residuos2[, i], 
       main = paste("Resíduos -", colnames(residuos2)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos2)) {
  test <- tseries::adf.test(na.omit(residuos2[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos2)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_lb <- Box.test(residuos2[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos2)[i]]] <- teste_lb
  print(teste_lb)
}
cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var2, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_jb <- jarque.bera.test(residuos2[, i])
  jarque_bera_results[[colnames(residuos2)[i]]] <- teste_jb
  print(teste_jb)
}
cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var2)
print(normality_test)


###---### - Regressão Instrumental (Parando antes da crise em 2008)
# Ajustes Iniciais
variaveis_var_novas <- c("logip", "logcpi", "gs1", "ebp", "mortg_spread_m", "cp3m_spread_m")
ff4_instrument <- na.trim(df_ins$ff4_tc)
dados_var_instrumental <- as.data.frame(df_var)
dados_var_filtrado <- dados_var_instrumental %>%
  filter(year(dates) >= 1990 & dates <= as.Date("2008-06-30"))
dados_var_filtrado <- dados_var_filtrado[, variaveis_var_novas, drop = FALSE]
dados_var_ts <- ts(dados_var_filtrado,
                   start = c(1990, 1),
                   frequency = 12)
df_ins_filtrado <- df_ins %>%
  filter(dates <= as.Date("2008-06-30"))
ff4_filtrado <- na.trim(df_ins_filtrado$ff4_tc)
ff4_filtrado <- ff4_filtrado[!is.na(ff4_filtrado)]

# Gerando o VAR
var_bas_novo <- SVARIV(
  dados_var_ts,
  ff4_filtrado,
  12,          
  0.95,        
  0,           
  3,           
  0.1,         
  50,          
  ci_type = c("msw"),
  print_wald = TRUE,
  instrument_name = "monetary shock"
)  

# Graficos
sh.col <- "black"
names(sh.col) <- c("monetary shock")
pretty_names_novas <- c("IP", "CPI", "1Y Bond Yield", "EBP", "Mortgage Spread", "CP 3M Spread")
plots_novo <- pretty_irf(
  data = list(var_bas_novo$irfs),
  shock_names = "monetary shock",
  pretty_names = pretty_names_novas,
  cum = FALSE,
  confidence_type = "msw",
  manual_color = sh.col,
  legend = FALSE,
  title = NULL,  
  same_scale = FALSE,
  shock_sign = "positive"
)
titulos_novos <- c("Produção Industrial (logip)", 
                   "Inflação (logcpi)", 
                   "Taxa de Juros (gs1)", 
                   "Excesso de prêmio de título (ebp)",
                   "Spread de Hipoteca (mortg_spread_m)",
                   "Propagação de papel comercial (cp3m_spread_m)")
plots_list_novo <- plot(plots_novo)
for (i in 1:6) {
  plots_list_novo[[i]] <- plots_list_novo[[i]] + ggtitle(titulos_novos[i])
}
final_plot_novo <- (plots_list_novo[[1]] | plots_list_novo[[2]]) /
  (plots_list_novo[[3]] | plots_list_novo[[4]]) /
  (plots_list_novo[[5]] | plots_list_novo[[6]]) &
  theme(
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    strip.text = element_text(size = 11, face = "bold", color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(size = 12, face = "bold", hjust = 0.5)
  ) &
  xlab("Horizonte (meses)") & 
  ylab("Resposta")
print(final_plot_novo)

# Residuos
modelo_var2 <- VAR(dados_var_ts, p = 12, type = "const") 
residuos2 <- residuals(modelo_var2)
par(mar = c(4, 4, 3, 2) + 0.1)  
par(mgp = c(2, 0.5, 0))       
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  if (i == 1) {
    plot(residuos2[, i], 
         main = paste("Resíduos -", colnames(residuos2)[i]),
         ylab = "Resíduos", 
         xlab = "Tempo", 
         type = "l",
         col = "#2E86AB",
         lwd = 1.5,
         cex.main = 0.9,
         cex.lab = 0.8,
         cex.axis = 0.8)
  } else {
    plot(residuos2[, i], 
         main = paste("Resíduos -", colnames(residuos2)[i]),
         ylab = "Resíduos", 
         xlab = "Tempo", 
         type = "l",
         col = "#2E86AB",
         lwd = 1.5,
         cex.main = 0.9,
         cex.lab = 0.8,
         cex.axis = 0.8)
  }
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(2, 3), mar = c(4, 4, 3, 2) + 0.1, mgp = c(2, 0.5, 0))
cat("ANÁLISE VISUAL DOS RESÍDUOS DO VAR\n")
cat("=", strrep("=", 40), "\n\n")
for(i in 1:ncol(residuos2)) {
  plot(residuos2[, i], 
       main = paste("Resíduos -", colnames(residuos2)[i]),
       ylab = "Resíduos", 
       xlab = "Tempo", 
       type = "l",
       col = "#2E86AB",
       lwd = 1.5,
       cex.main = 0.9,
       cex.lab = 0.8,
       cex.axis = 0.8)
  abline(h = 0, col = "#E63946", lwd = 2, lty = 2)
  grid()
}
par(mfrow = c(1, 1))
cat("\nTeste de Estacionariedade nos Resíduos (ADF):\n")
cat("=", strrep("=", 50), "\n")
resultados_adf <- data.frame()
for(i in 1:ncol(residuos2)) {
  test <- tseries::adf.test(na.omit(residuos2[, i]))
  resultados_adf <- rbind(resultados_adf,
                          data.frame(Variável = colnames(residuos2)[i],
                                     ADF_Statistic = round(test$statistic, 4),
                                     P_Value = round(test$p.value, 4)))
}
print(resultados_adf, row.names = FALSE)
cat("TESTES LJUNG-BOX PARA AUTOCORRELAÇÃO DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
ljung_box_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_lb <- Box.test(residuos2[, i], lag = 20, type = "Ljung-Box")
  ljung_box_results[[colnames(residuos2)[i]]] <- teste_lb
  print(teste_lb)
}
cat("\n\nTeste de Autocorrelação Serial (Ljung-Box):\n")
cat("=", strrep("=", 50), "\n")
serial_test <- serial.test(modelo_var2, lags.pt = 12, type = "PT.asymptotic")
print(serial_test)
cat("TESTES JARQUE-BERA PARA NORMALIDADE DOS RESÍDUOS\n")
cat("=", strrep("=", 55), "\n\n")
jarque_bera_results <- list()
for(i in 1:ncol(residuos2)) {
  cat("Variável:", colnames(residuos2)[i], "\n")
  teste_jb <- jarque.bera.test(residuos2[, i])
  jarque_bera_results[[colnames(residuos2)[i]]] <- teste_jb
  print(teste_jb)
}
cat("\n\nTeste de Normalidade (Jarque-Bera):\n")
cat("=", strrep("=", 40), "\n")
normality_test <- normality.test(modelo_var2)
print(normality_test)
