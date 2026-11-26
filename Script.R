# =============================================================================
# Estrutura etária e uso mensal do Pix nos municípios brasileiros
# Código de reprodução da versão integral
# Versão corrigida (25/11/2026): referências às seções do documento v5
# (2.1 Dados; 2.2 Modelo empírico; 2.3 Resultados), numeração dos passos
# sem saltos e figuras no mesmo estilo das do documento.
# Atualização para a v7 (25/11/2026): Tabela 1 com mediana, mínimo e máximo
# (passo 2).
# Atualização para a v9 (25/11/2026): só métodos do curso. Saíram o HC3 e a
# amostra sem DF (passo 25) e o painel de alavancagem e distância de Cook da
# Figura 4 (passo 24); o VIF (passo 23) e o agrupamento por UF ficam.
# Atualização para a v11 (25/11/2026): tabelas fundidas. A Tabela 6 reúne
# HC1 (passo 12), EP e p por UF, agora com o intercepto (passo 20), e VIF
# (passo 23). A Tabela 9 é o Wald (passo 21) e a Tabela 10 junta as antigas
# 12 e 13 (passos 25 e 26). Os números não mudaram.
# Atualização para a v12 (25/11/2026): a Figura 3 (perfis), que repetia a
# Tabela 7, saiu; o passo 16 passou a calcular a inclinação em cada município
# (distribuição, capitais, troca de sinal) e o passo 19.6, os municípios de
# exemplo da Tabela 8. A figura de resíduos virou a Figura 3.
# Atualização para a v13 (25/11/2026): Tabela 7 sem estrelas; o texto sobre
# beta6 usa o coeficiente de Z ao longo da Tabela 5 (passo 11.1); a nota da
# Tabela 10 traz o F conjunto CR1 dos três cenários (passo 26). Os números
# não mudaram.
#
# Mapa documento -> script
#   Tabela 1 -> 2   | Tabela 2 -> 6   | Tabela 3 -> 7   | Tabela 4 -> 8
#   Tabela 5 -> 10  | Tabela 6 -> 12, 20 e 23 | Tabela 7 -> 15 | Tabela 8 -> 19
#   Tabela 9 -> 21  | Tabela 10 -> 25 e 26     | Figura 1 -> 4   | Figura 2 -> 5
#   Figura 3 -> 24  | Texto após a Tabela 8 -> 16 e 19.6
#   Equação (1) -> 10 | Equação (2) -> 9 | Equação (3) -> 14
# Os Quadros 1, 2 e 3 são textuais (fontes, interpretação dos parâmetros e
# declaração de IA) e não saem do R.
# Dois números da seção 2.1.1 não saem desta base, que já vem consolidada:
# os nomes dos 2 municípios ausentes (Campo Grande e Januário Cicco, RN) e
# os 72.740 pagadores PF sem município (linha N/D do BCB, 0,077%).
# Caio Mincis Stuhlberger e Fernando Lemos Nunes dos Santos
# =============================================================================


# 0 - Pacotes

library(AER)   # carrega também car, lmtest e sandwich


# 1 - Leitura e validação da base (seção 2.1.1)

# 1.1 Leitura da base consolidada (BCB + Censo 2022)
# Coloque o CSV na pasta de trabalho do R; se não estiver lá, o R abre a janela
# para escolher o arquivo.
arquivo <- "Base_de_dados.csv"
if (!file.exists(arquivo)) arquivo <- file.choose()
base <- read.csv(arquivo, fileEncoding = "UTF-8")

nrow(base)   
ncol(base)   

# 1.2 Municípios ausentes da base
# 5.570 municípios; a diferença é o número de ausentes.
5570 - nrow(base)   

# 1.3 Construção das variáveis principais a partir das contagens
#   Y = 100 x pagadores PF / população total
#   X = 100 x população de 60+ / população total
#   Z = 100 x população de 0 a 17 / população total
base$Y_calc <- 100 * base$QT_PES_PagadorPF / base$pop_total
base$X_calc <- 100 * base$pop_60mais       / base$pop_total
base$Z_calc <- 100 * base$pop_0_17         / base$pop_total

# Conferência: as variáveis construídas são iguais às da base
all.equal(base$Y_calc, base$Y)
all.equal(base$X_calc, base$X)
all.equal(base$Z_calc, base$Z)

# E (taxa de alfabetização dos 60+) já vem calculada na base, na coluna
# alfab_60mais; este script não a constrói (seção 2.1.1). U (% urbano) vem do
# IBGE (SIDRA 9923) sem transformação.
all.equal(base$E, base$alfab_60mais)
all.equal(base$Urb, base$pct_urbana)

# 1.4 Validações da base
anyDuplicated(base$cod_ibge)                 
sum(is.na(base))                             
all(base$pop_total > 0)                      
all(base$renda_pc > 0)                       
all(base$X + base$Z <= 100)                  

# 1.5 Validação de Y: o numerador vem do endereço no cadastro bancário e o
# denominador, da população residente do Censo. Um Y acima de 100 não é
# impossível nos dados, mas indica que, naquele município, Y deixa de medir
# o que devia. Por isso o município sai da amostra principal.
base[base$Y > 100, c("municipio", "Y")]      

# A coluna 'amostra' marca exatamente esse caso (amostra = 0)
table(base$amostra)
all((base$Y > 100) == (base$amostra == 0))   

# 1.6 Amostra principal: 5.567 municípios
dados <- subset(base, amostra == 1)
nrow(dados)


# 2 - Tabela 1: medidas de posição e dispersão (seção 2.1.2)
# Estatísticas sem pesos: cada município conta uma vez.
# var() e sd() usam divisor N - 1 (variância amostral).
# N = 5.567 para todas as variáveis; no documento ele aparece no título.

variaveis <- c("Y", "X", "Z", "E", "renda_pc", "Urb")

tabela1 <- data.frame(
  N             = sapply(dados[variaveis], length),
  Media         = sapply(dados[variaveis], mean),
  Mediana       = sapply(dados[variaveis], median),
  Minimo        = sapply(dados[variaveis], min),
  Maximo        = sapply(dados[variaveis], max),
  Variancia     = sapply(dados[variaveis], var),
  Desvio_padrao = sapply(dados[variaveis], sd)
)
round(tabela1, 2)


# 3 - Mínimo, percentis e máximo (Tabela 1 e texto da seção 2.1.2)
# Mínimo, mediana e máximo conferem com o passo 2; faixas de X e E e mediana
# da renda são citadas no texto; os P10, P50 e P90 de E e da renda são os
# perfis da Tabela 7.
# quantile() com probabilidade 0 dá o mínimo e com 1 dá o máximo.

percentis <- t(sapply(dados[variaveis], quantile, probs = c(0, 0.10, 0.50, 0.90, 1)))
colnames(percentis) <- c("Minimo", "P10", "Mediana", "P90", "Maximo")
round(percentis, 2)


# 4 - Figura 1: histogramas (seção 2.1.2)
# Quatro histogramas com 40 classes de largura igual, do mínimo ao máximo,
# e uma linha tracejada na média de cada variável.

azul    <- "#1F4E5F"
laranja <- "#B5472B"

# Estilo das figuras do documento: fonte serifada, sem caixa em volta do
# gráfico e vírgula decimal
estilo <- function() par(family = "serif", bty = "l", las = 1)
virgula <- function(v, d) formatC(v, format = "f", digits = d, decimal.mark = ",")

histograma <- function(valores, titulo, eixo_x) {
  classes <- seq(min(valores), max(valores), length.out = 41)   
  hist(valores, breaks = classes, right = FALSE,
       col = azul, border = "white",
       main = titulo, xlab = eixo_x, ylab = "Municípios")
  abline(v = mean(valores), col = laranja, lty = 2, lwd = 2)    
}

png("figura_1_distribuicoes.png", width = 1800, height = 1350, res = 200)
par(mfrow = c(2, 2)); estilo()
histograma(dados$Y,        "Uso mensal do Pix",           "Uso mensal do Pix (pagadores PF / população, %)")
histograma(dados$X,        "Participação de idosos",      "População de 60 anos ou mais (%)")
histograma(dados$E,        "Alfabetização entre idosos",  "Pessoas de 60+ alfabetizadas (%)")
histograma(dados$renda_pc, "Renda domiciliar per capita", "Renda domiciliar per capita (R$)")
par(mfrow = c(1, 1))
dev.off()


# 5 - Figura 2: Y por região e associações brutas (seção 2.1.2)

# 5.1 Regiões em ordem geográfica, com nomes
dados$regiao_nome <- factor(dados$regiao,
                            levels = c("NO", "NE", "CO", "SE", "SU"),
                            labels = c("Norte", "Nordeste", "Centro-Oeste", "Sudeste", "Sul"))

# 5.2 Dispersão de Y contra uma variável, com reta de MQO sem controles
# e a correlação (r) no canto
# Com log_x = TRUE, o eixo x fica em escala log com rótulos em R$, a reta é
# ajustada em log(x) e r é a correlação com o log (como no painel (c)).
dispersao <- function(x, titulo, eixo_x, eixo_y = "", log_x = FALSE) {
  plot(x, dados$Y, pch = 16, cex = 0.38, col = adjustcolor(azul, alpha.f = 0.29),
       ylim = range(dados$Y), main = titulo, xlab = eixo_x, ylab = eixo_y,
       log = if (log_x) "x" else "", xaxt = if (log_x) "n" else "s")
  xr <- if (log_x) log(x) else x
  if (log_x) {
    marcas <- c(500, 1000, 2000, 4000)
    axis(1, at = marcas, labels = formatC(marcas, format = "d", big.mark = ".", decimal.mark = ","))
    reta <- coef(lm(dados$Y ~ xr))
    curve(reta[1] + reta[2] * log(x), add = TRUE, col = laranja, lwd = 2.4)
  } else {
    abline(lm(dados$Y ~ xr), col = laranja, lwd = 2.4)
  }
  legend("topleft", legend = paste("corr. =", virgula(cor(xr, dados$Y), 3)), bty = "n")
}

# 5.3 Figura 2: boxplot na linha de cima e três dispersões embaixo
png("figura_2_regioes_e_associacoes.png", width = 1800, height = 1650, res = 200)
layout(rbind(c(1, 1, 1), c(2, 3, 4))); estilo()
boxplot(Y ~ regiao_nome, data = dados, col = "#CFDDE2", border = azul,
        medcol = laranja, whisklty = 1, outpch = 16, outcex = 0.5, outcol = "gray60",
        main = "Uso mensal do Pix por Grande Região", xlab = "", ylab = "Uso mensal do Pix (%)")
dispersao(dados$X,           "(a) Idosos",       "Pessoas de 60+ (%)", "Uso mensal do Pix (%)")
dispersao(dados$E,           "(b) Alfabetização", "Alfabetização dos 60+ (%)")
dispersao(dados$renda_pc,    "(c) Renda",       "Renda per capita (R$, escala log)", log_x = TRUE)
layout(1)
dev.off()

# 5.4 Inclinação bruta de X (texto da seção 2.1.2): Y sobre X, sem controles,
# com erro-padrão robusto HC1
modelo_bruto <- lm(Y ~ X, data = dados)
coeftest(modelo_bruto, vcov. = vcovHC, type = "HC1")   


# 6 - Tabela 2: correlações (seção 2.1.2)
# A renda entra em log, como no modelo. No trabalho a coluna se chama r
# (log da renda centrado), mas centralizar não altera correlações.

variaveis_cor <- data.frame(Y = dados$Y,
                            X = dados$X,
                            Z = dados$Z,
                            E = dados$E,
                            r = log(dados$renda_pc),
                            U = dados$Urb)
tabela2 <- cor(variaveis_cor)
round(tabela2, 3)


# 7 - Tabela 3: médias por Grande Região (seção 2.1.2)

# Médias entre municípios, sem ponderar pela população: renda_pc é a renda
# do município médio da região, não a renda per capita da região.
n_regiao <- aggregate(Y ~ regiao_nome, data = dados, FUN = length)   
names(n_regiao)[2] <- "N"
medias_regiao <- aggregate(cbind(Y, X, E, renda_pc, Urb) ~ regiao_nome, data = dados, FUN = mean)
tabela3 <- merge(n_regiao, medias_regiao, by = "regiao_nome")
tabela3 <- tabela3[order(as.character(tabela3$regiao_nome)), ]       
print(tabela3, digits = 4, row.names = FALSE)


# 8 - Tabela 4: médias por quartil da participação de idosos (seção 2.1.2)
# Os quartis de X são calculados na amostra principal (dados).

cortes_X <- quantile(dados$X, probs = c(0, 0.25, 0.50, 0.75, 1))
dados$quartil_X <- cut(dados$X, breaks = cortes_X,
                       include.lowest = TRUE,          
                       labels = c("Q1", "Q2", "Q3", "Q4"))
table(dados$quartil_X)                                 

tabela4 <- aggregate(cbind(X, Y, Z, E, renda_pc) ~ quartil_X, data = dados, FUN = mean)
tabela4$N <- as.vector(table(dados$quartil_X))
tabela4 <- tabela4[, c("quartil_X", "N", "X", "Y", "Z", "E", "renda_pc")]
print(tabela4, digits = 4, row.names = FALSE)


# 9 - Variáveis do modelo: log, centralização, interações e UF (equação (2), seções 2.2.1 e 2.2.2)

# 9.1 Logaritmo natural da renda
dados$ln_renda <- log(dados$renda_pc)

# 9.2 Médias de referência, calculadas na amostra principal e guardadas
# (os cenários de sensibilidade usam essas mesmas referências)
media_X        <- mean(dados$X)          
media_E        <- mean(dados$E)          
media_ln_renda <- mean(dados$ln_renda)
exp(media_ln_renda)                      

# 9.3 Variáveis centralizadas (letra minúscula = variável centralizada)
dados$x <- dados$X        - media_X
dados$e <- dados$E        - media_E
dados$r <- dados$ln_renda - media_ln_renda
round(c(mean(dados$x), mean(dados$e), mean(dados$r)), 10)   

# 9.4 Interações: produto das variáveis já centralizadas
dados$x_e <- dados$x * dados$e
dados$x_r <- dados$x * dados$r

# 9.5 UF como fator, com São Paulo como referência
dados$uf_f <- relevel(factor(dados$sigla_uf), ref = "SP")
levels(dados$uf_f)[1]                    

# 9.6 Municípios por UF: são os 27 grupos dos erros agrupados (seção 2.2.2)
municipios_uf <- table(dados$uf_f)
length(municipios_uf)                    
range(municipios_uf)                     


# 10 - Tabela 5: especificações progressivas (seção 2.3.1)
# Oito modelos, cada um acrescentando um termo ao anterior. Todos usam os
# mesmos 5.567 municípios. O último é o modelo completo da equação (1).

modelos <- list(
  "Apenas X"                 = lm(Y ~ x,                                      data = dados),
  "+ Menores de 18 anos"     = lm(Y ~ x + Z,                                  data = dados),
  "+ Alfabetização"          = lm(Y ~ x + Z + e,                              data = dados),
  "+ Log da renda"           = lm(Y ~ x + Z + e + r,                          data = dados),
  "+ Urbanização"            = lm(Y ~ x + Z + e + r + Urb,                    data = dados),
  "+ Efeitos fixos de UF"    = lm(Y ~ x + Z + e + r + Urb + uf_f,             data = dados),
  "+ Idosos x alfabetização" = lm(Y ~ x + Z + e + r + Urb + uf_f + x_e,       data = dados),
  "+ Idosos x log da renda"  = lm(Y ~ x + Z + e + r + Urb + uf_f + x_e + x_r, data = dados)
)
modelo_completo <- modelos[[8]]
length(coef(modelo_completo))   

# Para cada modelo: coeficiente de x (beta1), erro-padrão HC1, p-valor,
# IC de 95% (HC1) e R² ajustado.
linha_tabela5 <- function(modelo) {
  vcov_hc1 <- vcovHC(modelo, type = "HC1")
  teste    <- coeftest(modelo, vcov. = vcov_hc1)
  ic       <- coefci(modelo, parm = "x", vcov. = vcov_hc1)
  c(beta1    = teste["x", "Estimate"],
    ep_HC1   = teste["x", "Std. Error"],
    p_valor  = teste["x", "Pr(>|t|)"],
    ic_inf   = ic[1],
    ic_sup   = ic[2],
    r2_ajust = summary(modelo)$adj.r.squared)
}
tabela5 <- t(sapply(modelos, linha_tabela5))
round(tabela5, 3)


# 11 - Decomposição da mudança de beta1 quando Z entra (texto da seção 2.3.1)
# Álgebra do MQO: inclinação bruta = inclinação com Z + (coef. de Z) x delta,
# em que delta é a inclinação da regressão auxiliar de Z sobre x.

beta_bruto <- unname(coef(modelos[[1]])["x"])          
beta_com_Z <- unname(coef(modelos[[2]])["x"])          
coef_Z     <- unname(coef(modelos[[2]])["Z"])          
delta      <- unname(coef(lm(Z ~ x, data = dados))["x"])   
parcela    <- coef_Z * delta                           

round(c(bruta = beta_bruto, com_Z = beta_com_Z, coef_Z = coef_Z,
        delta = delta, parcela = parcela), 3)
all.equal(beta_bruto, beta_com_Z + parcela)            

# 11.1 Coeficiente de Z ao longo das especificações (texto da seção 2.3.1,
# parágrafo sobre beta6): -1,632 só com X e Z, -0,204 com efeitos fixos de UF,
# perto de zero quando entram as interações (0,018 no modelo completo)
round(sapply(modelos[-1], function(m) coef(m)[["Z"]]), 3)


# 12 - Tabela 6: coeficientes substantivos do modelo completo (seção 2.3.1)
# Estimativa, erro-padrão HC1 e p dos termos beta0 a beta7 (o t não entra na
# tabela). As colunas EP UF e p UF saem do passo 20, e a coluna VIF, do passo 23.
# As 26 dummies de UF não aparecem no documento; o passo 28 lista os 34
# coeficientes só para conferência.

vcov_hc1_completo <- vcovHC(modelo_completo, type = "HC1")
teste_completo    <- coeftest(modelo_completo, vcov. = vcov_hc1_completo)

termos_tabela6 <- c("(Intercept)", "x", "e", "r", "x_e", "x_r", "Z", "Urb")   
round(teste_completo[termos_tabela6, ], 4)

# Nota da tabela: N, K, graus de liberdade, R², R² ajustado e RMSE
c(N        = nobs(modelo_completo),
  K        = length(coef(modelo_completo)),
  gl       = df.residual(modelo_completo),
  R2       = summary(modelo_completo)$r.squared,
  R2_ajust = summary(modelo_completo)$adj.r.squared,
  RMSE     = sqrt(mean(residuals(modelo_completo)^2)))   


# 13 - Leitura dos efeitos principais em mudanças realistas (texto da seção 2.3.1)
# Efeitos sobre Y (em p.p.), com a participação de idosos na média.

b <- coef(modelo_completo)
round(c(alfabetizacao_10pp = 10 * b[["e"]],            
        renda_10pct        = log(1.10) * b[["r"]],     
        urbanizacao_10pp   = 10 * b[["Urb"]]), 3)      


# 14 - Efeito marginal de X: equação (3) (seção 2.3.2)
# dY/dX = beta1 + beta4 * e + beta5 * r. Não depende de X; depende do perfil
# de alfabetização (e) e de renda (r), ambos na escala centralizada.

# 14.1 Coeficientes da equação (3)
round(coef(modelo_completo)[c("x", "x_e", "x_r")], 5)   

# 14.2 Matrizes de variância do modelo completo: HC1 e agrupada por UF
# (o agrupado usa 26 graus de liberdade = 27 UFs - 1, como dito na seção 2.2.2)
vcov_uf_completo <- vcovCL(modelo_completo, cluster = ~ sigla_uf, type = "HC1")
gl_hc1 <- df.residual(modelo_completo)    
gl_uf  <- length(municipios_uf) - 1       

# 14.3 Efeito marginal num perfil, com erro-padrão, IC de 95% e p-valor.
# O perfil é dado na escala original (E em %, renda em R$) e convertido para a
# escala centralizada com as médias guardadas no passo 9. Variância = g' V g.
efeito_marginal <- function(E_nivel, renda_nivel, V, gl) {
  E_nivel <- unname(E_nivel); renda_nivel <- unname(renda_nivel)   
  g  <- c(x = 1,
          x_e = E_nivel - media_E,
          x_r = log(renda_nivel) - media_ln_renda)
  ef <- sum(g * coef(modelo_completo)[names(g)])
  ep <- sqrt(drop(t(g) %*% V[names(g), names(g)] %*% g))
  tc <- qt(0.975, gl)
  c(efeito = ef, ep = ep, ic_inf = ef - tc * ep, ic_sup = ef + tc * ep,
    p = 2 * pt(-abs(ef / ep), gl))
}

# Conferência: no perfil médio, o efeito marginal é o próprio beta1
round(efeito_marginal(media_E, exp(media_ln_renda), vcov_hc1_completo, gl_hc1), 4)


# 15 - Tabela 7: inclinação de X em 7 perfis (seção 2.3.2)
# Perfis: médio; P10, P50 e P90 da alfabetização (renda na média geométrica);
# P10, P50 e P90 da renda (alfabetização na média).

perfis <- data.frame(
  perfil = c("Perfil médio", "Alfabetização P10", "Alfabetização P50", "Alfabetização P90",
             "Renda P10", "Renda P50", "Renda P90"),
  E      = c(media_E, quantile(dados$E, c(0.10, 0.50, 0.90)), rep(media_E, 3)),
  renda  = c(rep(exp(media_ln_renda), 4), quantile(dados$renda_pc, c(0.10, 0.50, 0.90)))
)

# Efeito marginal em cada perfil, com as duas inferências
em_hc1 <- t(mapply(efeito_marginal, perfis$E, perfis$renda,
                   MoreArgs = list(V = vcov_hc1_completo, gl = gl_hc1)))
em_uf  <- t(mapply(efeito_marginal, perfis$E, perfis$renda,
                   MoreArgs = list(V = vcov_uf_completo, gl = gl_uf)))

#Checagem de que a inclinação é igual nas duas chamadas
stopifnot(all.equal(unname(em_hc1[, "efeito"]), unname(em_uf[, "efeito"])))

# Tabela 7: desde a v13 o documento não mostra estrelas (só os dois ICs);
# a coluna fica aqui para conferência, com o p-valor agrupado por UF
tabela7 <- data.frame(perfis,
                      inclinacao = em_hc1[, "efeito"],
                      ic_inf_HC1 = em_hc1[, "ic_inf"], ic_sup_HC1 = em_hc1[, "ic_sup"],
                      ic_inf_UF  = em_uf[, "ic_inf"],  ic_sup_UF  = em_uf[, "ic_sup"],
                      p_UF       = em_uf[, "p"])
tabela7$estrelas <- ifelse(tabela7$p_UF < 0.01, "***",
                           ifelse(tabela7$p_UF < 0.05, "**",
                                  ifelse(tabela7$p_UF < 0.10, "*", "")))
print(tabela7, digits = 3, row.names = FALSE)


# 16 - Inclinação de X avaliada em cada município (texto da seção 2.3.2,
# parágrafo depois da Tabela 8). A Figura 3 da v11, que repetia a Tabela 7,
# saiu na v12; os resíduos passaram a ser a Figura 3 (passo 24).
# A inclinação "de um município" é a equação (3) calculada com o E e a renda
# dele (função do passo 14); não é um efeito próprio do município.

# 16.1 Inclinação e IC agrupado por UF em cada um dos 5.567 municípios
em_municipios <- t(mapply(efeito_marginal, dados$E, dados$renda_pc,
                          MoreArgs = list(V = vcov_uf_completo, gl = gl_uf)))
c(pct_negativa        = 100 * mean(em_municipios[, "efeito"] < 0),         # 69%
  IC_UF_todo_negativo = sum(em_municipios[, "ic_sup"] < 0),                 # 3.122
  pct_IC_negativo     = 100 * mean(em_municipios[, "ic_sup"] < 0),          # 56%
  IC_UF_todo_positivo = sum(em_municipios[, "ic_inf"] > 0))                 # 110

# 16.2 As 27 capitais: todas com IC agrupado inteiramente negativo
capitais <- c("Rio Branco - AC", "Maceió - AL", "Macapá - AP", "Manaus - AM",
              "Salvador - BA", "Fortaleza - CE", "Brasília - DF", "Vitória - ES",
              "Goiânia - GO", "São Luís - MA", "Cuiabá - MT", "Campo Grande - MS",
              "Belo Horizonte - MG", "Belém - PA", "João Pessoa - PB", "Curitiba - PR",
              "Recife - PE", "Teresina - PI", "Rio de Janeiro - RJ", "Natal - RN",
              "Porto Alegre - RS", "Porto Velho - RO", "Boa Vista - RR",
              "Florianópolis - SC", "São Paulo - SP", "Aracaju - SE", "Palmas - TO")
i_cap <- match(capitais, dados$municipio)
stopifnot(!anyNA(i_cap))
all(em_municipios[i_cap, "ic_sup"] < 0)                                     # TRUE
em_cap <- data.frame(municipio = capitais, round(em_municipios[i_cap, c("efeito", "ic_inf", "ic_sup")], 3))
em_cap[c(which.min(em_cap$efeito), which.max(em_cap$efeito)), ]   # Florianópolis -0,827; Rio Branco -0,335

# 16.3 Alfabetização e renda no mesmo percentil: onde a inclinação muda de
# sinal e a partir de onde o IC agrupado fica inteiramente negativo
percentis_conj <- seq(0.05, 0.95, by = 0.01)
em_conj <- t(sapply(percentis_conj, function(p)
  efeito_marginal(quantile(dados$E, p), quantile(dados$renda_pc, p), vcov_uf_completo, gl_uf)))
p_troca <- percentis_conj[which(em_conj[, "efeito"] < 0)[1]]                # 0,32 (cruza entre P31 e P32)
round(c(E = quantile(dados$E, 0.31), renda = quantile(dados$renda_pc, 0.31)), 0)   # E 59, renda 834
percentis_conj[which(em_conj[, "ic_sup"] < 0)[1]]                           # 0,43

# 16.4 Municípios com IC agrupado inteiramente positivo: faixa de E e renda
# e quantos municípios semelhantes têm (critério do passo 18)
positivos <- dados[em_municipios[, "ic_inf"] > 0, ]
round(c(E_max = max(positivos$E), renda_max = max(positivos$renda_pc)), 1)  # abaixo de 45% e de R$ 604
suporte <- function(E0, R0) sum(abs(dados$E - E0) <= 5 & abs(dados$renda_pc / R0 - 1) <= 0.10)
i_max <- which.max(em_municipios[, "efeito"])
data.frame(municipio = dados$municipio[i_max],
           round(t(em_municipios[i_max, c("efeito", "ic_inf", "ic_sup")]), 3),
           semelhantes = suporte(dados$E[i_max], dados$renda_pc[i_max]))    # Manari (PE) 0,584


# 17 - Leitura das interações e magnitude do efeito de X (texto da seção 2.3.2)

# 17.1 Quanto muda a inclinação de X
round(c(alfabetizacao_10pp = 10 * b[["x_e"]],          
        renda_10pct        = log(1.10) * b[["x_r"]]),  
      4)

# 17.2 Efeito de 5 p.p. a mais de idosos (cerca de 1 desvio-padrão de X)
# no perfil médio, com o IC agrupado por UF (linha 1 da Tabela 7)
efeito_5pp <- 5 * em_uf[1, c("efeito", "ic_inf", "ic_sup")]
round(efeito_5pp, 2)                                    

# 17.3 Comparações para dar escala ao efeito
media_Y   <- mean(dados$Y)
dif_SE_NE <- tabela3$Y[tabela3$regiao_nome == "Sudeste"] -
  tabela3$Y[tabela3$regiao_nome == "Nordeste"]
efeito    <- abs(efeito_5pp[["efeito"]])
round(c(pct_da_media_Y    = 100 * efeito / media_Y,                  
        dif_Sudeste_Nordeste = dif_SE_NE,                            
        pct_da_diferenca  = 100 * efeito / dif_SE_NE,                
        renda_equivalente = 100 * (exp(efeito / b[["r"]]) - 1)), 1)  


# 18 - Suporte empírico dos perfis (texto da seção 2.3.2)
# Para cada perfil da Tabela 7, quantos municípios têm alfabetização a até
# 5 p.p. e renda a até 10% do perfil. Poucos municípios = perfil de extrapolação.

perfis$municipios_proximos <- sapply(seq_len(nrow(perfis)), function(i) {
  sum(abs(dados$E - perfis$E[i]) <= 5 &
        abs(dados$renda_pc / perfis$renda[i] - 1) <= 0.10)
})
print(perfis, digits = 4, row.names = FALSE)


# 19 - Tabela 8: inclinação em grupos observados (seção 2.3.2)
# Como alfabetização e renda andam juntas, comparamos grupos que existem nos
# dados: até o P25 nas duas e a partir do P75 nas duas. Inferência agrupada por UF.

# 19.1 Grupos
q_E     <- quantile(dados$E,        c(0.25, 0.75))
q_renda <- quantile(dados$renda_pc, c(0.25, 0.75))
grupo_baixo <- subset(dados, E <= q_E[1] & renda_pc <= q_renda[1])
grupo_alto  <- subset(dados, E >= q_E[2] & renda_pc >= q_renda[2])

# 19.2 Características de cada grupo: N, E médio e renda média geométrica
caracteristicas <- data.frame(
  grupo = c("Até P25 nas duas", "A partir de P75 nas duas"),
  N     = c(nrow(grupo_baixo), nrow(grupo_alto)),
  E     = c(mean(grupo_baixo$E), mean(grupo_alto$E)),
  renda = c(exp(mean(log(grupo_baixo$renda_pc))), exp(mean(log(grupo_alto$renda_pc))))
)

# 19.3 Inclinação de X nas características de cada grupo (função do passo 14)
em_grupos <- t(mapply(efeito_marginal, caracteristicas$E, caracteristicas$renda,
                      MoreArgs = list(V = vcov_uf_completo, gl = gl_uf)))

# 19.4 Diferença entre os grupos (alto - baixo): também é uma combinação linear
# dos coeficientes, com g = (0, E_alto - E_baixo, ln renda_alto - ln renda_baixo)
g_dif  <- c(x   = 0,
            x_e = caracteristicas$E[2] - caracteristicas$E[1],
            x_r = log(caracteristicas$renda[2]) - log(caracteristicas$renda[1]))
dif    <- sum(g_dif * coef(modelo_completo)[names(g_dif)])
stopifnot(all.equal(unname(dif), unname(em_grupos[2, "efeito"] - em_grupos[1, "efeito"])))
ep_dif <- sqrt(drop(t(g_dif) %*% vcov_uf_completo[names(g_dif), names(g_dif)] %*% g_dif))
tc     <- qt(0.975, gl_uf)

# 19.5 Tabela 8
tabela8 <- data.frame(
  grupo      = c(caracteristicas$grupo, "Diferença (alto - baixo)"),
  N          = c(caracteristicas$N, NA),
  E          = c(caracteristicas$E, NA),
  renda      = c(caracteristicas$renda, NA),
  inclinacao = c(em_grupos[, "efeito"], dif),
  ic_inf_UF  = c(em_grupos[, "ic_inf"], dif - tc * ep_dif),
  ic_sup_UF  = c(em_grupos[, "ic_sup"], dif + tc * ep_dif)
)
print(tabela8, digits = 3, row.names = FALSE)


# 19.6 Coluna "Exemplo" da Tabela 8 e nota: município com E e ln(renda) mais
# próximos dos do grupo (distância padronizada pelos desvios-padrão)
mais_proximo <- function(E0, R0) {
  d <- sqrt(((dados$E - E0) / sd(dados$E))^2 +
              ((dados$ln_renda - log(R0)) / sd(dados$ln_renda))^2)
  i <- which.min(d)
  data.frame(municipio = dados$municipio[i], E = round(dados$E[i], 1),
             renda = round(dados$renda_pc[i]),
             inclinacao = round(efeito_marginal(dados$E[i], dados$renda_pc[i],
                                                vcov_uf_completo, gl_uf)[["efeito"]], 3))
}
rbind(mais_proximo(caracteristicas$E[1], caracteristicas$renda[1]),   # Muquém do São Francisco (BA) 0,227
      mais_proximo(caracteristicas$E[2], caracteristicas$renda[2]),   # Imbuia (SC) -0,588
      mais_proximo(media_E, exp(media_ln_renda)))                     # Parnaíba (PI) -0,207


# 20 - Tabela 6, colunas EP UF e p UF: testes t individuais, HC1 x agrupado
# por UF (seções 2.3.1 e 2.3.3)
# Mesma estimativa; muda só o erro-padrão. O agrupado usa 26 graus de liberdade.

teste_uf_completo <- coeftest(modelo_completo, vcov. = vcov_uf_completo, df = gl_uf)

termos_tabela6 <- c("(Intercept)", "x", "e", "r", "x_e", "x_r", "Z", "Urb")
tabela6_uf <- data.frame(
  termo      = termos_tabela6,
  estimativa = teste_completo[termos_tabela6, "Estimate"],
  ep_HC1     = teste_completo[termos_tabela6, "Std. Error"],
  p_HC1      = teste_completo[termos_tabela6, "Pr(>|t|)"],
  ep_UF      = teste_uf_completo[termos_tabela6, "Std. Error"],
  p_UF       = teste_uf_completo[termos_tabela6, "Pr(>|t|)"]
)
print(cbind(tabela6_uf[1], round(tabela6_uf[-1], 4)), row.names = FALSE)   


# 21 - Tabela 9: testes conjuntos de Wald na forma F (seção 2.3.3)
# linearHypothesis() calcula a estatística F com a matriz que passarmos.
# O argumento error.df define os graus de liberdade do denominador:
# 5.533 (residuais) no HC1 e 26 (G - 1) no agrupado por UF.

teste_wald <- function(hipotese, V, gl) {
  lh <- linearHypothesis(modelo_completo, hipotese, vcov. = V, test = "F", error.df = gl)
  c(F = lh$F[2], gl1 = lh$Df[2], gl2 = gl, p = lh[2, "Pr(>F)"])
}

hipoteses <- list(
  "Interações: b4 = b5 = 0"             = c("x_e = 0", "x_r = 0"),
  "Termos com idosos: b1 = b4 = b5 = 0" = c("x = 0", "x_e = 0", "x_r = 0"),
  "Socioeconômicos: b2 = b3 = b7 = 0"   = c("e = 0", "r = 0", "Urb = 0")
)

tabela10 <- rbind(
  t(sapply(hipoteses, teste_wald, V = vcov_hc1_completo, gl = gl_hc1)),   
  t(sapply(hipoteses, teste_wald, V = vcov_uf_completo,  gl = gl_uf))     
)
rownames(tabela10) <- c(paste(names(hipoteses), "(HC1)"), paste(names(hipoteses), "(UF)"))

# Dummies de UF: só com HC1 (os grupos do agrupamento são as próprias UFs)
dummies_uf <- grep("^uf_f", names(coef(modelo_completo)), value = TRUE)
length(dummies_uf)                                                         
tabela10 <- rbind(tabela10,
                  "26 dummies de UF = 0 (HC1)" = teste_wald(paste(dummies_uf, "= 0"),
                                                            vcov_hc1_completo, gl_hc1))
round(tabela10, 4)


# 22 - Teste de heterocedasticidade (texto da seção 2.3.4)
# Breusch-Pagan na versão studentizada (studentize = TRUE, o padrão do bptest):
# regride os resíduos ao quadrado sobre os regressores do modelo e usa N x R².
# H0: variância do erro constante. Rejeitar sustenta o uso de erros robustos.

bptest(modelo_completo, studentize = TRUE)   


# 23 - Tabela 6, coluna VIF: VIF dos termos substantivos (seção 2.3.4)
# VIF_j = 1 / (1 - R²_j), em que R²_j vem da regressão do termo j sobre os
# demais regressores (incluindo as 26 dummies de UF).
# vif() devolve a coluna "GVIF" porque o modelo tem um fator (UF); para termos
# com 1 grau de liberdade, esse número é o próprio VIF.

vif_completo <- vif(modelo_completo)
vif_tabela6 <- vif_completo[c("x", "e", "r", "x_e", "x_r", "Z", "Urb"), "GVIF"]
round(vif_tabela6, 2)   


# 24 - Figura 3: resíduos e valores previstos (seção 2.3.4; era a Figura 4 até a v11)

# 24.1 Valores previstos: faixa e previsões fora de 0 a 100 (texto da seção 2.3.4)
previstos <- fitted(modelo_completo)
round(range(previstos), 2)                         
c(abaixo_de_0 = sum(previstos < 0), acima_de_100 = sum(previstos > 100))   

# 24.2 Figura 3: resíduos contra valores previstos
png("figura_3_residuos.png", width = 1000, height = 900, res = 200)
estilo()
plot(previstos, residuals(modelo_completo), pch = 16, cex = 0.39,
     col = adjustcolor(azul, alpha.f = 0.29),
     main = "Resíduos e valores previstos", xlab = "Y previsto (%)", ylab = "Resíduo (p.p.)")
abline(h = 0, col = laranja, lwd = 2, lty = 2)
dev.off()


# 25 - Tabela 10, estimativa e EP HC1: sensibilidade de beta1, beta4 e beta5
# (seção 2.3.4)
# Todos os cenários usam as mesmas referências de centralização da amostra
# principal (9), para comparar a inclinação no mesmo perfil.

# 25.1 Base com Pacaraima: mesmas variáveis do passo 9, com as médias guardadas
base_com_pacaraima <- base
base_com_pacaraima$x    <- base_com_pacaraima$X - media_X
base_com_pacaraima$e    <- base_com_pacaraima$E - media_E
base_com_pacaraima$r    <- log(base_com_pacaraima$renda_pc) - media_ln_renda
base_com_pacaraima$x_e  <- base_com_pacaraima$x * base_com_pacaraima$e
base_com_pacaraima$x_r  <- base_com_pacaraima$x * base_com_pacaraima$r
base_com_pacaraima$uf_f <- relevel(factor(base_com_pacaraima$sigla_uf), ref = "SP")

# 25.2 Modelos de cada cenário (mesma fórmula do modelo completo)
formula_completa <- Y ~ x + Z + e + r + Urb + uf_f + x_e + x_r
modelo_pacaraima   <- lm(formula_completa, data = base_com_pacaraima)
modelo_recebedores <- lm(update(formula_completa, Y_recebedor ~ .), data = dados)   

# 25.3 beta1, beta4 e beta5 com erro-padrão e p-valor em cada cenário
linha_tabela12 <- function(modelo) {
  teste <- coeftest(modelo, vcov. = vcovHC(modelo, type = "HC1"))
  c(N = nobs(modelo),
    b1 = teste["x",   1], ep1 = teste["x",   2], p1 = teste["x",   4],
    b4 = teste["x_e", 1], ep4 = teste["x_e", 2], p4 = teste["x_e", 4],
    b5 = teste["x_r", 1], ep5 = teste["x_r", 2], p5 = teste["x_r", 4])
}
tabela12 <- rbind(
  "Pagadores - principal" = linha_tabela12(modelo_completo),
  "Inclui Pacaraima"      = linha_tabela12(modelo_pacaraima),
  "Recebedores"           = linha_tabela12(modelo_recebedores)
)
round(tabela12, 4)


# 26 - Tabela 10, IC entre colchetes: sensibilidade com erros agrupados por UF
# (seção 2.3.4)
# Mesmos cenários do passo 25, agora com erros agrupados por
# UF (27 UFs, 26 graus de liberdade): estimativa e IC de 95% de beta1, beta4 e
# beta5, e o teste conjunto das interações (beta4 = beta5 = 0) em cada cenário.

linha_tabela13 <- function(modelo) {
  V  <- vcovCL(modelo, cluster = ~ sigla_uf, type = "HC1")
  ic <- coefci(modelo, parm = c("x", "x_e", "x_r"), vcov. = V, df = gl_uf)
  conjunto <- linearHypothesis(modelo, c("x_e = 0", "x_r = 0"), vcov. = V,
                               test = "F", error.df = gl_uf)
  c(N = nobs(modelo),
    b1 = coef(modelo)[["x"]],   b1_inf = ic["x", 1],   b1_sup = ic["x", 2],
    b4 = coef(modelo)[["x_e"]], b4_inf = ic["x_e", 1], b4_sup = ic["x_e", 2],
    b5 = coef(modelo)[["x_r"]], b5_inf = ic["x_r", 1], b5_sup = ic["x_r", 2],
    F_interacoes = conjunto$F[2], p_interacoes = conjunto[2, "Pr(>F)"])
}
tabela13 <- rbind(
  "Pagadores"        = linha_tabela13(modelo_completo),
  "Inclui Pacaraima" = linha_tabela13(modelo_pacaraima),
  "Recebedores"      = linha_tabela13(modelo_recebedores)
)
round(tabela13, 4)


# 27 - Exclusão de uma UF por vez (texto da seção 2.3.4)
# 27 regressões, cada uma sem uma UF, com as mesmas referências de
# centralização. Avalia a estabilidade do sinal de beta1, beta4 e beta5.

# Atenção: a base já tem uma coluna chamada "uf" (código IBGE numérico da UF); por isso o nome uf_excluida
# e o filtro com colchetes, que não confunde a variável do laço com a coluna.
exclusao_uf <- t(sapply(levels(dados$uf_f), function(uf_excluida) {
  dados_sem_uf <- droplevels(dados[dados$uf_f != uf_excluida, ])
  coef(lm(formula_completa, data = dados_sem_uf))[c("x", "x_e", "x_r")]
}))

nrow(exclusao_uf)                    
round(apply(exclusao_uf, 2, range), 4)
all(exclusao_uf < 0)                 


# 28 - Os 34 coeficientes do modelo completo (conferência, fora do documento)
# O documento cita K = 34 (seção 2.2.1 e nota da Tabela 6), mas não traz esta
# lista; ela serve para conferir os coeficientes das dummies de UF.
# Intercepto, 7 termos substantivos e 26 dummies de UF, com erro-padrão HC1,
# t, p-valor e IC de 95% (HC1). Reaproveita o teste do passo 12.

ic_completo <- coefci(modelo_completo, vcov. = vcov_hc1_completo)
coeficientes_34 <- data.frame(termo      = rownames(teste_completo),
                              estimativa = teste_completo[, "Estimate"],
                              ep_HC1     = teste_completo[, "Std. Error"],
                              t          = teste_completo[, "t value"],
                              p          = teste_completo[, "Pr(>|t|)"],
                              ic_inf     = ic_completo[, 1],
                              ic_sup     = ic_completo[, 2],
                              row.names  = NULL)
# Ordem: beta0 a beta7 e depois as 26 dummies de UF
ordem_coef <- c("(Intercept)", "x", "e", "r", "x_e", "x_r", "Z", "Urb", dummies_uf)
coeficientes_34 <- coeficientes_34[match(ordem_coef, coeficientes_34$termo), ]
nrow(coeficientes_34)                                                   
print(cbind(coeficientes_34[1], round(coeficientes_34[-1], 4)), row.names = FALSE)
