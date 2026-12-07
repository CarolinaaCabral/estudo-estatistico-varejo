# Universidade de Pernambuco (UPE) — Campus Garanhuns
# Curso: Engenharia de Software
# Disciplina: Estatística II
# Alunos: Maria Carolina Cabral e Gustavo Vilela
# Trabalho: Estudo de caso da Rede de Supermercados Serra Verde
executar_analise <- function() {
  if (!file.exists("dados_estudo_caso.R")) {
    stop("Abra a pasta que contém dados_estudo_caso.R como diretório de trabalho.")
  }
  if (!requireNamespace("BSDA", quietly = TRUE)) {
    stop('Instale o pacote BSDA com install.packages("BSDA") e rode novamente.')
  }

  opcoes <- options(width = 112)
  on.exit(options(opcoes))

  dados <- new.env()
  sys.source("dados_estudo_caso.R", envir = dados)
  alpha <- 0.05
  pasta <- "resultados"
  dir.create(pasta, showWarnings = FALSE)
  azul <- "#28627A"
  verde <- "#B3D8CC"

  # Cada teste é exibido com hipóteses, estatística, limite(s) e decisão a 5%.
  mostrar_teste <- function(item, h0, h1, estatistica, criticos, valor_p) {
    cat("\n", item, "\n", sep = "")
    cat("H0 =", h0, "\nH1 =", h1, "\n")
    cat("Estatística observada =", format(estatistica, digits = 8), "\n")
    cat("Valor(es) crítico(s) =", paste(format(criticos, digits = 8), collapse = " e "), "\n")
    cat("Valor-p =", format.pval(valor_p, digits = 8), "\n")
    cat("Decisão a 5% =", if (valor_p <= alpha) "Rejeitar H0" else "Não rejeitar H0", "\n")
  }

  descrever <- function(x) {
    c(n = length(x), media = mean(x), mediana = median(x),
      desvio_padrao = sd(x), variancia = var(x))
  }

  salvar_grafico <- function(nome, desenho) {
    png(file.path(pasta, nome), width = 1440, height = 900, res = 180, bg = "white")
    on.exit(dev.off())
    par(mar = c(5, 5, 4, 1.5), las = 1)
    force(desenho)
    invisible(NULL)
  }

  # 1. Gasto por compra -----------------------------------------------------
  gastos <- list(Centro = dados$valor_centro, Heliópolis = dados$valor_heliopolis)
  cat("\n1(a) | Medidas descritivas do gasto (R$)\n")
  print(rbind(Centro = descrever(gastos[[1]]), Heliópolis = descrever(gastos[[2]])))

  h0_gasto <- "média do Centro = média de Heliópolis"
  h1_gasto <- "média do Centro > média de Heliópolis"
  z_gasto <- BSDA::z.test(gastos[[1]], gastos[[2]], sigma.x = 32, sigma.y = 30,
                          alternative = "greater", conf.level = 1 - alpha)
  mostrar_teste("1(b) | Teste Z para médias com desvios populacionais conhecidos",
                h0_gasto, h1_gasto, z_gasto$statistic, qnorm(1 - alpha), z_gasto$p.value)

  h0_f <- "variância do Centro = variância de Heliópolis"
  h1_f <- "variância do Centro diferente da variância de Heliópolis"
  f_gasto <- var.test(gastos[[1]], gastos[[2]], conf.level = 1 - alpha)
  limites_f_gasto <- qf(c(alpha / 2, 1 - alpha / 2),
                        f_gasto$parameter[1], f_gasto$parameter[2])
  mostrar_teste("1(c) | Teste F bilateral", h0_f, h1_f,
                f_gasto$statistic, limites_f_gasto, f_gasto$p.value)

  # O teste F orienta a escolha solicitada no enunciado.
  combinar_variancias <- f_gasto$p.value > alpha
  t_gasto <- t.test(gastos[[1]], gastos[[2]], alternative = "greater",
                     var.equal = combinar_variancias, conf.level = 1 - alpha)
  metodo_gasto <- if (combinar_variancias) "t com variância combinada" else "t de Welch"
  mostrar_teste(paste("1(d) | Teste", metodo_gasto), h0_gasto, h1_gasto,
                t_gasto$statistic, qt(1 - alpha, t_gasto$parameter), t_gasto$p.value)

  cat("\n1(e) | Comparação das decisões para a mesma hipótese alternativa\n")
  print(data.frame(teste = c("Z", "t"), valor_p = c(z_gasto$p.value, t_gasto$p.value),
                   rejeita_H0 = c(z_gasto$p.value, t_gasto$p.value) <= alpha),
        row.names = FALSE)

  # 2. Tempo de espera ------------------------------------------------------
  fila_centro <- dados$tempo_centro
  fila_heliopolis <- dados$tempo_heliopolis
  cat("\n2(a) | Medidas descritivas da espera (minutos)\n")
  print(rbind(
    Centro = c(descrever(fila_centro), IIQ = IQR(fila_centro)),
    Heliópolis = c(descrever(fila_heliopolis), IIQ = IQR(fila_heliopolis))
  ))
  cat("Os diagramas de caixa foram salvos em 02_boxplots_fila.png.\n")
  salvar_grafico("02_boxplots_fila.png", {
    boxplot(fila_centro, fila_heliopolis, names = c("Centro", "Heliópolis"),
            col = c(verde, "#F0C79E"), ylab = "Tempo de espera (minutos)",
            main = "Tempo de espera no caixa por loja")
  })

  f_fila <- var.test(fila_centro, fila_heliopolis, conf.level = 1 - alpha)
  limites_f_fila <- qf(c(alpha / 2, 1 - alpha / 2),
                       f_fila$parameter[1], f_fila$parameter[2])
  mostrar_teste("2(b) | Teste F bilateral", h0_f, h1_f,
                f_fila$statistic, limites_f_fila, f_fila$p.value)

  # Para os dados de fila, o teste F rejeita a igualdade das variâncias.
  welch <- t.test(fila_centro, fila_heliopolis, var.equal = FALSE,
                  conf.level = 1 - alpha)
  limites_welch <- qt(c(alpha / 2, 1 - alpha / 2), welch$parameter)
  mostrar_teste("2(c) | Teste t bilateral de Welch",
                "média de espera do Centro = média de espera de Heliópolis",
                "médias de espera diferentes", welch$statistic, limites_welch,
                welch$p.value)

  # Aproximação de Welch-Satterthwaite: v1 e v2 são as contribuições
  # das duas amostras para a variância da diferença entre as médias.
  n1 <- length(fila_centro)
  n2 <- length(fila_heliopolis)
  v1 <- var(fila_centro) / n1
  v2 <- var(fila_heliopolis) / n2
  nu <- (v1 + v2)^2 / (v1^2 / (n1 - 1) + v2^2 / (n2 - 1))
  cat("\n2(d) | Graus de liberdade e valores críticos bilaterais de Welch\n")
  print(c(v1 = v1, v2 = v2, nu_formula = nu, nu_R = unname(welch$parameter)))
  gl <- c(nu, floor(nu))
  print(data.frame(calculo = c("ν da fórmula", "Parte inteira de ν"), gl = gl,
                   critico_inferior = qt(alpha / 2, gl),
                   critico_superior = qt(1 - alpha / 2, gl)), row.names = FALSE)

  # 3. Preços da cesta básica -----------------------------------------------
  # Cada linha representa o mesmo produto cotado nas duas lojas na mesma data.
  cat("\n3(a) | Pareamento pelo produto, cotado nas duas lojas na mesma data.\n")
  cesta <- dados$cesta_basica
  cesta$diferenca <- cesta$centro - cesta$heliopolis
  cat("\n3(b) | Preços e diferenças Centro menos Heliópolis (R$)\n")
  print(cesta, row.names = FALSE)
  print(c(media_das_diferencas = mean(cesta$diferenca),
          desvio_padrao_das_diferencas = sd(cesta$diferenca)))

  t_cesta <- t.test(cesta$centro, cesta$heliopolis, paired = TRUE,
                    conf.level = 1 - alpha)
  mostrar_teste("3(c) | Teste t pareado bilateral",
                "média populacional das diferenças = 0",
                "média populacional das diferenças diferente de 0",
                t_cesta$statistic, qt(c(alpha / 2, 1 - alpha / 2), t_cesta$parameter),
                t_cesta$p.value)

  # 4. Teste A/B ------------------------------------------------------------
  adesoes <- c(dados$adesoes_A, dados$adesoes_B)
  totais <- c(dados$n_A, dados$n_B)
  proporcoes <- adesoes / totais
  proporcao_combinada <- sum(adesoes) / sum(totais)
  cat("\n4(a) | Adesões observadas e contagens esperadas sob H0\n")
  print(data.frame(
    abordagem = c("A (convite verbal)", "B (folheto)"),
    total = totais, adesoes = adesoes, nao_adesoes = totais - adesoes,
    taxa_percentual = 100 * proporcoes,
    adesoes_esperadas = totais * proporcao_combinada,
    nao_adesoes_esperadas = totais * (1 - proporcao_combinada)
  ), row.names = FALSE)
  cat("A alocação foi aleatória, e todas as contagens esperadas sob H0 são pelo menos 10.\n")

  # Para duas proporções sem correção de continuidade, X² = Z².
  # O sinal de p_A amostral menos p_B amostral recupera a direção do Z.
  teste_ab <- prop.test(adesoes, totais, alternative = "greater",
                         correct = FALSE, conf.level = 1 - alpha)
  z_ab <- sign(proporcoes[1] - proporcoes[2]) * sqrt(unname(teste_ab$statistic))
  mostrar_teste("4(b) | Teste Z unilateral de proporções sem correção",
                "proporção A = proporção B", "proporção A > proporção B",
                c(Z = z_ab), qnorm(1 - alpha), teste_ab$p.value)
  cat("X² informado pelo prop.test() =", unname(teste_ab$statistic), "\n")
  cat("Diferença amostral =", 100 * (proporcoes[1] - proporcoes[2]),
      "pontos percentuais\n")

  # 5. Regressão linear simples ---------------------------------------------
  frango <- dados$frango
  modelo <- lm(quantidade ~ preco, data = frango)
  resumo <- summary(modelo)
  cat("\n5(a) | Diagrama de dispersão com a reta ajustada em 05_dispersao_frango.png.\n")
  salvar_grafico("05_dispersao_frango.png", {
    plot(quantidade ~ preco, data = frango, pch = 19, col = azul,
         xlab = "Preço promocional (R$/kg)", ylab = "Quantidade vendida (kg)",
         main = "Preço promocional e vendas semanais de frango")
    abline(modelo, col = "#C05A32", lwd = 2)
  })

  cat("\n5(b) | Coeficiente de Pearson\n")
  print(c(r = cor(frango$preco, frango$quantidade, method = "pearson")))

  cat("\n5(c) | Coeficientes de y estimado = a × preço + b\n")
  print(c(a_inclinacao = unname(coef(modelo)["preco"]),
          b_intercepto = unname(coef(modelo)["(Intercept)"])))

  cat("\n5(d) | ANOVA e decomposição das somas de quadrados\n")
  anova_modelo <- anova(modelo)
  print(anova_modelo)
  sqr <- anova_modelo["preco", "Sum Sq"]
  sqe <- anova_modelo["Residuals", "Sum Sq"]
  print(c(R2 = resumo$r.squared, SQR_regressao = sqr, SQE_erro = sqe,
          SQT_total = sqr + sqe, sigma2_estimada = anova_modelo["Residuals", "Mean Sq"]))

  # A saída de summary(lm) informa os testes t bilaterais dos coeficientes.
  testes_coef <- coef(resumo)
  criticos_coef <- qt(c(alpha / 2, 1 - alpha / 2), df.residual(modelo))
  mostrar_teste("5(e) | Teste t da inclinação", "a = 0", "a diferente de 0",
                c(t = testes_coef["preco", "t value"]), criticos_coef,
                testes_coef["preco", "Pr(>|t|)"])
  mostrar_teste("5(e) | Teste t do intercepto", "b = 0", "b diferente de 0",
                c(t = testes_coef["(Intercept)", "t value"]), criticos_coef,
                testes_coef["(Intercept)", "Pr(>|t|)"])

  cat("\n5(f) | Quantidade média estimada para R$ 12,00/kg\n")
  print(predict(modelo, newdata = data.frame(preco = 12),
                interval = "confidence", level = 1 - alpha))

  cat("\n5(g) | Resíduos versus valores ajustados em 05_residuos_frango.png.\n")
  cat("Observe se a dispersão vertical muda ao longo dos valores ajustados.\n")
  salvar_grafico("05_residuos_frango.png", {
    plot(fitted(modelo), residuals(modelo), pch = 19, col = azul,
         main = "Resíduos versus valores ajustados",
         xlab = "Quantidade ajustada (kg)", ylab = "Resíduo (kg)")
    abline(h = 0, col = "#C05A32", lty = 2, lwd = 2)
  })

  cat("\n5(h) | Faixa de preços observados (R$/kg)\n")
  print(range(frango$preco))
  cat("R$ 20,00/kg está fora da faixa observada. Usar a reta nesse preço seria extrapolação.\n")
}

# Reúne as saídas em um arquivo de texto e também as exibe no Console.
saida <- capture.output(executar_analise())
writeLines(enc2utf8(saida), file.path("resultados", "saidas_R.txt"), useBytes = TRUE)
cat(saida, sep = "\n")
cat("\nSaídas e três gráficos salvos em: ", file.path(getwd(), "resultados"), "\n", sep = "")
