

# ANALISE EDA - TRACKCOMMERCE


# install.packages(c(
#   "dplyr",
#   "tidyr",
#   "ggplot2",
#   "paws.storage",
#   "jsonlite"
# ))


# 2. IMPORTACAO DAS BIBLIOTECAS

library(dplyr)
library(tidyr)
library(ggplot2)
library(paws.storage)
library(jsonlite)


# 3. CONEXAO COM AWS S3

s3 <- paws.storage::s3(
  config = list(
    region = "us-east-1"
  )
)

bucket <- "trackcommerce-dashboard-teste"

prefixo <- "track-commerce/gold/"


# 4. LISTAGEM DOS ARQUIVOS DO BUCKET

chaves <- character()

token <- NULL

repeat {
  
  argumentos <- list(
    Bucket = bucket,
    Prefix = prefixo
  )
  
  if (!is.null(token)) {
    argumentos$ContinuationToken <- token
  }
  
  resposta <- do.call(
    s3$list_objects_v2,
    argumentos
  )
  
  for (objeto in resposta$Contents) {
    chaves <- c(chaves, objeto$Key)
  }
  
  if (!isTRUE(resposta$IsTruncated)) {
    break
  }
  
  token <- resposta$NextContinuationToken
}

# Selecionar somente os JSONs de metricas

chaves <- chaves[
  grepl("_metricas\\.json$", chaves)
]

print(chaves)

if (length(chaves) == 0) {
  stop("Nenhum arquivo de metricas encontrado")
}


# 5. EXTRACAO DOS DADOS DO S3

dados <- data.frame()

for (chave in chaves) {
  
  # Baixar arquivo do S3
  
  arquivo <- s3$get_object(
    Bucket = bucket,
    Key = chave
  )
  
  # Converter o arquivo em texto
  
  conteudo <- rawToChar(arquivo$Body)
  
  # Interpretar o JSON
  
  json <- fromJSON(conteudo)
  
  # Identificacao do servidor
  
  idServidor <- json$maquina$identifier
  
  hostname <- json$maquina$hostname
  
  
  # Extracao do historico de CPU
  
  cpu <- select(
    json$cpu$historico,
    timestamp,
    cpu_percent,
    cpu_percent_dp60,
    load_1m,
    qtd_processos
  )
  
  
  # Extracao do historico de RAM
  
  ram <- select(
    json$ram$historico,
    timestamp,
    ram_percent,
    ram_percent_dp60,
    ram_usada_gb,
    ram_disponivel_gb
  )
  
  
  # Extracao do historico de disco
  
  disco <- select(
    json$disco$historico,
    timestamp,
    disco_percent,
    disco_percent_dp60,
    disco_leitura_bytes_s,
    disco_escrita_bytes_s,
    disco_iops_total,
    disco_latencia_ms
  )
  
  
  # Extracao do historico de swap
  
  swap <- select(
    json$swap$historico,
    timestamp,
    swap_percent,
    swap_usada_gb
  )
  
  
  # Extracao do historico de rede
  
  rede <- select(
    json$rede$historico,
    timestamp,
    rede_upload_bytes_s,
    rede_download_bytes_s,
    rede_perda_pacotes_pct,
    rede_established,
    rede_time_wait,
    rede_close_wait
  )
  
  
  # Unir as metricas pelo timestamp
  
  servidor <- full_join(
    cpu,
    ram,
    by = "timestamp"
  )
  
  servidor <- full_join(
    servidor,
    disco,
    by = "timestamp"
  )
  
  servidor <- full_join(
    servidor,
    swap,
    by = "timestamp"
  )
  
  servidor <- full_join(
    servidor,
    rede,
    by = "timestamp"
  )
  
  
  # Adicionar identificacao da maquina
  
  servidor$idServidor <- idServidor
  
  servidor$hostname <- hostname
  
  
  # Adicionar os registros na tabela geral
  
  dados <- bind_rows(
    dados,
    servidor
  )
  
  print(paste("Servidor carregado:", hostname))
}


# 6. PADRONIZACAO DOS DADOS

dados <- rename(
  dados,
  dataHora = timestamp,
  cpu = cpu_percent,
  ram = ram_percent,
  disco = disco_percent,
  swap = swap_percent
)

# Converter data e hora

dados$dataHora <- as.POSIXct(
  dados$dataHora,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

# Converter metricas para numeros

dados$cpu <- as.numeric(dados$cpu)

dados$ram <- as.numeric(dados$ram)

dados$disco <- as.numeric(dados$disco)

dados$swap <- as.numeric(dados$swap)

# Organizar as colunas principais

dados <- relocate(
  dados,
  idServidor,
  hostname,
  dataHora,
  cpu,
  ram,
  disco,
  swap
)


# 7. CONHECIMENTO DOS DADOS

# Primeiros registros

head(dados)

# Ultimos registros

tail(dados)

# Estrutura da tabela

str(dados)

# Quantidade de linhas e colunas

dim(dados)

# Resumo estatistico

summary(dados)

# Nome das colunas

names(dados)

# Quantidade de servidores

length(unique(dados$idServidor))

# Identificacao dos servidores

unique(dados$hostname)

# Quantidade de registros por servidor

table(dados$hostname)

# Visualizacao da tabela

View(dados)


# 8. QUALIDADE E TRATAMENTO DOS DADOS

# Verificar valores ausentes

colSums(is.na(dados))

# Verificar duplicatas

sum(duplicated(dados))

# Remover duplicatas

dados <- distinct(dados)

# Remover registros sem identificacao ou data

dados <- filter(
  dados,
  !is.na(idServidor),
  idServidor != "",
  !is.na(dataHora)
)

# Tratar percentuais invalidos

dados$cpu[
  !is.finite(dados$cpu) |
    dados$cpu < 0 |
    dados$cpu > 100
] <- NA

dados$ram[
  !is.finite(dados$ram) |
    dados$ram < 0 |
    dados$ram > 100
] <- NA

dados$disco[
  !is.finite(dados$disco) |
    dados$disco < 0 |
    dados$disco > 100
] <- NA

dados$swap[
  !is.finite(dados$swap) |
    dados$swap < 0 |
    dados$swap > 100
] <- NA

# Ordenar registros

dados <- arrange(
  dados,
  idServidor,
  dataHora
)

# Verificar novamente valores ausentes

colSums(is.na(dados))

if (nrow(dados) == 0) {
  stop("Nenhum registro valido encontrado")
}

# Periodo analisado

min(dados$dataHora)

max(dados$dataHora)


# 9. ORGANIZACAO DOS DADOS

longos <- pivot_longer(
  dados,
  cols = c(cpu, ram, disco, swap),
  names_to = "componente",
  values_to = "uso"
)

head(longos)

View(longos)


# 10. ANALISE GLOBAL DA INFRAESTRUTURA

agrupados <- group_by(
  longos,
  componente
)

resumoGlobal <- summarise(
  agrupados,
  media = mean(uso, na.rm = TRUE),
  .groups = "drop"
)

print(resumoGlobal)

graficoGlobal <- ggplot(
  resumoGlobal,
  aes(x = componente, y = media)
) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Utilizacao media da infraestrutura",
    x = "Componente",
    y = "Utilizacao media (%)"
  ) +
  theme_minimal()

print(graficoGlobal)


# 11. ESTATISTICA DESCRITIVA POR SERVIDOR

agrupados <- group_by(
  longos,
  idServidor,
  hostname,
  componente
)

resumo <- summarise(
  agrupados,
  
  totalCapturas = sum(!is.na(uso)),
  
  media = mean(uso, na.rm = TRUE),
  
  mediana = median(uso, na.rm = TRUE),
  
  minimo = if (all(is.na(uso))) {
    NA_real_
  } else {
    min(uso, na.rm = TRUE)
  },
  
  maximo = if (all(is.na(uso))) {
    NA_real_
  } else {
    max(uso, na.rm = TRUE)
  },
  
  variancia = var(uso, na.rm = TRUE),
  
  desvio = sd(uso, na.rm = TRUE),
  
  q1 = quantile(uso, 0.25, na.rm = TRUE),
  
  q3 = quantile(uso, 0.75, na.rm = TRUE),
  
  p95 = quantile(uso, 0.95, na.rm = TRUE),
  
  .groups = "drop"
)

print(resumo)

View(resumo)


# 12. COMPARACAO ENTRE SERVIDORES

graficoComparacao <- ggplot(
  resumo,
  aes(
    x = hostname,
    y = media,
    fill = componente
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "Comparacao entre servidores",
    x = "Servidor",
    y = "Utilizacao media (%)",
    fill = "Componente"
  ) +
  theme_minimal()

print(graficoComparacao)


# 13. IDENTIFICACAO DE OUTLIERS

graficoBoxplot <- ggplot(
  longos,
  aes(
    x = hostname,
    y = uso,
    fill = hostname
  )
) +
  geom_boxplot() +
  facet_wrap(~ componente) +
  labs(
    title = "Distribuicao de utilizacao dos componentes",
    x = "Servidor",
    y = "Utilizacao (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(graficoBoxplot)


# 14. ANALISE DOS HORARIOS CRITICOS

longos$hora <- as.integer(
  format(
    longos$dataHora,
    "%H",
    tz = "America/Sao_Paulo"
  )
)

agrupados <- group_by(
  longos,
  idServidor,
  hostname,
  componente,
  hora
)

horarios <- summarise(
  agrupados,
  media = mean(uso, na.rm = TRUE),
  .groups = "drop"
)

print(horarios)

graficoHorarios <- ggplot(
  horarios,
  aes(
    x = hora,
    y = media,
    color = componente
  )
) +
  geom_line() +
  facet_wrap(~ hostname) +
  scale_x_continuous(
    breaks = seq(0, 23, by = 3)
  ) +
  labs(
    title = "Utilizacao dos componentes por horario",
    x = "Horario",
    y = "Utilizacao media (%)",
    color = "Componente"
  ) +
  theme_minimal()

print(graficoHorarios)


# 15. FREQUENCIA DE SOBRECARGAS

# Limites criticos provisórios
# CPU: 90%
# RAM: 90%
# Disco: 85%
# Swap: 80%

longos$limite <- case_when(
  longos$componente == "cpu" ~ 90,
  longos$componente == "ram" ~ 90,
  longos$componente == "disco" ~ 85,
  longos$componente == "swap" ~ 80
)

longos$critico <- longos$uso >= longos$limite

agrupados <- group_by(
  longos,
  idServidor,
  hostname,
  componente
)

criticos <- summarise(
  agrupados,
  
  totalCapturas = sum(!is.na(uso)),
  
  capturasCriticas = sum(
    critico,
    na.rm = TRUE
  ),
  
  percentual = mean(
    critico,
    na.rm = TRUE
  ) * 100,
  
  .groups = "drop"
)

print(criticos)

View(criticos)

graficoSobrecargas <- ggplot(
  criticos,
  aes(
    x = hostname,
    y = percentual,
    fill = componente
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "Frequencia de capturas criticas",
    x = "Servidor",
    y = "Capturas criticas (%)",
    fill = "Componente"
  ) +
  theme_minimal()

print(graficoSobrecargas)


# 16. CORRELACAO DE PEARSON

servidores <- unique(dados$idServidor)

for (id in servidores) {
  
  servidor <- filter(
    dados,
    idServidor == id
  )
  
  metricas <- select(
    servidor,
    cpu,
    ram,
    disco,
    swap,
    disco_iops_total,
    disco_latencia_ms,
    rede_upload_bytes_s,
    rede_download_bytes_s,
    rede_perda_pacotes_pct
  )
  
  print(unique(servidor$hostname))
  
  if (nrow(metricas) < 2) {
    print("Dados insuficientes para correlacao")
    next
  }
  
  # Remover metricas sem variacao suficiente
  
  desvios <- sapply(
    metricas,
    sd,
    na.rm = TRUE
  )
  
  metricas <- metricas[
    ,
    is.finite(desvios) & desvios > 0,
    drop = FALSE
  ]
  
  if (ncol(metricas) < 2) {
    print("Metricas insuficientes para correlacao")
    next
  }
  
  correlacao <- cor(
    metricas,
    use = "pairwise.complete.obs",
    method = "pearson"
  )
  
  print(round(correlacao, 2))
}


# 17. TENDENCIA DE SATURACAO DO DISCO

dados$dia <- as.Date(
  dados$dataHora,
  tz = "America/Sao_Paulo"
)

agrupados <- group_by(
  dados,
  idServidor,
  hostname,
  dia
)

diario <- summarise(
  agrupados,
  discoMedio = mean(disco, na.rm = TRUE),
  .groups = "drop"
)

print(diario)

graficoDisco <- ggplot(
  diario,
  aes(x = dia, y = discoMedio)
) +
  geom_line(color = "steelblue") +
  geom_smooth(
    method = "lm",
    formula = y ~ x
  ) +
  geom_hline(
    yintercept = 85,
    color = "red",
    linetype = "dashed"
  ) +
  facet_wrap(~ hostname) +
  labs(
    title = "Tendencia de saturacao do disco",
    x = "Data",
    y = "Ocupacao do disco (%)"
  ) +
  theme_minimal()

print(graficoDisco)


# 18. ANALISE DE LATENCIA DO DISCO

agrupados <- group_by(
  dados,
  idServidor,
  hostname
)

latencia <- summarise(
  agrupados,
  
  latenciaMedia = mean(
    disco_latencia_ms,
    na.rm = TRUE
  ),
  
  latenciaP95 = quantile(
    disco_latencia_ms,
    0.95,
    na.rm = TRUE
  ),
  
  iopsMedio = mean(
    disco_iops_total,
    na.rm = TRUE
  ),
  
  .groups = "drop"
)

print(latencia)

graficoLatencia <- ggplot(
  latencia,
  aes(
    x = hostname,
    y = latenciaP95
  )
) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Latencia P95 do disco",
    x = "Servidor",
    y = "Latencia (ms)"
  ) +
  theme_minimal()

print(graficoLatencia)


# 19. ANALISE DE TRAFEGO DE REDE

# Converter bytes/s para MB/s

dados$uploadMB <- dados$rede_upload_bytes_s / 1000000

dados$downloadMB <- dados$rede_download_bytes_s / 1000000

agrupados <- group_by(
  dados,
  idServidor,
  hostname
)

redeResumo <- summarise(
  agrupados,
  
  uploadMedio = mean(
    uploadMB,
    na.rm = TRUE
  ),
  
  downloadMedio = mean(
    downloadMB,
    na.rm = TRUE
  ),
  
  perdaMedia = mean(
    rede_perda_pacotes_pct,
    na.rm = TRUE
  ),
  
  conexoesMedias = mean(
    rede_established,
    na.rm = TRUE
  ),
  
  .groups = "drop"
)

print(redeResumo)

View(redeResumo)

redeLonga <- pivot_longer(
  redeResumo,
  cols = c(uploadMedio, downloadMedio),
  names_to = "tipo",
  values_to = "trafego"
)

graficoRede <- ggplot(
  redeLonga,
  aes(
    x = hostname,
    y = trafego,
    fill = tipo
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "Trafego medio de rede",
    x = "Servidor",
    y = "Trafego (MB/s)",
    fill = "Tipo"
  ) +
  theme_minimal()

print(graficoRede)


# 20. ANALISE DE PERDA DE PACOTES

graficoPerda <- ggplot(
  dados,
  aes(
    x = dataHora,
    y = rede_perda_pacotes_pct
  )
) +
  geom_line(color = "steelblue") +
  facet_wrap(~ hostname) +
  labs(
    title = "Historico de perda de pacotes",
    x = "Data",
    y = "Perda de pacotes (%)"
  ) +
  theme_minimal()

print(graficoPerda)


# 21. ANALISE DE CONEXOES TCP

conexoes <- select(
  dados,
  idServidor,
  hostname,
  dataHora,
  rede_established,
  rede_time_wait,
  rede_close_wait
)

conexoes <- pivot_longer(
  conexoes,
  cols = c(
    rede_established,
    rede_time_wait,
    rede_close_wait
  ),
  names_to = "estado",
  values_to = "quantidade"
)

agrupados <- group_by(
  conexoes,
  idServidor,
  hostname,
  estado
)

resumoConexoes <- summarise(
  agrupados,
  media = mean(quantidade, na.rm = TRUE),
  .groups = "drop"
)

print(resumoConexoes)

graficoConexoes <- ggplot(
  resumoConexoes,
  aes(
    x = hostname,
    y = media,
    fill = estado
  )
) +
  geom_col(position = "dodge") +
  labs(
    title = "Estados das conexoes TCP",
    x = "Servidor",
    y = "Quantidade media",
    fill = "Estado"
  ) +
  theme_minimal()

print(graficoConexoes)


# 22. ANALISE DO DESVIO PADRAO MOVEL

variabilidade <- select(
  dados,
  idServidor,
  hostname,
  dataHora,
  cpu_percent_dp60,
  ram_percent_dp60,
  disco_percent_dp60
)

variabilidade <- pivot_longer(
  variabilidade,
  cols = c(
    cpu_percent_dp60,
    ram_percent_dp60,
    disco_percent_dp60
  ),
  names_to = "componente",
  values_to = "desvio"
)

graficoVariabilidade <- ggplot(
  variabilidade,
  aes(
    x = dataHora,
    y = desvio,
    color = componente
  )
) +
  geom_line() +
  facet_wrap(~ hostname) +
  labs(
    title = "Variabilidade de utilizacao dos recursos",
    x = "Data",
    y = "Desvio padrao movel",
    color = "Componente"
  ) +
  theme_minimal()

print(graficoVariabilidade)


# 23. RANKING DE CRITICIDADE DOS SERVIDORES

# Manter CPU, RAM e disco no ranking original

baseRanking <- filter(
  criticos,
  componente %in% c("cpu", "ram", "disco")
)

agrupados <- group_by(
  baseRanking,
  idServidor,
  hostname
)

ranking <- summarise(
  agrupados,
  
  indiceCriticidade = if (all(!is.na(percentual))) {
    mean(percentual)
  } else {
    NA_real_
  },
  
  .groups = "drop"
)

ranking <- arrange(
  ranking,
  desc(indiceCriticidade)
)

print(ranking)

View(ranking)

graficoRanking <- ggplot(
  ranking,
  aes(
    x = reorder(hostname, indiceCriticidade),
    y = indiceCriticidade
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Ranking de criticidade dos servidores",
    x = "Servidor",
    y = "Indice de criticidade"
  ) +
  theme_minimal()

print(graficoRanking)




# 24. GERACAO AUTOMATICA DO RELATORIO PDF

if (!requireNamespace("gridExtra", quietly = TRUE)) {
  install.packages("gridExtra")
}

library(gridExtra)
library(grid)

gerarRelatorio <- function() {
  nomeArquivo <- file.path(getwd(), paste0(
    "Relatorio_TrackCommerce_",
    format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), ".pdf"
  ))

  pdf(nomeArquivo, width = 16, height = 10, onefile = TRUE)
  dispositivo <- dev.cur()
  on.exit(dev.off(dispositivo), add = TRUE)

  grid.newpage()
  grid.text("TRACKCOMMERCE", y = 0.85,
            gp = gpar(fontsize = 36, fontface = "bold", col = "#1E3A5F"))
  grid.text("Relatório de Análise Exploratória de Dados", y = 0.75,
            gp = gpar(fontsize = 24))
  grid.text("Monitoramento e manutenção da infraestrutura", y = 0.68,
            gp = gpar(fontsize = 16))
  informacoes <- paste(
    "Data de emissão:", format(Sys.time(), "%d/%m/%Y %H:%M"),
    "\n\nServidores analisados:", length(unique(dados$idServidor)),
    "\n\nRegistros válidos:", nrow(dados),
    "\n\nInício do período:", format(min(dados$dataHora), "%d/%m/%Y %H:%M", tz = "America/Sao_Paulo"),
    "\n\nFim do período:", format(max(dados$dataHora), "%d/%m/%Y %H:%M", tz = "America/Sao_Paulo"),
    "\n\nHorário do período: America/Sao_Paulo",
    "\n\nFonte: AWS S3 - Camada Gold",
    "\n\nLimites provisórios: CPU 90%, RAM 90%, disco 85%, swap 80%"
  )
  grid.text(informacoes, y = 0.36, gp = gpar(fontsize = 16))

  gerarTabela <- function(tabela, titulo) {
    tabela <- as.data.frame(tabela)
    if (nrow(tabela) == 0) return(invisible(NULL))
    for (coluna in names(tabela)) {
      if (is.numeric(tabela[[coluna]])) {
        tabela[[coluna]][!is.finite(tabela[[coluna]])] <- NA
        tabela[[coluna]] <- round(tabela[[coluna]], 2)
      }
    }
    for (inicio in seq(1, nrow(tabela), by = 20)) {
      fim <- min(inicio + 19, nrow(tabela))
      parte <- tabela[inicio:fim, , drop = FALSE]
      grob <- tableGrob(parte, rows = NULL,
        theme = ttheme_minimal(base_size = 9,
          core = list(bg_params = list(fill = c("#F1F5F9", "#FFFFFF"))),
          colhead = list(fg_params = list(col = "white", fontface = "bold"),
                         bg_params = list(fill = "#1E3A5F"))))
      grid.newpage()
      grid.text(paste0(titulo, " (", inicio, "-", fim, "/", nrow(tabela), ")"),
                y = 0.95, gp = gpar(fontsize = 18, fontface = "bold"))
      pushViewport(viewport(y = 0.46, width = 0.96, height = 0.85))
      grob$widths <- unit(rep(1, ncol(grob)), "null")
      grid.draw(grob)
      popViewport()
    }
  }

  gerarTabela(distinct(select(dados, idServidor, hostname)), "Servidores analisados")
  gerarTabela(resumoGlobal, "Utilização média da infraestrutura")
  print(graficoGlobal)
  gerarTabela(select(resumo, -idServidor), "Estatística descritiva por servidor")
  print(graficoComparacao)
  print(graficoBoxplot)
  gerarTabela(select(horarios, -idServidor), "Utilização por horário")
  print(graficoHorarios)
  gerarTabela(select(criticos, -idServidor), "Frequência de capturas críticas")
  print(graficoSobrecargas)

  for (id in unique(dados$idServidor)) {
    servidor <- filter(dados, idServidor == id)
    metricas <- select(servidor, cpu, ram, disco, swap,
      disco_iops_total, disco_latencia_ms, rede_upload_bytes_s,
      rede_download_bytes_s, rede_perda_pacotes_pct)
    if (nrow(metricas) < 2) next
    desvios <- sapply(metricas, sd, na.rm = TRUE)
    metricas <- metricas[, is.finite(desvios) & desvios > 0, drop = FALSE]
    if (ncol(metricas) < 2) next
    correlacao <- cor(metricas, use = "pairwise.complete.obs", method = "pearson")
    nomes <- c(cpu = "CPU", ram = "RAM", disco = "Disco", swap = "Swap",
      disco_iops_total = "IOPS", disco_latencia_ms = "Latência",
      rede_upload_bytes_s = "Upload", rede_download_bytes_s = "Download",
      rede_perda_pacotes_pct = "Perda pct.")
    rownames(correlacao) <- unname(nomes[rownames(correlacao)])
    colnames(correlacao) <- unname(nomes[colnames(correlacao)])
    tabelaCorrelacao <- data.frame(metrica = rownames(correlacao),
      correlacao, check.names = FALSE)
    gerarTabela(tabelaCorrelacao, paste("Correlação de Pearson -", servidor$hostname[1]))
  }

  gerarTabela(select(diario, -idServidor), "Ocupação diária do disco")
  print(graficoDisco)
  gerarTabela(select(latencia, -idServidor), "Latência do disco")
  print(graficoLatencia)
  gerarTabela(select(redeResumo, -idServidor), "Tráfego de rede")
  print(graficoRede)
  print(graficoPerda)
  gerarTabela(select(resumoConexoes, -idServidor), "Conexões TCP")
  print(graficoConexoes)
  print(graficoVariabilidade)
  gerarTabela(select(ranking, -idServidor), "Ranking de criticidade")
  print(graficoRanking)

  invisible(nomeArquivo)
}

arquivoPDF <- gerarRelatorio()
cat("\nRelatório gerado com sucesso!\n", arquivoPDF, "\n")
