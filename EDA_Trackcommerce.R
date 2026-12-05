
# ANALISE EDA - TRACKCOMMERCE
# CAMADAS SILVER E GOLD


# 1. INSTALACAO DAS BIBLIOTECAS

# install.packages(c(
#   "dplyr",
#   "tidyr",
#   "ggplot2",
#   "paws.storage",
#   "jsonlite",
#   "gridExtra"
# ))


# 2. IMPORTACAO DAS BIBLIOTECAS

library(dplyr)
library(tidyr)
library(ggplot2)
library(paws.storage)
library(jsonlite)
library(gridExtra)
library(grid)


# 3. CONEXAO COM AWS S3

s3 <- paws.storage::s3(
  config = list(
    region = "us-east-1"
  )
)

bucket <- "trackcommerce-dashboard-teste"

prefixoSilver <- "track-commerce/silver/"

prefixoGold <- "track-commerce/gold/"


# 4. LISTAGEM DOS ARQUIVOS DO BUCKET

listarArquivos <- function(prefixo) {
  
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
  
  return(chaves)
}


chavesSilver <- listarArquivos(prefixoSilver)

chavesGold <- listarArquivos(prefixoGold)


chavesSilver <- chavesSilver[
  grepl("\\.(csv|json)$", chavesSilver, ignore.case = TRUE)
]

chavesGold <- chavesGold[
  grepl("_metricas\\.json$", chavesGold)
]


cat("\nARQUIVOS SILVER\n")

print(chavesSilver)


cat("\nARQUIVOS GOLD\n")

print(chavesGold)


if (length(chavesSilver) == 0) {
  stop("Nenhum arquivo CSV ou JSON encontrado na Silver")
}

if (length(chavesGold) == 0) {
  stop("Nenhum arquivo de metricas encontrado na Gold")
}


# 5. FUNCOES DE EXTRACAO DOS DADOS

metricasEsperadas <- c(
  "cpu_percent",
  "cpu_percent_dp60",
  "load_1m",
  "qtd_processos",
  "ram_percent",
  "ram_percent_dp60",
  "ram_usada_gb",
  "ram_disponivel_gb",
  "disco_percent",
  "disco_percent_dp60",
  "disco_leitura_bytes_s",
  "disco_escrita_bytes_s",
  "disco_iops_total",
  "disco_latencia_ms",
  "swap_percent",
  "swap_usada_gb",
  "rede_upload_bytes_s",
  "rede_download_bytes_s",
  "rede_perda_pacotes_pct",
  "rede_established",
  "rede_time_wait",
  "rede_close_wait"
)


selecionarHistorico <- function(historico, colunas) {
  
  if (is.null(historico)) {
    return(NULL)
  }
  
  if (!is.data.frame(historico)) {
    return(NULL)
  }
  
  if (!"timestamp" %in% names(historico)) {
    return(NULL)
  }
  
  historico <- select(
    historico,
    any_of(c("timestamp", colunas))
  )
  
  historico <- distinct(historico)
  
  if (anyDuplicated(historico$timestamp) > 0) {
    stop("Historico possui timestamps conflitantes")
  }
  
  return(historico)
}


extrairHistoricos <- function(json) {
  
  cpu <- selecionarHistorico(
    json$cpu$historico,
    c(
      "cpu_percent",
      "cpu_percent_dp60",
      "load_1m",
      "qtd_processos"
    )
  )
  
  ram <- selecionarHistorico(
    json$ram$historico,
    c(
      "ram_percent",
      "ram_percent_dp60",
      "ram_usada_gb",
      "ram_disponivel_gb"
    )
  )
  
  disco <- selecionarHistorico(
    json$disco$historico,
    c(
      "disco_percent",
      "disco_percent_dp60",
      "disco_leitura_bytes_s",
      "disco_escrita_bytes_s",
      "disco_iops_total",
      "disco_latencia_ms"
    )
  )
  
  swap <- selecionarHistorico(
    json$swap$historico,
    c(
      "swap_percent",
      "swap_usada_gb"
    )
  )
  
  rede <- selecionarHistorico(
    json$rede$historico,
    c(
      "rede_upload_bytes_s",
      "rede_download_bytes_s",
      "rede_perda_pacotes_pct",
      "rede_established",
      "rede_time_wait",
      "rede_close_wait"
    )
  )
  
  historicos <- list(
    cpu,
    ram,
    disco,
    swap,
    rede
  )
  
  historicos <- Filter(
    function(x) !is.null(x),
    historicos
  )
  
  if (length(historicos) == 0) {
    return(NULL)
  }
  
  servidor <- Reduce(
    function(x, y) {
      full_join(x, y, by = "timestamp")
    },
    historicos
  )
  
  if (!is.null(json$maquina$identifier)) {
    servidor$idServidor <- json$maquina$identifier
  }
  
  if (!is.null(json$maquina$hostname)) {
    servidor$hostname <- json$maquina$hostname
  }
  
  return(servidor)
}


extrairArquivo <- function(chave) {
  
  arquivo <- s3$get_object(
    Bucket = bucket,
    Key = chave
  )
  
  conteudo <- rawToChar(arquivo$Body)
  
  extensao <- tolower(tools::file_ext(chave))
  
  if (extensao == "csv") {
    
    servidor <- read.csv(
      text = conteudo,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    
  } else if (extensao == "json") {
    
    json <- fromJSON(
      conteudo,
      flatten = TRUE
    )
    
    if (is.data.frame(json)) {
      
      servidor <- json
      
    } else if (
      is.list(json) &&
      !is.null(json$maquina) &&
      !is.null(json$cpu) &&
      is.list(json$cpu) &&
      !is.null(json$cpu$historico)
    ) {
      
      servidor <- extrairHistoricos(json)
      
    } else if (is.data.frame(json$dados)) {
      
      servidor <- json$dados
      
    } else if (is.data.frame(json$metricas)) {
      
      servidor <- json$metricas
      
    } else if (is.data.frame(json$registros)) {
      
      servidor <- json$registros
      
    } else {
      
      servidor <- tryCatch(
        as.data.frame(json),
        error = function(e) NULL
      )
    }
    
    if (
      !is.null(servidor) &&
      is.list(json) &&
      !is.data.frame(json) &&
      !is.null(json$maquina)
    ) {
      
      if (
        !"idServidor" %in% names(servidor) &&
        !is.null(json$maquina$identifier)
      ) {
        servidor$idServidor <- json$maquina$identifier
      }
      
      if (
        !"hostname" %in% names(servidor) &&
        !is.null(json$maquina$hostname)
      ) {
        servidor$hostname <- json$maquina$hostname
      }
    }
    
  } else {
    
    return(NULL)
  }
  
  return(servidor)
}


# 6. PADRONIZACAO DAS COLUNAS

padronizarColunas <- function(servidor) {
  
  equivalencias <- list(
    
    idServidor = c(
      "identifier",
      "uuid",
      "id_servidor",
      "maquina.identifier"
    ),
    
    hostname = c(
      "host",
      "nomeServidor",
      "maquina.hostname"
    ),
    
    timestamp = c(
      "dataHora",
      "data_hora",
      "datetime"
    ),
    
    cpu_percent = c(
      "cpu",
      "cpu.percent"
    ),
    
    ram_percent = c(
      "ram",
      "ram.percent"
    ),
    
    disco_percent = c(
      "disco",
      "disco.percent"
    ),
    
    swap_percent = c(
      "swap",
      "swap.percent"
    )
  )
  
  for (destino in names(equivalencias)) {
    
    if (!destino %in% names(servidor)) {
      
      encontrados <- intersect(
        equivalencias[[destino]],
        names(servidor)
      )
      
      if (length(encontrados) > 0) {
        
        names(servidor)[
          names(servidor) == encontrados[1]
        ] <- destino
      }
    }
  }
  
  obrigatorias <- c(
    "idServidor",
    "hostname",
    "timestamp"
  )
  
  if (!all(obrigatorias %in% names(servidor))) {
    stop("Arquivo sem identificacao ou timestamp")
  }
  
  if (
    !any(metricasEsperadas %in% names(servidor))
  ) {
    stop("Arquivo sem metricas reconhecidas")
  }
  
  for (coluna in metricasEsperadas) {
    
    if (!coluna %in% names(servidor)) {
      servidor[[coluna]] <- NA_real_
    }
    
    servidor[[coluna]] <- suppressWarnings(
      as.numeric(as.character(servidor[[coluna]]))
    )
  }
  
  servidor$idServidor <- as.character(
    servidor$idServidor
  )
  
  servidor$hostname <- as.character(
    servidor$hostname
  )
  
  servidor$timestamp <- as.character(
    servidor$timestamp
  )
  
  servidor <- select(
    servidor,
    all_of(obrigatorias),
    all_of(metricasEsperadas)
  )
  
  return(servidor)
}


# 7. CARREGAMENTO DAS CAMADAS SILVER E GOLD

falhas <- data.frame(
  camada = character(),
  arquivo = character(),
  erro = character()
)

carregarCamada <- function(chaves, camada) {
  
  resultado <- data.frame()
  
  for (chave in chaves) {
    
    servidor <- tryCatch(
      
      {
        tabela <- extrairArquivo(chave)
        
        if (is.null(tabela)) {
          stop("Formato de arquivo nao reconhecido")
        }
        
        tabela <- padronizarColunas(tabela)
        
        tabela$camada <- camada
        
        tabela$arquivoOrigem <- chave
        
        tabela
      },
      
      error = function(e) {
        
        falhas <<- bind_rows(
          falhas,
          data.frame(
            camada = camada,
            arquivo = chave,
            erro = conditionMessage(e)
          )
        )
        
        message(
          "Falha ao carregar ",
          chave,
          ": ",
          conditionMessage(e)
        )
        
        return(NULL)
      }
    )
    
    if (!is.null(servidor)) {
      
      resultado <- bind_rows(
        resultado,
        servidor
      )
      
      print(
        paste(
          "Arquivo carregado:",
          camada,
          chave
        )
      )
    }
  }
  
  return(resultado)
}


dadosSilver <- carregarCamada(
  chavesSilver,
  "Silver"
)

dadosGold <- carregarCamada(
  chavesGold,
  "Gold"
)


if (nrow(dadosSilver) == 0) {
  stop("Nenhum registro compativel carregado da Silver")
}

if (nrow(dadosGold) == 0) {
  stop("Nenhum registro compativel carregado da Gold")
}


# 8. PADRONIZACAO DOS DADOS

converterDataHora <- function(valor) {
  
  valor <- as.character(valor)
  
  valor <- sub("T", " ", valor, fixed = TRUE)
  
  valor <- sub("Z$", "+0000", valor)
  
  valor <- sub(
    "([+-][0-9]{2}):([0-9]{2})$",
    "\\1\\2",
    valor
  )
  
  resultado <- as.POSIXct(
    rep(NA_character_, length(valor)),
    tz = "UTC"
  )
  
  formatos <- c(
    "%Y-%m-%d %H:%M:%OS%z",
    "%Y-%m-%d %H:%M:%OS",
    "%d/%m/%Y %H:%M:%OS"
  )
  
  for (formato in formatos) {
    
    pendentes <- is.na(resultado)
    
    resultado[pendentes] <- suppressWarnings(
      as.POSIXct(
        valor[pendentes],
        format = formato,
        tz = "UTC"
      )
    )
  }
  
  return(resultado)
}


padronizarDados <- function(tabela) {
  
  tabela <- rename(
    tabela,
    dataHora = timestamp,
    cpu = cpu_percent,
    ram = ram_percent,
    disco = disco_percent,
    swap = swap_percent
  )
  
  tabela$dataHora <- converterDataHora(
    tabela$dataHora
  )
  
  tabela <- relocate(
    tabela,
    idServidor,
    hostname,
    dataHora,
    camada,
    cpu,
    ram,
    disco,
    swap
  )
  
  return(tabela)
}


dadosSilver <- padronizarDados(dadosSilver)

dadosGold <- padronizarDados(dadosGold)


# 9. QUALIDADE E TRATAMENTO DOS DADOS

resumirQualidade <- function(tabela, camada) {
  
  colunas <- setdiff(
    names(tabela),
    c("camada", "arquivoOrigem")
  )
  
  base <- select(
    tabela,
    all_of(colunas)
  )
  
  data.frame(
    camada = camada,
    registros = nrow(tabela),
    servidores = length(
      unique(na.omit(tabela$idServidor))
    ),
    duplicatas = sum(duplicated(base)),
    valoresAusentes = sum(is.na(base)),
    datasInvalidas = sum(is.na(tabela$dataHora))
  )
}


qualidade <- bind_rows(
  resumirQualidade(dadosSilver, "Silver"),
  resumirQualidade(dadosGold, "Gold")
)

print(qualidade)


tratarDados <- function(tabela) {
  
  tabela <- select(
    tabela,
    -arquivoOrigem
  )
  
  tabela <- distinct(tabela)
  
  tabela <- filter(
    tabela,
    !is.na(idServidor),
    idServidor != "",
    !is.na(dataHora)
  )
  
  for (componente in c("cpu", "ram", "disco", "swap")) {
    
    valores <- tabela[[componente]]
    
    valores[
      !is.finite(valores) |
        valores < 0 |
        valores > 100
    ] <- NA_real_
    
    tabela[[componente]] <- valores
  }
  
  tabela <- arrange(
    tabela,
    idServidor,
    dataHora
  )
  
  return(tabela)
}


dadosSilver <- tratarDados(dadosSilver)

dadosGold <- tratarDados(dadosGold)


if (
  nrow(dadosSilver) == 0 ||
  nrow(dadosGold) == 0
) {
  stop("Uma das camadas nao possui registros validos")
}


# Identificar registros conflitantes na mesma camada

conflitosSilver <- filter(
  count(dadosSilver, idServidor, dataHora),
  n > 1
)

conflitosGold <- filter(
  count(dadosGold, idServidor, dataHora),
  n > 1
)

print(conflitosSilver)

print(conflitosGold)


if (
  nrow(conflitosSilver) > 0 ||
  nrow(conflitosGold) > 0
) {
  stop(
    paste(
      "Existem capturas conflitantes para o mesmo",
      "servidor e timestamp. Verifique os arquivos."
    )
  )
}


# 10. INTEGRACAO ENTRE SILVER E GOLD

# Priorizar a Silver quando a captura existir nas duas camadas.
# Utilizar a Gold para capturas ausentes na Silver.

chavesCapturasSilver <- distinct(
  select(
    dadosSilver,
    idServidor,
    dataHora
  )
)

goldComplementar <- anti_join(
  dadosGold,
  chavesCapturasSilver,
  by = c("idServidor", "dataHora")
)

dados <- bind_rows(
  dadosSilver,
  goldComplementar
)

dados <- arrange(
  dados,
  idServidor,
  dataHora
)


# Complementar metricas ausentes na Silver com a Gold
# somente quando o servidor e o timestamp coincidirem.

metricasNumericas <- names(dados)[
  sapply(dados, is.numeric)
]

referenciaGold <- select(
  dadosGold,
  idServidor,
  dataHora,
  all_of(metricasNumericas)
)

names(referenciaGold)[
  names(referenciaGold) %in% metricasNumericas
] <- paste0(metricasNumericas, "_gold")


dados <- left_join(
  dados,
  referenciaGold,
  by = c("idServidor", "dataHora")
)

for (coluna in metricasNumericas) {
  
  colunaGold <- paste0(coluna, "_gold")
  
  dados[[coluna]] <- coalesce(
    dados[[coluna]],
    dados[[colunaGold]]
  )
  
  dados[[colunaGold]] <- NULL
}


if (nrow(dados) == 0) {
  stop("Nenhum registro valido encontrado")
}


# Identificacao visual unica dos servidores

identificacao <- distinct(
  select(
    dados,
    idServidor,
    hostname
  )
)

identificacao <- arrange(
  identificacao,
  idServidor
)

identificacao <- distinct(
  identificacao,
  idServidor,
  .keep_all = TRUE
)

identificacao$servidor <- make.unique(
  ifelse(
    is.na(identificacao$hostname) |
      identificacao$hostname == "",
    identificacao$idServidor,
    identificacao$hostname
  )
)

identificacao <- select(
  identificacao,
  idServidor,
  servidor
)

dados <- left_join(
  dados,
  identificacao,
  by = "idServidor"
)

dadosSilver <- left_join(
  dadosSilver,
  identificacao,
  by = "idServidor"
)

dadosGold <- left_join(
  dadosGold,
  identificacao,
  by = "idServidor"
)


# 11. CONHECIMENTO DOS DADOS

head(dados)

tail(dados)

str(dados)

dim(dados)

summary(dados)

names(dados)

length(unique(dados$idServidor))

unique(dados$hostname)

table(dados$servidor)

table(dados$camada)

colSums(is.na(dados))

min(dados$dataHora)

max(dados$dataHora)

View(dadosSilver)

View(dadosGold)

View(dados)


# 12. COMPARACAO ENTRE AS CAMADAS

comparacaoCamadas <- data.frame(
  
  camada = c("Silver", "Gold", "Integrada"),
  
  registros = c(
    nrow(dadosSilver),
    nrow(dadosGold),
    nrow(dados)
  ),
  
  servidores = c(
    length(unique(dadosSilver$idServidor)),
    length(unique(dadosGold$idServidor)),
    length(unique(dados$idServidor))
  )
)

print(comparacaoCamadas)


graficoCamadas <- ggplot(
  comparacaoCamadas,
  aes(
    x = camada,
    y = registros,
    fill = camada
  )
) +
  geom_col() +
  scale_fill_manual(
    values = c(
      Silver = "#94A3B8",
      Gold = "#D4A017",
      Integrada = "#1E3A5F"
    )
  ) +
  labs(
    title = "Quantidade de registros por camada",
    x = "Camada",
    y = "Registros"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(graficoCamadas)


capturasComuns <- inner_join(
  dadosSilver,
  dadosGold,
  by = c("idServidor", "dataHora"),
  suffix = c("_silver", "_gold")
)


mediaSegura <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(NA_real_)
  }
  
  return(mean(x))
}


quantilSeguro <- function(x, probabilidade) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(NA_real_)
  }
  
  return(
    as.numeric(
      quantile(x, probabilidade)
    )
  )
}


consistencia <- data.frame()

for (componente in c("cpu", "ram", "disco", "swap")) {
  
  silver <- capturasComuns[[
    paste0(componente, "_silver")
  ]]
  
  gold <- capturasComuns[[
    paste0(componente, "_gold")
  ]]
  
  validos <- is.finite(silver) & is.finite(gold)
  
  diferencas <- abs(
    silver[validos] - gold[validos]
  )
  
  consistencia <- bind_rows(
    consistencia,
    data.frame(
      componente = componente,
      capturasComparadas = sum(validos),
      diferencaMedia = mediaSegura(diferencas),
      diferencaP95 = quantilSeguro(
        diferencas,
        0.95
      )
    )
  )
}

print(consistencia)


graficoConsistencia <- ggplot(
  consistencia,
  aes(
    x = componente,
    y = diferencaMedia
  )
) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Diferenca entre Silver e Gold",
    subtitle = "Capturas com mesmo servidor e timestamp",
    x = "Componente",
    y = "Diferenca media (pontos percentuais)"
  ) +
  theme_minimal()

print(graficoConsistencia)


# 13. ORGANIZACAO DOS DADOS

longos <- pivot_longer(
  dados,
  cols = c(cpu, ram, disco, swap),
  names_to = "componente",
  values_to = "uso"
)

longosSilver <- pivot_longer(
  dadosSilver,
  cols = c(cpu, ram, disco, swap),
  names_to = "componente",
  values_to = "uso"
)

longosGold <- pivot_longer(
  dadosGold,
  cols = c(cpu, ram, disco, swap),
  names_to = "componente",
  values_to = "uso"
)

head(longos)

View(longos)


# 14. ANALISE GLOBAL DA INFRAESTRUTURA

agrupados <- group_by(
  longos,
  componente
)

resumoGlobal <- summarise(
  agrupados,
  media = mediaSegura(uso),
  .groups = "drop"
)

print(resumoGlobal)


graficoGlobal <- ggplot(
  resumoGlobal,
  aes(
    x = componente,
    y = media
  )
) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Utilizacao media da infraestrutura",
    x = "Componente",
    y = "Utilizacao media (%)"
  ) +
  theme_minimal()

print(graficoGlobal)


# Comparacao das medias da Silver e Gold

longosCamadas <- bind_rows(
  longosSilver,
  longosGold
)

agrupados <- group_by(
  longosCamadas,
  camada,
  componente
)

resumoCamadas <- summarise(
  agrupados,
  media = mediaSegura(uso),
  capturas = sum(!is.na(uso)),
  .groups = "drop"
)

print(resumoCamadas)


graficoMediasCamadas <- ggplot(
  resumoCamadas,
  aes(
    x = componente,
    y = media,
    fill = camada
  )
) +
  geom_col(position = "dodge") +
  scale_fill_manual(
    values = c(
      Silver = "#94A3B8",
      Gold = "#D4A017"
    )
  ) +
  labs(
    title = "Utilizacao media por camada",
    x = "Componente",
    y = "Utilizacao media (%)",
    fill = "Camada"
  ) +
  theme_minimal()

print(graficoMediasCamadas)


# 15. ESTATISTICA DESCRITIVA POR SERVIDOR

agrupados <- group_by(
  longos,
  idServidor,
  servidor,
  componente
)

resumo <- summarise(
  agrupados,
  
  totalCapturas = sum(!is.na(uso)),
  
  media = mediaSegura(uso),
  
  mediana = quantilSeguro(uso, 0.50),
  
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
  
  q1 = quantilSeguro(uso, 0.25),
  
  q3 = quantilSeguro(uso, 0.75),
  
  p95 = quantilSeguro(uso, 0.95),
  
  .groups = "drop"
)

print(resumo)

View(resumo)


# 16. COMPARACAO ENTRE SERVIDORES

graficoComparacao <- ggplot(
  resumo,
  aes(
    x = servidor,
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


# 17. IDENTIFICACAO DE OUTLIERS

graficoBoxplot <- ggplot(
  longos,
  aes(
    x = servidor,
    y = uso,
    fill = servidor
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


# 18. ANALISE DOS HORARIOS CRITICOS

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
  servidor,
  componente,
  hora
)

horarios <- summarise(
  agrupados,
  media = mediaSegura(uso),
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
  geom_point(size = 1) +
  facet_wrap(~ servidor) +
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


# 19. FREQUENCIA DE SOBRECARGAS

# Limites criticos provisorios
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
  servidor,
  componente
)

criticos <- summarise(
  agrupados,
  
  totalCapturas = sum(!is.na(uso)),
  
  capturasCriticas = sum(
    critico,
    na.rm = TRUE
  ),
  
  percentual = if (sum(!is.na(critico)) > 0) {
    mean(critico, na.rm = TRUE) * 100
  } else {
    NA_real_
  },
  
  .groups = "drop"
)

print(criticos)

View(criticos)


graficoSobrecargas <- ggplot(
  criticos,
  aes(
    x = servidor,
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


# 20. CORRELACAO DE PEARSON

servidores <- unique(dados$idServidor)

correlacoes <- list()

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
  
  print(unique(servidor$servidor))
  
  if (nrow(metricas) < 2) {
    print("Dados insuficientes para correlacao")
    next
  }
  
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
  
  correlacao <- suppressWarnings(
    cor(
      metricas,
      use = "pairwise.complete.obs",
      method = "pearson"
    )
  )
  
  correlacoes[[id]] <- correlacao
  
  print(round(correlacao, 2))
}


# 21. TENDENCIA DE SATURACAO DO DISCO

dados$dia <- as.Date(
  dados$dataHora,
  tz = "America/Sao_Paulo"
)

agrupados <- group_by(
  dados,
  idServidor,
  servidor,
  dia
)

diario <- summarise(
  agrupados,
  discoMedio = mediaSegura(disco),
  .groups = "drop"
)

print(diario)


graficoDisco <- ggplot(
  diario,
  aes(
    x = dia,
    y = discoMedio
  )
) +
  geom_line(color = "steelblue") +
  geom_point(color = "steelblue") +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE
  ) +
  geom_hline(
    yintercept = 85,
    color = "red",
    linetype = "dashed"
  ) +
  facet_wrap(~ servidor) +
  labs(
    title = "Tendencia de saturacao do disco",
    x = "Data",
    y = "Ocupacao do disco (%)"
  ) +
  theme_minimal()

print(graficoDisco)


# 22. ANALISE DE LATENCIA DO DISCO

agrupados <- group_by(
  dados,
  idServidor,
  servidor
)

latencia <- summarise(
  agrupados,
  
  latenciaMedia = mediaSegura(
    disco_latencia_ms
  ),
  
  latenciaP95 = quantilSeguro(
    disco_latencia_ms,
    0.95
  ),
  
  iopsMedio = mediaSegura(
    disco_iops_total
  ),
  
  .groups = "drop"
)

print(latencia)


graficoLatencia <- ggplot(
  latencia,
  aes(
    x = servidor,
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


# 23. ANALISE DE TRAFEGO DE REDE

dados$uploadMB <- dados$rede_upload_bytes_s / 1000000

dados$downloadMB <- dados$rede_download_bytes_s / 1000000

agrupados <- group_by(
  dados,
  idServidor,
  servidor
)

redeResumo <- summarise(
  agrupados,
  
  uploadMedio = mediaSegura(
    uploadMB
  ),
  
  downloadMedio = mediaSegura(
    downloadMB
  ),
  
  perdaMedia = mediaSegura(
    rede_perda_pacotes_pct
  ),
  
  conexoesMedias = mediaSegura(
    rede_established
  ),
  
  .groups = "drop"
)

print(redeResumo)

View(redeResumo)


redeLonga <- pivot_longer(
  redeResumo,
  cols = c(
    uploadMedio,
    downloadMedio
  ),
  names_to = "tipo",
  values_to = "trafego"
)


graficoRede <- ggplot(
  redeLonga,
  aes(
    x = servidor,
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


# 24. ANALISE DE PERDA DE PACOTES

graficoPerda <- ggplot(
  dados,
  aes(
    x = dataHora,
    y = rede_perda_pacotes_pct
  )
) +
  geom_line(color = "steelblue") +
  facet_wrap(~ servidor) +
  labs(
    title = "Historico de perda de pacotes",
    x = "Data",
    y = "Perda de pacotes (%)"
  ) +
  theme_minimal()

print(graficoPerda)


# 25. ANALISE DE CONEXOES TCP

conexoes <- select(
  dados,
  idServidor,
  servidor,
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
  servidor,
  estado
)

resumoConexoes <- summarise(
  agrupados,
  media = mediaSegura(quantidade),
  .groups = "drop"
)

print(resumoConexoes)


graficoConexoes <- ggplot(
  resumoConexoes,
  aes(
    x = servidor,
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


# 26. ANALISE DO DESVIO PADRAO MOVEL

# Utilizacao direta dos indicadores processados da Gold

variabilidade <- select(
  dadosGold,
  idServidor,
  servidor,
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
  facet_wrap(~ servidor) +
  labs(
    title = "Variabilidade de utilizacao dos recursos",
    subtitle = "Fonte: camada Gold",
    x = "Data",
    y = "Desvio padrao movel",
    color = "Componente"
  ) +
  theme_minimal()

print(graficoVariabilidade)


# 27. RANKING DE CRITICIDADE DOS SERVIDORES

baseRanking <- filter(
  criticos,
  componente %in% c(
    "cpu",
    "ram",
    "disco"
  )
)

agrupados <- group_by(
  baseRanking,
  idServidor,
  servidor
)

ranking <- summarise(
  agrupados,
  
  indiceCriticidade = if (
    n() == 3 &&
    all(!is.na(percentual))
  ) {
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
    x = reorder(
      servidor,
      indiceCriticidade
    ),
    y = indiceCriticidade
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Ranking de criticidade dos servidores",
    x = "Servidor",
    y = "Indice de criticidade (%)"
  ) +
  theme_minimal()

print(graficoRanking)


# 28. GERACAO AUTOMATICA DO RELATORIO PDF

gerarRelatorio <- function() {
  
  nomeArquivo <- file.path(
    getwd(),
    paste0(
      "Relatorio_TrackCommerce_",
      format(
        Sys.time(),
        "%Y-%m-%d_%H-%M-%S"
      ),
      ".pdf"
    )
  )
  
  pdf(
    nomeArquivo,
    width = 16,
    height = 10,
    onefile = TRUE
  )
  
  dispositivo <- dev.cur()
  
  on.exit(
    dev.off(dispositivo),
    add = TRUE
  )
  
  
  # CAPA DO RELATORIO
  
  grid.newpage()
  
  grid.text(
    "TRACKCOMMERCE",
    y = 0.88,
    gp = gpar(
      fontsize = 36,
      fontface = "bold",
      col = "#1E3A5F"
    )
  )
  
  grid.text(
    "Relatorio de Analise Exploratoria de Dados",
    y = 0.79,
    gp = gpar(fontsize = 24)
  )
  
  grid.text(
    "Monitoramento e manutencao da infraestrutura",
    y = 0.73,
    gp = gpar(fontsize = 16)
  )
  
  grid.text(
    "Integracao das camadas Silver e Gold",
    y = 0.67,
    gp = gpar(
      fontsize = 18,
      fontface = "bold"
    )
  )
  
  informacoes <- paste(
    
    "Data de emissao:",
    format(
      Sys.time(),
      "%d/%m/%Y %H:%M",
      tz = "America/Sao_Paulo"
    ),
    
    "\n\nServidores analisados:",
    length(unique(dados$idServidor)),
    
    "\n\nRegistros Silver:",
    nrow(dadosSilver),
    
    "\n\nRegistros Gold:",
    nrow(dadosGold),
    
    "\n\nRegistros integrados:",
    nrow(dados),
    
    "\n\nCapturas comuns entre as camadas:",
    nrow(capturasComuns),
    
    "\n\nArquivos com falha de leitura:",
    nrow(falhas),
    
    "\n\nInicio do periodo:",
    format(
      min(dados$dataHora),
      "%d/%m/%Y %H:%M",
      tz = "America/Sao_Paulo"
    ),
    
    "\n\nFim do periodo:",
    format(
      max(dados$dataHora),
      "%d/%m/%Y %H:%M",
      tz = "America/Sao_Paulo"
    ),
    
    "\n\nFonte: AWS S3 - Silver e Gold",
    
    "\n\nLimites provisorios: CPU 90%, RAM 90%, disco 85%, swap 80%"
  )
  
  grid.text(
    informacoes,
    y = 0.32,
    gp = gpar(fontsize = 13)
  )
  
  
  # FUNCAO PARA GERAR TABELAS
  
  gerarTabela <- function(tabela, titulo) {
    
    tabela <- as.data.frame(tabela)
    
    if (nrow(tabela) == 0) {
      return(invisible(NULL))
    }
    
    for (coluna in names(tabela)) {
      
      if (is.numeric(tabela[[coluna]])) {
        
        tabela[[coluna]][
          !is.finite(tabela[[coluna]])
        ] <- NA
        
        tabela[[coluna]] <- round(
          tabela[[coluna]],
          2
        )
      }
      
      if (is.character(tabela[[coluna]])) {
        
        tabela[[coluna]] <- vapply(
          tabela[[coluna]],
          function(valor) {
            
            if (is.na(valor)) {
              return("NA")
            }
            
            paste(
              strwrap(valor, width = 30),
              collapse = "\n"
            )
          },
          character(1)
        )
      }
    }
    
    for (inicio in seq(
      1,
      nrow(tabela),
      by = 15
    )) {
      
      fim <- min(
        inicio + 14,
        nrow(tabela)
      )
      
      parte <- tabela[
        inicio:fim,
        ,
        drop = FALSE
      ]
      
      grob <- tableGrob(
        parte,
        rows = NULL,
        theme = ttheme_minimal(
          base_size = 9,
          
          core = list(
            bg_params = list(
              fill = c(
                "#F1F5F9",
                "#FFFFFF"
              )
            )
          ),
          
          colhead = list(
            fg_params = list(
              col = "white",
              fontface = "bold"
            ),
            bg_params = list(
              fill = "#1E3A5F"
            )
          )
        )
      )
      
      grid.newpage()
      
      grid.text(
        paste0(
          titulo,
          " (",
          inicio,
          "-",
          fim,
          "/",
          nrow(tabela),
          ")"
        ),
        y = 0.95,
        gp = gpar(
          fontsize = 18,
          fontface = "bold"
        )
      )
      
      pushViewport(
        viewport(
          y = 0.46,
          width = 0.96,
          height = 0.85
        )
      )
      
      grob$widths <- unit(
        rep(1, ncol(grob)),
        "null"
      )
      
      grid.draw(grob)
      
      popViewport()
    }
  }
  
  
  # METODOLOGIA
  
  grid.newpage()
  
  grid.text(
    "Metodologia de integracao",
    y = 0.90,
    gp = gpar(
      fontsize = 24,
      fontface = "bold"
    )
  )
  
  metodologia <- paste(
    "1. Extracao dos arquivos Silver e Gold do AWS S3.",
    "\n\n2. Padronizacao dos identificadores e timestamps.",
    "\n\n3. Tratamento de duplicatas e percentuais invalidos.",
    "\n\n4. Priorizacao das capturas da Silver.",
    "\n\n5. Complementacao com capturas ausentes da Gold.",
    "\n\n6. Complementacao de metricas ausentes por UUID e timestamp.",
    "\n\n7. Comparacao estatistica entre as duas camadas.",
    "\n\n8. Analise exploratoria da base integrada.",
    "\n\n9. Analise do desvio padrao movel diretamente da Gold.",
    "\n\nNota: a integracao pressupoe metricas com mesma unidade",
    "\ne significado nas duas camadas."
  ) 
  
  grid.text(
    metodologia,
    x = 0.08,
    y = 0.47,
    just = "left",
    gp = gpar(fontsize = 16)
  )
  
  
  # QUALIDADE DOS DADOS
  
  gerarTabela(
    qualidade,
    "Qualidade dos dados antes do tratamento"
  )
  
  gerarTabela(
    falhas,
    "Arquivos com falha de leitura"
  )
  
  
  # COMPARACAO SILVER E GOLD
  
  gerarTabela(
    comparacaoCamadas,
    "Comparacao entre as camadas"
  )
  
  print(graficoCamadas)
  
  gerarTabela(
    consistencia,
    "Consistencia entre Silver e Gold"
  )
  
  print(graficoConsistencia)
  
  gerarTabela(
    resumoCamadas,
    "Utilizacao media por camada"
  )
  
  print(graficoMediasCamadas)
  
  
  # SERVIDORES ANALISADOS
  
  gerarTabela(
    distinct(
      select(
        dados,
        idServidor,
        servidor
      )
    ),
    "Servidores analisados"
  )
  
  
  # ANALISE GLOBAL
  
  gerarTabela(
    resumoGlobal,
    "Utilizacao media da infraestrutura"
  )
  
  print(graficoGlobal)
  
  
  # ESTATISTICA DESCRITIVA
  
  gerarTabela(
    select(
      resumo,
      -idServidor
    ),
    "Estatistica descritiva por servidor"
  )
  
  print(graficoComparacao)
  
  print(graficoBoxplot)
  
  
  # HORARIOS CRITICOS
  
  gerarTabela(
    select(
      horarios,
      -idServidor
    ),
    "Utilizacao por horario"
  )
  
  print(graficoHorarios)
  
  
  # SOBRECARGAS
  
  gerarTabela(
    select(
      criticos,
      -idServidor
    ),
    "Frequencia de capturas criticas"
  )
  
  print(graficoSobrecargas)
  
  
  # CORRELACAO DE PEARSON
  
  nomesMetricas <- c(
    cpu = "CPU",
    ram = "RAM",
    disco = "Disco",
    swap = "Swap",
    disco_iops_total = "IOPS",
    disco_latencia_ms = "Latencia",
    rede_upload_bytes_s = "Upload",
    rede_download_bytes_s = "Download",
    rede_perda_pacotes_pct = "Perda pct."
  )
  
  for (id in names(correlacoes)) {
    
    correlacao <- correlacoes[[id]]
    
    rownames(correlacao) <- unname(
      nomesMetricas[rownames(correlacao)]
    )
    
    colnames(correlacao) <- unname(
      nomesMetricas[colnames(correlacao)]
    )
    
    tabelaCorrelacao <- data.frame(
      metrica = rownames(correlacao),
      correlacao,
      check.names = FALSE
    )
    
    servidor <- filter(
      dados,
      idServidor == id
    )
    
    gerarTabela(
      tabelaCorrelacao,
      paste(
        "Correlacao de Pearson -",
        servidor$servidor[1]
      )
    )
  }
  
  
  # SATURACAO DO DISCO
  
  gerarTabela(
    select(
      diario,
      -idServidor
    ),
    "Ocupacao diaria do disco"
  )
  
  print(graficoDisco)
  
  
  # LATENCIA
  
  gerarTabela(
    select(
      latencia,
      -idServidor
    ),
    "Latencia do disco"
  )
  
  print(graficoLatencia)
  
  
  # REDE
  
  gerarTabela(
    select(
      redeResumo,
      -idServidor
    ),
    "Trafego de rede"
  )
  
  print(graficoRede)
  
  print(graficoPerda)
  
  
  # CONEXOES TCP
  
  gerarTabela(
    select(
      resumoConexoes,
      -idServidor
    ),
    "Conexoes TCP"
  )
  
  print(graficoConexoes)
  
  
  # VARIABILIDADE
  
  print(graficoVariabilidade)
  
  
  # RANKING DE CRITICIDADE
  
  gerarTabela(
    select(
      ranking,
      -idServidor
    ),
    "Ranking de criticidade"
  )
  
  print(graficoRanking)
  
  
  # ENCERRAMENTO
  
  grid.newpage()
  
  grid.text(
    "TRACKCOMMERCE",
    y = 0.65,
    gp = gpar(
      fontsize = 36,
      fontface = "bold",
      col = "#1E3A5F"
    )
  )
  
  grid.text(
    "Analise Exploratoria de Dados",
    y = 0.55,
    gp = gpar(fontsize = 22)
  )
  
  grid.text(
    "AWS S3 - Silver e Gold",
    y = 0.47,
    gp = gpar(fontsize = 18)
  )
  
  grid.text(
    "Relatorio gerado automaticamente em R",
    y = 0.35,
    gp = gpar(fontsize = 14)
  )
  
  return(invisible(nomeArquivo))
}


# 29. EXECUCAO DO RELATORIO

arquivoPDF <- gerarRelatorio()

cat(
  "\nRelatorio gerado com sucesso!\n",
  arquivoPDF,
  "\n"
)
