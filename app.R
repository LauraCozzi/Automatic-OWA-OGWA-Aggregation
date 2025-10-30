library(shiny)
library(readxl)
library(sf)
library(shinyWidgets)
library(ggplot2)
library(geosphere)
library(GWmodel)
library(PerformanceAnalytics)
library(ggpubr)
library(Compind)
library(dplyr)

options(shiny.maxRequestSize = 100 * 1024^2)  # 100 MB

ui <- fluidPage(
  
  # CSS personalizado
  tags$head(
    tags$style(HTML("
      h2 {
        color: #0056b3; /* azul escuro para o título */
        font-weight: bold;
      }
      .nav-tabs > li > a {
        color: #0056b3; /* cor azul para texto das abas */
      }
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:focus,
      .nav-tabs > li.active > a:hover {
        background-color: #e6f0ff; /* fundo azul claro para aba ativa */
        color: #003d80;
        border: 1px solid #003d80;
      }
    "))
  ),
  
  titlePanel("Automatic OWA-OGWA Aggregation"),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      wellPanel(
        h4("📂 Upload de Arquivos"),
        fileInput("xlsxFile", "Escolha o arquivo CSV de dados", accept = ".csv"),
        textOutput("xlsxFileName"),
        fileInput(
          "shpFiles",
          "Escolha os arquivos do Shapefile",
          accept = c(".shp", ".shx", ".dbf", ".prj"),
          multiple = TRUE
        ),
        textOutput("shpFileName")
      ),
      wellPanel(
        h4("⚙️ Configurações da Análise"),
        pickerInput(
          inputId = "subindicadores",
          label = "Subindicadores disponíveis",
          choices = NULL,
          multiple = TRUE,
          options = list(`live-search` = TRUE)
        ),
        selectInput(
          inputId = "variavel_controle",
          label = "Variável de controle",
          choices = NULL
        ),
        selectInput(
          inputId = "variavel_merge_shp",
          label = "Variável para merge SHP",
          choices = NULL
        ),
        br(),
        actionButton(inputId = "encontrar_indicador_composto", label = "Calcular Indicador Composto", class = "btn btn-primary btn-block")
      )
    ),
    
    mainPanel(
      width = 8,
      tabsetPanel(
        tabPanel("📄 Visualização do Arquivo",
                 br(),
                 #h4("Conteúdo do Arquivo CSV:"),
                 tableOutput("xlsxTable")
        ),
        tabPanel("Gráfico 1 - Matriz de Correlação",
                 br(),
                 plotOutput("correlationPlot", width = "100%", height = "600px")
        ),
        tabPanel("Gráfico 2 - Medidas Atípicas",
                 br(),
                 plotOutput("scatterplot", width = "100%", height = "600px")
        ),
        tabPanel("Gráfico 3 - Poder Explicativo",
                 br(),
                 plotOutput("correlation_plot", width = "100%", height = "600px")
        ),
        tabPanel("Gráfico 4 - Poder Discriminatório (Entropia)",
                 br(),
                 plotOutput("histograma", width = "100%", height = "600px")
        ),
        tabPanel("Gráfico 5 - Mapa - Shapefile",
                 br(),
                 plotOutput("shape_grafico", width = "100%", height = "600px")
        ),
        tabPanel("✅ Resultado do Cálculo",
                 br(),
                 h4("Resultado Final:"),
                 tableOutput("resultado_calculo")
        )
      )
    )
  )
)


plot_mapa_tematico <- function(brasil_dados, coluna_valor = "valor", 
                               titulo = "Indicador por Estado - Brasil",
                               subtitulo = "Escala monocromática (azul)",
                               legenda = "Indicador") {
  
  figure <- ggplot(brasil_dados) +
    geom_sf(aes(fill = .data[[coluna_valor]]), color = "white", size = 0.2) +
    scale_fill_gradient(
      low = "#deebf7",   # azul claro
      high = "#08306b",  # azul escuro
      name = legenda
    ) +
    theme_minimal() +
    labs(
      title = titulo,
      subtitle = subtitulo,
      caption = "Fonte: Dados de Laura Cozzi Ribeiro"
    ) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank()
    )
}

server <- function(input, output, session) {
  
  dados_xlsx <- reactive({
    req(input$xlsxFile)
    read.csv2(input$xlsxFile$datapath, stringsAsFactors = FALSE)
  })
  
  observeEvent(input$encontrar_indicador_composto, {
    
    # Ler os dados do arquivo XLSX
    # Read data from the XLSX file
    xlsx_data <- read.csv2(input$xlsxFile$datapath)
    
    # Selecionar as colunas correspondentes aos subindicadores
    # Select the columns corresponding to the sub-indicators
    selected_data <- xlsx_data[, input$subindicadores, drop = FALSE]
    
    # Variável de controle
    # Control variable
    control_column <- xlsx_data[[input$variavel_controle]]
    #matrix_data <- cbind(selected_data, Controle = control_column)
    #matrix_data <- as.matrix(matrix_data)
    
    merge_column <- xlsx_data[[input$variavel_merge_shp]]
    
    # Transforma os dados em matriz
    # # Convert data into a matrix
    matrix_data <- as.matrix(selected_data)
    
    # Calcula a correlação para manter tudo positivo
    # Calculate the correlation to keep everything positive
    for (col in input$subindicadores) {
      correlation <- cor(matrix_data[, col], control_column, use = "complete.obs")
      if (correlation < 0) {
        matrix_data[, col] <- matrix_data[, col] * -1
      }
    }
    
    matrix_data_control <- cbind(matrix_data, Controle = control_column)
    
    # Normalizar os valores usando Min-Max
    # Normalize values using Min-Max
    normalize <- function(x) {
      (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
    }
    
    # Aplicar a normalização em toda a matriz
    # Apply normalization to the entire matrix
    matrix_data <- apply(matrix_data, 2, normalize)
    matrix_data_normalize <- matrix_data
    matrix_grafico_correlacao <- apply(matrix_data_control, 2, normalize)
    
    # Aplicar a transposição da matriz
    # Apply matrix transposition
    matrix_data <- t(matrix_data)
    
    # Ordenar as colunas
    # Sort the columns
    matrix_data <- apply(matrix_data, 2, sort, decreasing = TRUE)
    
    # Calcular todos os pesos possíveis
    # Calculate all possible weights
    quantidade_linhas <- nrow(matrix_data)
    pesos <- list()
    lista_quantidade_linhas = list()
    
    for (i in quantidade_linhas:1) {
      pesos[[quantidade_linhas - i + 1]] <- 1 / i 
      lista_quantidade_linhas[[quantidade_linhas - i + 1]] <- i
    }
    
    print("Pesos")
    print(pesos)
    print("Linhas respectivas")
    print(lista_quantidade_linhas)
    
    #####################################################################################
    ##### Cálculo de todos os possíveis indicadores com ênfases positiva e negativa #####
    #####################################################################################
    
    #####################################################################################
    ##### Calculation of all possible indicators with positive and negative emphasis ####
    #####################################################################################
    
    # Indicadores Compostos -> Ênfase Positiva
    # Calcula todos os possíveis indicadores compostos com ênfase positiva
    # Composite Indicators -> Positive Emphasis
    # Calculate all possible composite indicators with positive emphasis
    matrix_data_modificada <- matrix_data
    ic_positivos <- list()
    print("Dados Completos")
    print(matrix_data)
    
    for (i in seq_along(pesos)) {
      
      print("Index")
      print(i)
      peso <- pesos[i]
      peso <- as.numeric(peso)
      print("Peso atual")
      print(peso)
      
      linha <- lista_quantidade_linhas[i]
      linha <- as.numeric(linha)
      print("Quantidade de linhas")
      print(linha)
      
      # Retorna as primeiras n linha = exclui as últimas
      # Return the first n rows = exclude the last ones
      matrix_data_modificada <- head(matrix_data, linha)
      print(matrix_data_modificada)
      
      # Multplica pelo peso
      # Multiply by the weight
      print("Matriz multiplicada pelo peso")
      matrix_data_modificada <- matrix_data_modificada * peso
      print(matrix_data_modificada)
      
      # IC
      print("Indicador Composto")
      somas_colunas <- colSums(matrix_data_modificada)
      print(somas_colunas)
      
      # Adiciona a lista dos IC com peso i na lista
      # Add the list of ICs with weight i to the list
      ic_positivos[[length(ic_positivos) + 1]] <- somas_colunas
    }
    
    print("Indicadores compostos: POSITIVOS")
    print(ic_positivos)
    
    # Indicadores Compostos -> Ênfase Negativa
    # Calcula todos os possíveis indicadores compostos com ênfase negativa
    # Composite Indicators -> Negative Emphasis
    # Calculate all possible composite indicators with negative emphasis
    matrix_data_modificada <- matrix_data
    ic_negativos <- list()
    print("Dados Completos")
    print(matrix_data)
    
    for (i in seq_along(pesos)) {
      
      print("Index")
      print(i)
      peso <- pesos[i]
      peso <- as.numeric(peso)
      print("Peso atual")
      print(peso)
      
      linha <- lista_quantidade_linhas[i]
      linha <- as.numeric(linha)
      print("Quantidade de linhas")
      print(linha)
      
      # Retorna as últimas n linha = exclui as primeiras
      # Return the last n rows = exclude the first ones
      matrix_data_modificada <- tail(matrix_data, linha)
      print(matrix_data_modificada)
      
      # Multplica pelo peso
      # Multiply by the weight
      print("Matriz multiplicada pelo peso")
      matrix_data_modificada <- matrix_data_modificada * peso
      print(matrix_data_modificada)
      
      # IC
      print("Indicador Composto")
      somas_colunas <- colSums(matrix_data_modificada)
      print(somas_colunas)
      
      # Adiciona a lista dos IC com peso i na lista
      # Add the list of ICs with weight i to the list
      ic_negativos[[length(ic_negativos) + 1]] <- somas_colunas
    }
    
    print("Indicadores compostos: NEGATIVOS")
    print(ic_negativos)
    
    ################################
    #### Métricas de qualidade #####
    ################################
    
    ################################
    #### Quality Metrics #####
    ################################
    
    control_column <- as.numeric(control_column)
    print("Variável de Controle")
    print(control_column)
    
    # Poder explicativo - Correlação entre a variável de controle e o Indicador Composto
    # Explanatory power - Correlation between the control variable and the Composite Indicator
    lista_poder_explicativo_positivo <- list()
    lista_poder_explicativo_negativo <- list()
    
    print("Calcula poder explicativo positivo")
    
    for (i in seq_along(ic_positivos)) {
      ic <- ic_positivos[[i]]
      print(ic)
      print(" ")
      lista_poder_explicativo_positivo[i] <- cor(ic, control_column, method = "spearman")
    }
    
    for (i in seq_along(ic_negativos)) {
      ic <- ic_negativos[[i]]
      print(ic)
      print(" ")
      lista_poder_explicativo_negativo[i] <- cor(ic, control_column, method = "spearman")
    }
    
    print("Poder Explicativo:")
    print(lista_poder_explicativo_positivo)
    print(lista_poder_explicativo_negativo)
    
    # Poder Informacional - Media da correlação ao quadrado entre a variável de controle e o Indicador Composto
    # Informational power - Mean of the squared correlation between the control variable and the Composite Indicator
    lista_poder_informacional_positivo <- list()
    lista_poder_informacional_negativo <- list()
    quantidade_subindicadores <- nrow(matrix_data)
    
    for (i in seq_along(ic_positivos)) {
      ic <- ic_positivos[[i]]
      print(ic)
      print(" ")
      soma <- 0
      
      for (j in 1:nrow(matrix_data)) {
        subindicador <- matrix_data[j, ]
        print(subindicador)
        
        covariancia <- cov(ic, subindicador)
        print("Covariância")
        print(covariancia)
        
        variancia_ic <- var(ic)
        variancia_sub <- var(subindicador)
        resultado <- covariancia / sqrt(variancia_ic * variancia_sub)
        print("Resultado")
        print(resultado)
        
        resultado_quadrado <- resultado^2
        soma <- soma + resultado_quadrado
      }
      
      ave <- soma / quantidade_subindicadores
      lista_poder_informacional_positivo[i] <- ave
    }
    
    # Negativo
    
    for (i in seq_along(ic_negativos)) {
      ic <- ic_negativos[[i]]
      print(ic)
      print(" ")
      soma <- 0
      
      for (j in 1:nrow(matrix_data)) {
        subindicador <- matrix_data[j, ]
        print(subindicador)
        
        covariancia <- cov(ic, subindicador)
        print("Covariância")
        print(covariancia)
        
        variancia_ic <- var(ic)
        variancia_sub <- var(subindicador)
        resultado <- covariancia / sqrt(variancia_ic * variancia_sub)
        print("Resultado")
        print(resultado)
        
        resultado_quadrado <- resultado^2
        soma <- soma + resultado_quadrado
      }
      
      ave <- soma / quantidade_subindicadores
      lista_poder_informacional_negativo[i] <- ave
    }
    
    print("Poder Informacional:")
    print(lista_poder_informacional_positivo)
    print(lista_poder_informacional_negativo)
    
    # Porentagem de Dados atípicos - distância de Mahalanobis
    # Percentage of Outlier Data - Mahalanobis distance
    lista_dados_atipicos_positivo <- list()
    lista_dados_atipicos_negativo <- list()
    # Positivo
    for (i in seq_along(ic_positivos)) {
      
      ic <- ic_positivos[[i]]

      data <- data.frame(Coluna1 = ic, Coluna2 = control_column)
      colnames(data) <- c("OWA", "V_Controle")
      
      # Finding the center point
      data.center = colMeans(data)
      
      # # Finding the covariance matrix
      data.cov = cov(data)
      
      # Ellipse radius from Chi-Sqaure distrubiton
      rad  = qchisq(p = 0.95 , df = ncol(data))
      
      # Square root of Chi-Square value
      rad  = sqrt(rad)
      
      # Finding ellipse coordiantes
      ellipse <- car::ellipse(center = data.center , shape = data.cov , radius = rad ,
                              segments = 150 , draw = FALSE)
      
      # Ellipse coordinates names should be same with air data set
      ellipse <- as.data.frame(ellipse)
      colnames(ellipse) <- colnames(data)
      
      data.cov <- data.cov + diag(nrow(data.cov)) * 1e-6
      
      # # Finding distances
      distances <- mahalanobis(x = data , center = data.center , cov = data.cov)
      
      # Cutoff value for ditances from Chi-Sqaure Dist.
      # with p = 0.95 df = 2 which in ncol(air)
      cutoff <- qchisq(p = 0.95 , df = ncol(data))
      
      # Display observation whose distance greater than cutoff value
      data[distances > cutoff ,]
      
      outliers = nrow(data[distances > cutoff ,])
      outliers = outliers / length(ic)
      
      print(outliers)
      lista_dados_atipicos_positivo[i] <- outliers
      
    }
    
    # Negativo
    for (i in seq_along(ic_negativos)) {
      
      ic <- ic_negativos[[i]]
      #print(ic)
      
      data <- data.frame(Coluna1 = ic, Coluna2 = control_column)
      colnames(data) <- c("OWA", "V_Controle")
      
      # Finding the center point
      data.center = colMeans(data)
      
      # # Finding the covariance matrix
      data.cov = cov(data)
      
      # Ellipse radius from Chi-Sqaure distrubiton
      rad  = qchisq(p = 0.95 , df = ncol(data))
      
      # Square root of Chi-Square value
      rad  = sqrt(rad)
      
      # Finding ellipse coordiantes
      ellipse <- car::ellipse(center = data.center , shape = data.cov , radius = rad ,
                              segments = 150 , draw = FALSE)
      
      # Ellipse coordinates names should be same with air data set
      ellipse <- as.data.frame(ellipse)
      colnames(ellipse) <- colnames(data)
      
      data.cov <- data.cov + diag(nrow(data.cov)) * 1e-6
      
      # # Finding distances
      distances <- mahalanobis(x = data , center = data.center , cov = data.cov)
      
      # Cutoff value for ditances from Chi-Sqaure Dist.
      # with p = 0.95 df = 2 which in ncol(air)
      cutoff <- qchisq(p = 0.95 , df = ncol(data))
      
      # Display observation whose distance greater than cutoff value
      data[distances > cutoff ,]
      
      outliers = nrow(data[distances > cutoff ,])
      outliers = outliers / length(ic)
      
      print(outliers)
      lista_dados_atipicos_negativo[i] <- outliers
      
    }
    
    # Entropia
    # Entropy
    lista_entropia_positivo <- list()
    lista_entropia_negativo <- list()
    # Positivo
    for (i in seq_along(ic_positivos)) {
      ic <- ic_positivos[[i]]
      
      scores <- sort(ic)  # Ordena os valores # Sort the values
      n <- length(scores)
      
      # Define a distribuição ideal linearmente espaçada
      # Define the ideal linearly spaced distribution
      entropia_ideal <- seq(min(scores), max(scores), length.out = n)
      
      # Calcula a diferença absoluta entre os scores e a distribuição ideal
      # Calculate the absolute difference between the scores and the ideal distribution
      absolute_difference <- abs(scores - entropia_ideal)
      system_entropy <- sum(absolute_difference)
      
      # Define o sistema de máxima entropia (todos valores mínimos, exceto o último)
      # Define the maximum entropy system (all values minimum, except for the last one)
      max_entropy_system <- rep(min(scores), n)
      max_entropy_system[n] <- max(scores)
      
      # Calcula a diferença absoluta para o sistema de máxima entropia
      # Calculate the absolute difference for the maximum entropy system
      max_entropy_difference <- abs(max_entropy_system - entropia_ideal)
      max_entropy <- sum(max_entropy_difference)
      
      # Se max_entropy for 0, retorna 0 diretamente
      # If max_entropy is 0, return 0 directly
      if (max_entropy == 0) {
        entropia = 0
        # Retorna a entropia normalizada
        # Return the normalized entropy
      } else {
        entropia = 1 - (system_entropy / max_entropy)
      }
      
      lista_entropia_positivo[i] <- entropia
    }
    
    # Negativo
    for (i in seq_along(ic_negativos)) {
      ic <- ic_negativos[[i]]
      
      scores <- sort(ic)  # Ordena os valores # Sort the values
      n <- length(scores)
      
      # Define a distribuição ideal linearmente espaçada
      # Define the ideal linearly spaced distribution
      entropia_ideal <- seq(min(scores), max(scores), length.out = n)
      
      # Calcula a diferença absoluta entre os scores e a distribuição ideal
      # Calculate the absolute difference between the scores and the ideal distribution
      absolute_difference <- abs(scores - entropia_ideal)
      system_entropy <- sum(absolute_difference)
      
      # Define o sistema de máxima entropia (todos valores mínimos, exceto o último)
      # Define the maximum entropy system (all values minimum, except for the last one)
      max_entropy_system <- rep(min(scores), n)
      max_entropy_system[n] <- max(scores)
      
      # Calcula a diferença absoluta para o sistema de máxima entropia
      # Calculate the absolute difference for the maximum entropy system
      max_entropy_difference <- abs(max_entropy_system - entropia_ideal)
      max_entropy <- sum(max_entropy_difference)
      
      # Se max_entropy for 0, retorna 0 diretamente
      # If max_entropy is 0, return 0 directly
      if (max_entropy == 0) {
        entropia = 0
        # Retorna a entropia normalizada
        # Return the normalized entropy
      } else {
        entropia = 1 - (system_entropy / max_entropy)
      }
      
      lista_entropia_negativo[i] <- entropia
    }
    
    print(lista_entropia_positivo)
    print(lista_entropia_negativo)
    
    # https://estatisticafacil.org/regra-empirica-do-desvio-padrao/
    # Calcular o desvio padrão da mesma medidade de teste para todos 
    # No final terei 4 desvios padrões 
    # Calculate the standard deviation of the same test measure for all
    # In the end, I will have 4 standard deviations
    print("Calculo Desvio Padrão")
    # Desvio padrão -> Poder Informacional
    # Standard Deviation -> Informational Power
    lista_poder_informacional <- append(lista_poder_informacional_positivo, lista_poder_informacional_negativo)
    vetor_poder_informacional <- unlist(lista_poder_informacional)
    desvio_padrao_poder_informacional <- sd(vetor_poder_informacional)
    media_poder_informacional <- mean(vetor_poder_informacional)
    print(desvio_padrao_poder_informacional)
    print(media_poder_informacional)
    
    # Desvio Padrão -> Poder explicativo
    # Standard Deviation -> Explanatory Power
    lista_poder_explicativo <- append(lista_poder_explicativo_positivo, lista_poder_explicativo_negativo)
    vetor_poder_explicativo <- unlist(lista_poder_explicativo)
    desvio_padrao_poder_explicativo <- sd(vetor_poder_explicativo)
    media_poder_explicativo <- mean(vetor_poder_explicativo)
    print(desvio_padrao_poder_explicativo)
    print(media_poder_explicativo)
    
    # Desvio Padrão -> Outlier
    # Standard Deviation -> Outlier
    lista_dados_atipicos <- append(lista_dados_atipicos_positivo, lista_dados_atipicos_negativo)
    vetor_dados_atipicos <- unlist(lista_dados_atipicos)
    desvio_padrao_dados_atipicos <- sd(vetor_dados_atipicos)
    media_dados_atipicos <- mean(vetor_dados_atipicos)
    print(desvio_padrao_dados_atipicos)
    print(media_dados_atipicos)
    
    # Desvio Padrão -> Entropia
    # Standard Deviation -> Entropy
    lista_entropia <- append(lista_entropia_positivo, lista_entropia_negativo)
    vetor_entropia <- unlist(lista_entropia)
    desvio_padrao_entropia <- sd(vetor_entropia)
    media_entropia <- mean(vetor_entropia)
    print(desvio_padrao_entropia)
    print(media_entropia)
    
    ########################################################################################################################
    ##### Verificação do melhor indicador composto baseado no cálculo de desvio padrão em cima dos testes de qualidade #####
    ########################################################################################################################
    
    ########################################################################################################################
    ### Verification of the best composite indicator based on the standard deviation calculation over the quality tests ####
    ########################################################################################################################
    
    
    # Poor vai ser todo valor inferior a (media menos um desvio padrão) 
    # Good vai ser todo valor acima de (media mais um desvio padrão) 
    # o restante, equivalente a 68% dos dados vai ser neutral
    # Poor will be any value below (mean minus one standard deviation)
    # Good will be any value above (mean plus one standard deviation)
    # The rest, equivalent to 68% of the data, will be neutral
    
    # Classificação dos testes de qualidade baseado no desvio padrão
    # Poder informacional
    # Classification of quality tests based on standard deviation
    # Informational power
    lista_classificacao_poder_informacional <- list()
    for (i in seq_along(lista_poder_informacional)) {
      
      poder_informacional <- lista_poder_informacional[[i]]
      
      if (poder_informacional < media_poder_informacional - desvio_padrao_poder_informacional) {
        classificacao <- -1
      } else if (poder_informacional > media_poder_informacional + desvio_padrao_poder_informacional) {
        classificacao <- 1
      } else {
        classificacao <- 0
      }
      
      lista_classificacao_poder_informacional[i] <- classificacao
      
    }
    print(lista_classificacao_poder_informacional)
    
    # Poder Explicativo
    # Explanatory power
    lista_classificacao_poder_explicativo <- list()
    for (i in seq_along(lista_poder_explicativo)) {
      
      poder_explicativo <- lista_poder_explicativo[[i]]
      
      if (poder_explicativo < media_poder_explicativo - desvio_padrao_poder_explicativo) {
        classificacao <- -1
      } else if (poder_explicativo > media_poder_explicativo + desvio_padrao_poder_explicativo) {
        classificacao <- 1
      } else {
        classificacao <- 0
      }
      
      lista_classificacao_poder_explicativo[i] <- classificacao
      
    }
    print(lista_classificacao_poder_explicativo)
    
    # Dados atípicos
    # Outliers
    lista_classificacao_dados_atipicos <- list()
    for (i in seq_along(lista_dados_atipicos)) {
      
      dados_atipicos <- lista_dados_atipicos[[i]]
      
      if (dados_atipicos < media_dados_atipicos + desvio_padrao_dados_atipicos) {
        classificacao <- -1
      } else if (dados_atipicos > media_dados_atipicos - desvio_padrao_dados_atipicos) {
        classificacao <- 1
      } else {
        classificacao <- 0
      }
      
      lista_classificacao_dados_atipicos[i] <- classificacao
      
    }
    print(lista_classificacao_dados_atipicos)
    
    # Entropia
    # Entropy
    lista_classificacao_entropia <- list()
    for (i in seq_along(lista_entropia)) {
      
      entropia <- lista_entropia[[i]]
      
      if (entropia < media_entropia - desvio_padrao_entropia) {
        classificacao <- -1
      } else if (entropia > media_entropia + desvio_padrao_entropia) {
        classificacao <- 1
      } else {
        classificacao <- 0
      }
      
      lista_classificacao_entropia[i] <- classificacao
      
    }
    print(lista_classificacao_entropia)
    
    # * Still working on this part
    # Escolha do melhor indicador
    # 1 - Soma das classificações, e escolhemos a de maior soma
    # 2 - Se empatar, 
    # 2.1 - Escolhemos a de menor peso 
    
    # Choice of the best indicator
    # 1 - Sum of the classifications, and we choose the one with the highest sum
    # 2 - In case of a tie, 
    # 2.1 - We choose the one with the lowest weight
    lista_somatorio_classificacao <- list()
    tamanho = length(lista_classificacao_entropia)
    maior <- -5
    peso_escolhido <- -1
    for (i in 1:tamanho) {
      
      poder_informacional <- lista_classificacao_poder_informacional[[i]]
      poder_explicativo <- lista_classificacao_poder_explicativo[[i]]
      dados_atipicos <- lista_classificacao_dados_atipicos[[i]]
      entropia <- lista_classificacao_entropia[[i]]
      
      print(paste(poder_informacional, poder_explicativo, dados_atipicos, entropia))
      print("")
      
      soma <- poder_informacional + poder_explicativo + dados_atipicos + entropia
      
      lista_somatorio_classificacao[i] <- soma
      
      if (soma > maior) {
        maior <- soma
        peso_escolhido <- i
      }
      
    }
    
    print(lista_somatorio_classificacao)
    
    # Melhor indicador composto
    # Identificar a lista do IC que foi escolhido
    # Best composite indicator
    # Identify the list of the chosen CI
    print("Melhor indicador composto")
    lista_indicadores_compostos <- append(ic_positivos, ic_negativos)
    print(lista_indicadores_compostos[peso_escolhido])
    melhor_ic = lista_indicadores_compostos[peso_escolhido]
    
    print("Peso escolhido")
    print(peso_escolhido)
    
    print("Listas")
    print(lista_poder_informacional)
    print(lista_poder_explicativo)
    print(lista_dados_atipicos)
    print(lista_entropia)
    
    print("Testes de qualidade")
    novo_poder_informacional <- lista_poder_informacional[[peso_escolhido]]
    novo_poder_explicativo <- lista_poder_explicativo[[peso_escolhido]]
    novo_dados_atipicos <- lista_dados_atipicos[[peso_escolhido]]
    novo_poder_discriminante <- lista_entropia[[peso_escolhido]]
    print(novo_poder_informacional)
    print(novo_poder_explicativo)
    print(novo_dados_atipicos)
    print(novo_poder_discriminante)
    
    ########################################
    ##########        OGWA        ##########
    ########################################
    
    if (!is.null(input$shpFiles) && nrow(input$shpFiles) > 0) {
      
      # Copiar os arquivos do shapefile para um diretório temporário
      # Copy the shapefile files to a temporary directory
      temp_dir <- tempdir()
      for (i in 1:nrow(input$shpFiles)) {
        file.copy(input$shpFiles$datapath[i], file.path(temp_dir, input$shpFiles$name[i]))
      }
      
      # Encontrar o arquivo .shp no diretório temporário
      # Find the .shp file in the temporary directory
      shp_file <- file.path(temp_dir, input$shpFiles$name[grep("\\.shp$", input$shpFiles$name)])
      
      # Ler shapefile
      # Read shapefile
      shapefile_data <- st_read(shp_file, quiet = TRUE)

      # Linhas e Colunas
      # Rows and Columns
      print("Linhas e Colunas")
      colunas = dim(matrix_data_normalize)[2]
      print(colunas)
      # Número de linhas
      # Number of rows
      linhas = dim(matrix_data_normalize)[1]
      print(linhas)
      
      # Combina as duass colunas que são as coordenadas
      # Combine the two columns that are the coordinates
      coords <- cbind(xlsx_data$X,xlsx_data$Y)
      summary(coords)
      
      # Cria uma matriz vazia com unidades espaciais x unidades espaciais
      # Create an empty matrix with spatial units x spatial units
      dist<- matrix(NA,nrow=linhas,ncol=linhas)
      
      for(i in 1:linhas)
      {
        # calcula a distância a partir das coordenadas, i é o ponto de referência, 
        # utiliza lat e long
        # Calculate the distance from the coordinates, i is the reference point, 
        # uses latitude and longitude
        dist[,i]<-gw.dist(dp.locat=coords, focus=i, longlat=TRUE) 
      }
      
      print(dist)
      
      # Cria um objeto de dados espaciais 
      # Create a spatial data object
      print("NORMALIZADA")
      print(matrix_data_normalize)
      data_sp <- SpatialPointsDataFrame(coords, as.data.frame(matrix_data_normalize))
      
      print("Spatial")
      print(summary(data_sp@data))
      print(any(is.na(data_sp@data)))
      
      # Calcula a bandwidth https://github.com/lbb220/GWmodel/blob/master/GWmodel/R/bw.gwss.average.R
      # Calculate the bandwidth
      bw <- bw.gwss.average(data_sp,
                            vars=colnames(data_sp@data),
                            kernel="gaussian",
                            adaptive=FALSE,
                            longlat=TRUE,
                            dMat=dist)
      
      print("Bandwidth")
      print(bw)
      print(bw[1,])
      
      # Matriz de pesos espaciais
      # Spatial weight matrix
      print("PESOS ESPACIAIS")
      W <- gw.weight(dist, bw=mean(bw[1,]), kernel="gaussian",
                     adaptive=FALSE)
  
      matrix_data_normalize_t <- t(matrix_data_normalize)
      
      nindic = ncol(matrix_data_normalize)
      print(nindic)
      ndmu = nrow(matrix_data_normalize)
      print(ndmu)
      indic_norm_gw <- matrix(0, ncol = nindic, nrow = ndmu)
      
      for(c in 1:nindic)
      {
        indic_norm_gw[,c]<- matrix_data_normalize[,c]*W[,c]
      }
      print("indic_norm_gw")
      print(indic_norm_gw)
      
      indic_gw_t <- as.data.frame(t(indic_norm_gw))
      
      data_ord_gw <- data.frame(1:nindic, matrix(NA,ncol=ndmu, nrow=nindic))
      for(i in 1:ndmu)
      {
        data_ord_gw[,i+1]<- sort(indic_gw_t[,i], decreasing = TRUE)
      }
      
      print("data_ord_gw")
      print(data_ord_gw)
      
      data_ord_gw2<- data_ord_gw[,-1]
      melhor_ic <- as.numeric(unlist(melhor_ic)) 
      print(melhor_ic)
      
      soma_total <- sum(melhor_ic)
      pesos_melhor_ic <- melhor_ic / soma_total

      # multiplica
      n_linhas <- nrow(data_ord_gw2)
      n_colunas <- ncol(data_ord_gw2)
      
      matrix_multiplicada <- matrix(0, nrow = n_linhas, ncol = n_colunas)  # matriz para armazenar o resultado
      
      for (i in 1:n_linhas) {
        for (j in 1:n_colunas) {
          matrix_multiplicada[i, j] <- data_ord_gw2[i, j] * pesos_melhor_ic[j]
        }
      }
      print(matrix_multiplicada)
      
      melhor_ic <- colSums(matrix_multiplicada)
      print(melhor_ic)
      
      dados_grafico_shape <- data.frame(merge_column, indicador_composto = melhor_ic)
  
      brasil_dados <- shapefile_data %>%
        left_join(dados_grafico_shape, by = setNames("merge_column", input$variavel_merge_shp))
      
      
      shp_figure <- ggplot(brasil_dados) +
        geom_sf(aes(fill = indicador_composto), color = "white", size = 0.2) +
        scale_fill_gradient(
          low = "#deebf7",   # azul claro
          high = "#08306b",  # azul escuro
          name = "Indicador"
        ) +
        theme_minimal() +
        labs(
          title = "Indicador por Estado - Brasil",
          subtitle = "Escala monocromática (azul)",
          caption = "Fonte: Dados de Laura Cozzi Ribeiro"
        ) +
        theme(
          plot.title = element_text(face = "bold", size = 16),
          axis.text = element_blank(),
          axis.ticks = element_blank(),
          panel.grid = element_blank()
        )
      
      output$shape_grafico <- renderPlot({
        shp_figure
      })
      
      # RECALCULAR OS TESTES DE QUALIDADE
      print("NOVOS TESTES DE QUALIDADE")
      # PODER EXPLICATIVO
      novo_poder_explicativo <- cor(melhor_ic, control_column, method = "spearman")
      
      # PODER INFORMACIONAL
      soma <- 0
      
      for (j in 1:nrow(matrix_data)) {
        subindicador <- matrix_data[j, ]
        #print(subindicador)
        
        covariancia <- cov(melhor_ic, subindicador)
        #print(covariancia)
        
        variancia_ic <- var(melhor_ic)
        variancia_sub <- var(subindicador)
        resultado <- covariancia / sqrt(variancia_ic * variancia_sub)
        #print(resultado)
        
        resultado_quadrado <- resultado^2
        soma <- soma + resultado_quadrado
      }
      
      ave <- soma / quantidade_subindicadores
      novo_poder_informacional <- ave
      
      # PORCENTAGEM DE DADOS ATÍPICOS
      ic <- melhor_ic
      data <- data.frame(Coluna1 = ic, Coluna2 = control_column)
      colnames(data) <- c("OWA", "V_Controle")
      
      # Finding the center point
      data.center = colMeans(data)
      # # Finding the covariance matrix
      data.cov = cov(data)
      # Ellipse radius from Chi-Sqaure distrubiton
      rad  = qchisq(p = 0.95 , df = ncol(data))
      # Square root of Chi-Square value
      rad  = sqrt(rad)
      
      # Finding ellipse coordiantes
      ellipse <- car::ellipse(center = data.center , shape = data.cov , radius = rad ,
                              segments = 150 , draw = FALSE)
      
      # Ellipse coordinates names should be same with air data set
      ellipse <- as.data.frame(ellipse)
      colnames(ellipse) <- colnames(data)
      data.cov <- data.cov + diag(nrow(data.cov)) * 1e-6
      # # Finding distances
      distances <- mahalanobis(x = data , center = data.center , cov = data.cov)
      # Cutoff value for ditances from Chi-Sqaure Dist.
      # with p = 0.95 df = 2 which in ncol(air)
      cutoff <- qchisq(p = 0.95 , df = ncol(data))
      # Display observation whose distance greater than cutoff value
      data[distances > cutoff ,]
      
      outliers = nrow(data[distances > cutoff ,])
      outliers = outliers / length(ic)
      novo_dados_atipicos <- outliers
      
      # PODER DISCRIMINANTE
      ic <- melhor_ic
      
      scores <- sort(ic)  # Ordena os valores # Sort the values
      n <- length(scores)
      
      # Define a distribuição ideal linearmente espaçada
      # Define the ideal linearly spaced distribution
      entropia_ideal <- seq(min(scores), max(scores), length.out = n)
      
      # Calcula a diferença absoluta entre os scores e a distribuição ideal
      # Calculate the absolute difference between the scores and the ideal distribution
      absolute_difference <- abs(scores - entropia_ideal)
      system_entropy <- sum(absolute_difference)
      
      # Define o sistema de máxima entropia (todos valores mínimos, exceto o último)
      # Define the maximum entropy system (all values minimum, except for the last one)
      max_entropy_system <- rep(min(scores), n)
      max_entropy_system[n] <- max(scores)
      
      # Calcula a diferença absoluta para o sistema de máxima entropia
      # Calculate the absolute difference for the maximum entropy system
      max_entropy_difference <- abs(max_entropy_system - entropia_ideal)
      max_entropy <- sum(max_entropy_difference)
      
      # Se max_entropy for 0, retorna 0 diretamente
      # If max_entropy is 0, return 0 directly
      if (max_entropy == 0) {
        entropia = 0
        # Retorna a entropia normalizada
        # Return the normalized entropy
      } else {
        entropia = 1 - (system_entropy / max_entropy)
      }
      
      novo_poder_discriminante <- entropia
      
    }
    
    # GRÁFICO OUTLIER
    ic <- melhor_ic
    
    data <- data.frame(Coluna1 = ic, Coluna2 = control_column)
    colnames(data) <- c("OWA", "V_Controle")
    
    # Finding the center point
    data.center = colMeans(data)
    
    # # Finding the covariance matrix
    data.cov = cov(data)
    
    # Ellipse radius from Chi-Sqaure distrubiton
    rad  = qchisq(p = 0.95 , df = ncol(data))
    
    # Square root of Chi-Square value
    rad  = sqrt(rad)
    
    # Finding ellipse coordiantes
    ellipse <- car::ellipse(center = data.center , shape = data.cov , radius = rad ,
                            segments = 150 , draw = FALSE)
    
    # Ellipse coordinates names should be same with air data set
    ellipse <- as.data.frame(ellipse)
    colnames(ellipse) <- colnames(data)
    
    # Create scatter Plot
    figure <- ggplot(data , aes(x = OWA, y = V_Controle)) +
      geom_point(size = 2) +
      geom_polygon(data = ellipse , fill = "orange" , color = "orange" , alpha = 0.5)+
      geom_point(aes(data.center[1] , data.center[2]) , size = 5 , color = "blue") +
      geom_text( aes(label = row.names(data)) , hjust = 1 , vjust = -1.5 ,size = 2.5 ) +
      ylab("V_Controle") + xlab("OWA")
    
    # Renderiza o gráfico no plotOutput
    output$scatterplot <- renderPlot({
      figure
    })
    # GRÁFICO OUTLIER
    
    # HISTOGRAMA
    histograma <- reactive({
      melhor_ic <- unlist(melhor_ic)
      melhor_ic <- as.numeric(melhor_ic)
      
      hist(melhor_ic,
           breaks = 10,
           col = "grey",
           border = "white",
           main = "Histograma do Indicador",
           xlab = "Valores")
    })
    
    output$histograma <- renderPlot({
      print(str(melhor_ic))
      histograma()
    })
    
    output$correlationPlot <- renderPlot({
      req(input$subindicadores)
      
      chart.Correlation(matrix_grafico_correlacao, histogram = TRUE, pch = 19)
    })
    
    output$correlation_plot <- renderPlot({
      correlation_plot()
    })
    
    correlation_plot <- reactive({
      ic <- melhor_ic
      x_values <- unlist(ic)
      y_values <- unlist(control_column)
      
      if (length(x_values) != length(y_values)) {
        return(NULL) 
      }
      
      data_df <- data.frame(OWA = as.numeric(x_values), V_Controle = as.numeric(y_values))
      
      ggscatter(
        data = data_df,
        x = "OWA",
        y = "V_Controle",
        add = "reg.line",
        conf.int = TRUE,
        cor.coef = TRUE,
        cor.method = "pearson",
        title = "Correlation Plot"
      )
    })
    
    # Exibir a matriz normalizada
    output$resultado_calculo <- renderTable({
      
      # Criar data frame com os valores específicos das variáveis
      df_valores <- data.frame(
        Variavel = c("Poder Explicativo", "Poder Informacional", 
                     "Porcentagem de dados atípicos", "Poder Discriminante"),
        Valor = c(round(novo_poder_explicativo, 2), 
                  round(novo_poder_informacional, 2), 
                  round(novo_dados_atipicos, 2), 
                  round(novo_poder_discriminante, 2)),
        stringsAsFactors = FALSE
      )
      
      # Combinar com o melhor IC
      df_completo <- rbind(
        data.frame(Variavel = "Indicador Composto", Valor = paste(unlist(melhor_ic), collapse = ", ")),
        df_valores
      )
      
      return(df_completo)
      
      #as.data.frame(melhor_ic)
    })
    
  })
  
  
  # Exibir nome do arquivo XLSX carregado
  output$xlsxFileName <- renderText({
    req(input$xlsxFile)
    paste("Arquivo XLSX carregado:", input$xlsxFile$name)
  })
  
  # Exibir nome dos arquivos do Shapefile carregados
  output$shpFileName <- renderText({
    req(input$shpFiles)
    paste("Arquivos do Shapefile carregados:", paste(input$shpFiles$name, collapse = ", "))
  })
  
  # Observar e processar o arquivo XLSX carregado
  observeEvent(input$xlsxFile, {
    req(input$xlsxFile)
    
    # Ler o arquivo XLSX
    xlsx_data <- read.csv2(input$xlsxFile$datapath)
    
    # Atualizar as opções do pickerInput com os headers do XLSX
    updatePickerInput(
      session,
      inputId = "subindicadores",
      choices = colnames(xlsx_data),
      selected = NULL
    )
    
    updateSelectInput(
      session,
      inputId = "variavel_controle",
      choices = colnames(data),
      selected = NULL
    )
    
  })

  # Atualizar selectInput com base no pickerInput
  observeEvent(input$subindicadores, {
    req(input$xlsxFile)
    
    xlsx_data <- read.csv2(input$xlsxFile$datapath)
    # Remover as opções selecionadas no pickerInput
    remaining_columns <- setdiff(colnames(xlsx_data), input$subindicadores)
    
    # Atualizar as opções do selectInput
    updateSelectInput(
      session,
      inputId = "variavel_controle",
      choices = remaining_columns,
      selected = NULL
    )
  })

  # Atualizar selectInput com base no pickerInput
  observeEvent(list(input$shpFiles, input$xlsxFile), {
    req(input$shpFiles, input$xlsxFile)
    
    # Copiar os arquivos do shapefile para um diretório temporário
    temp_dir <- tempdir()
    for (i in 1:nrow(input$shpFiles)) {
      file.copy(input$shpFiles$datapath[i], file.path(temp_dir, input$shpFiles$name[i]))
    }
    
    # Encontrar o arquivo .shp no diretório temporário
    shp_file <- file.path(temp_dir, input$shpFiles$name[grep("\\.shp$", input$shpFiles$name)])
    
    # Ler shapefile
    shapefile_data <- st_read(shp_file, quiet = TRUE)
    
    print("MERGE")
    
    # Obter nomes das colunas do shapefile
    colunas_shp <- names(shapefile_data)
    print("Colunas do Shapefile:")
    print(colunas_shp)
    
    xlsx_data <- read.csv2(input$xlsxFile$datapath)
    # Remover as opções selecionadas no pickerInput
    colunas_dados <- colnames(xlsx_data)
    print(colunas_dados)
    
    # Encontrar colunas em comum
    colunas_comuns <- intersect(colunas_shp, colunas_dados)
    print("Colunas em comum:")
    print(colunas_comuns)
    
    # Atualizar as opções do selectInput
    updateSelectInput(
      session,
      inputId = "variavel_merge_shp",
      choices = colunas_comuns,
      selected = NULL
    )
    
  })

  # Carregar e exibir dados do arquivo XLSX
  output$xlsxTable <- renderTable({
    req(input$xlsxFile)
    read.csv2(input$xlsxFile$datapath)
  })
  
  # Carregar e exibir informações do shapefile
  output$shpInfo <- renderPrint({
    req(input$shpFiles, input$subindicadores)
    
    # Ler os dados do arquivo XLSX
    xlsx_data <- read.csv2(input$xlsxFile$datapath)
    selected_data <- xlsx_data[, input$subindicadores, drop = FALSE]
    matrix_data <- as.matrix(selected_data)
    
    # Copiar os arquivos do shapefile para um diretório temporário
    temp_dir <- tempdir()
    for (i in 1:nrow(input$shpFiles)) {
      file.copy(input$shpFiles$datapath[i], file.path(temp_dir, input$shpFiles$name[i]))
    }
    
    # Encontrar o arquivo .shp no diretório temporário
    shp_file <- file.path(temp_dir, input$shpFiles$name[grep("\\.shp$", input$shpFiles$name)])
    
    # Ler shapefile
    shapefile_data <- st_read(shp_file, quiet = TRUE)
    
    # Exibir informações do shapefile
    summary(shapefile_data)
  })
}

shinyApp(ui = ui, server = server)
