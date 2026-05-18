
#BROKER COMISION DE GESTION TRADE ,REVOLUT,MYINVESTOR,BROKERINTERACTIVO---
# Cargar librería para manejo de datos (opcional, pero recomendada)
library(tidyverse)

# Crear el DataFrame de Estructura de Costes
costes_bancos <- data.frame(
  banco = c("Trade Republic", "Revolut", "MyInvestor"),
  
  # Gastos de ejecución (al comprar/vender)
  comision_fija_compra = c(1.00, 1.00, 0.00),      # TR: 1€, Rev: min 1€, MyInv: 0€
  comision_variable_compra = c(0.00, 0.0025, 0.00), # Revolut aplica 0.25%
  
  # Gastos de mantenimiento (anuales)
  comision_custodia_anual = c(0.00, 0.00, 0.00),   # Los tres son 0€ en cuentas estándar
  ter_gestion_anual = c(0.0007, 0.0007, 0.0015),   # Gasto interno del fondo (aprox. 0.07% vs 0.15%)
  
  # Otros costes (opcionales para tu análisis)
  cambio_divisa = c(0.00, 0.005, 0.00)             # Revolut suele cobrar 0.5% si no es fin de semana
)

# Visualizar la tabla
print(costes_bancos)

#SHINY---INTERFAZ APP PARA SIMULAR RENTABILIDAD ANOS Y CAPITAL INICIAL
#IMPACTO DE COSTES PLAZO 5YEARS INVERSION 1000€-------
library(ggplot2)
# 1. Parámetros Iniciales
capital_inicial <- 1000
anios <- 5
meses <- anios * 12
r_anual <- 0.08  # 8% rentabilidad mercado supuesto
r_mensual <- (1 + r_anual)^(1/12) - 1

# 2. Crear la serie temporal
simulacion_5_anios <- data.frame(mes = 0:meses) %>%
  mutate(
    # TRADE REPUBLIC: 1€ compra inicial
    Trade_Republic = (capital_inicial - 1) * (1 + r_mensual)^mes,
    
    # REVOLUT: 0.25% compra inicial (2.50€)
    Revolut = (capital_inicial - (capital_inicial * 0.0025)) * (1 + r_mensual)^mes,
    
    # MYINVESTOR: 0€ inicial, pero restamos TER anual (0.15%) en la tasa
    r_neta_myinv = (1 + (r_anual - 0.0015))^(1/12) - 1,
    MyInvestor = capital_inicial * (1 + r_neta_myinv)^mes
  )

# 3. Preparar datos para graficar (Formato largo)
df_plot <- simulacion_5_anios %>%
  select(mes, Trade_Republic, Revolut, MyInvestor) %>%
  pivot_longer(cols = -mes, names_to = "Banco", values_to = "Capital")

# 4. Gráfica Profesional con ggplot2
ggplot(df_plot, aes(x = mes, y = Capital, color = Banco)) +
  geom_line(size = 1.2) +
  labs(
    title = "Evolución de 1.000€ a 5 años (Rentabilidad 8%)",
    subtitle = "Impacto de comisiones de entrada vs. gastos de gestión (TER)",
    x = "Meses",
    y = "Valor de la Inversión (€)",
    caption = "Nota: Trade Republic (1€ fijo), Revolut (0.25%), MyInvestor (0.15% TER anual)"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")

plotly::df_plot




library(shiny)
library(tidyverse)
library(plotly)

# 1. Interfaz de Usuario (UI)
ui <- fluidPage(
  titlePanel("Simulador de Inversión: Neobancos vs Costes"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("capital", "Capital Inicial (€):", value = 1000, min = 10, step = 100),
      sliderInput("rentabilidad", "Rentabilidad Anual Esperada (%):", min = -10, max = 20, value = 8),
      sliderInput("anios", "Horizonte Temporal (Años):", min = 1, max = 30, value = 5),
      hr(),
      helpText("Cambia los valores para ver cómo el interés compuesto y las comisiones interactúan.")
    ),
    
    mainPanel(
      plotlyOutput("graficoEvolucion"),
      tableOutput("tablaResumen")
    )
  )
)

# 2. Lógica del Servidor (Server)
server <- function(input, output) {
  
  data_simulada <- reactive({
    meses <- input$anios * 12
    r_mensual <- (1 + (input$rentabilidad/100))^(1/12) - 1
    
    df <- data.frame(mes = 0:meses) %>%
      mutate(
        # Trade Republic: 1€ compra
        Trade_Republic = (input$capital - 1) * (1 + r_mensual)^mes,
        # Revolut: 0.25% (min 1€)
        Revolut = (input$capital - max(1, input$capital * 0.0025)) * (1 + r_mensual)^mes,
        # MyInvestor: 0€ compra, pero 0.15% TER anual
        r_neta_myinv = (1 + (input$rentabilidad/100 - 0.0015))^(1/12) - 1,
        MyInvestor = input$capital * (1 + r_neta_myinv)^mes
      )
    return(df)
  })
  
  output$graficoEvolucion <- renderPlotly({
    df <- data_simulada() %>%
      pivot_longer(cols = -mes, names_to = "Banco", values_to = "Capital")
    
    p <- ggplot(df, aes(x = mes, y = Capital, color = Banco)) +
      geom_line(size = 1) +
      theme_minimal() +
      labs(y = "Euros (€)", x = "Meses")
    
    ggplotly(p)
  })
  
  output$tablaResumen <- renderTable({
    resumen <- data_simulada() %>%
      filter(mes == max(mes)) %>%
      select(-mes, -starts_with("r_")) %>%
      pivot_longer(everything(), names_to = "Banco", values_to = "Capital Final")
    return(resumen)
  })
}

# 3. Lanzar la App
shinyApp(ui = ui, server = server)

#RENTA VARIABLE Y CONSUMISMO----
install("tidyquant")
library(tidyquant)
library(plotly)
library(dplyr)
#europeas inditex ESPANA ,LVMH PARIS,ADIDAS ALEMNAIA
tickers_eu <- c("ITX.MC", "MC.PA", "ADS.DE")

# 2. Descargar precios ajustados desde el inicio de 2022
datos_eu <- tq_get(tickers_eu,
                   from = "2022-01-01",
                   to = "2025-12-26",
                   get = "stock.prices")
datos_eu
# 3. Normalización a Base 100 
datos_norm_eu <- datos_eu %>%
  group_by(symbol) %>%
  mutate(rentabilidad_100 = (adjusted / first(adjusted)) * 100) %>%
  ungroup()

# 4. Crear el gráfico con ggplot2
grafico <- ggplot(datos_norm_eu, aes(x = date, y = rentabilidad_100, color = symbol)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "black", alpha = 0.4) +
  scale_color_manual(values = c("ITX.MC" = "#E10051", "MC.PA" = "yellow", "ADS.DE" = "#000000"),
                     labels = c("Adidas (DE)", "Inditex (ES)", "LVMH (FR)")) +
  theme_minimal() +
  labs(title = "Rentabilidad del Consumo Europeo (2022-2025)",
       subtitle = "Base 100: Evolución de 100€ invertidos en cada activo",
       x = "Año",
       y = "Valor de la inversión (€)",
       color = "Empresa") +
  scale_y_continuous(labels = scales::dollar_format(suffix = "€", prefix = ""))

# 5. Convertir a gráfico interactivo para ver los valores exactos
ggplotly(grafico)


#Estadounidenses
tickers_eeuu <- c("AMZN", "NFLX", "BKNG")
tickers
divisa <- "EURUSD=X"
datos_eeuu <- tq_get(tickers_eeuu,
                   from = "2022-01-01",
                   to = "2025-12-26",
                   get = "stock.prices")



# 2. Descargar Precios y Divisa
datos_eeuu <- tq_get(tickers_eeuu, from = "2022-01-01", to = "2025-12-26")
datos_divisa <- tq_get(divisa, from = "2022-01-01", to = "2025-12-26") %>%
  select(date, tasa_cambio = adjusted)

# 3. Unir datos y convertir a Euros
# El precio en Euros = Precio en Dólares / Tasa EURUSD
datos_us_euro <- datos_eeuu %>%
  left_join(datos_divisa, by = "date") %>%
  mutate(precio_eur = adjusted / tasa_cambio)

# 4. Normalización a Base 100 (Inversión de 100€ en cada una)
datos_norm_us <- datos_us_euro %>%
  group_by(symbol) %>%
  mutate(rentabilidad_100 = (precio_eur / first(precio_eur)) * 100) %>%
  ungroup()
datos_norm_eeuu

# 5. Gráfico interactivo
grafico_us <- ggplot(datos_norm_us, aes(x = date, y = rentabilidad_100, color = symbol)) +
  geom_line(size = 1) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "black", alpha = 0.4) +
  scale_color_manual(values = c("AMZN" = "#FF9900", "NFLX" = "#E50914", "BKNG" = "#003580"),
                     labels = c("Amazon", "Booking", "Netflix")) +
  theme_minimal() +
  labs(title = "Rentabilidad del Consumo EE.UU. en Euros (2022-2025)",
       subtitle = "Precios convertidos a EUR y normalizados a Base 100",
       x = "Fecha",
       y = "Valor de la inversión (€)",
       color = "Empresa") +
  scale_y_continuous(labels = scales::dollar_format(suffix = "€", prefix = ""))

ggplotly(grafico_us)

#SOLO INDITEX DETALLADO----
ticker_inditex<-c("ITX.MC")
datos_inditex<-tq_get(ticker_inditex,
                      from = "2022-01-01",
                      to = "2025-12-26",
                      get = "stock.prices"
)
datos_inditex


library(plotly) 


ticker_inditex <- c("ITX.MC")


datos_inditex <- tq_get(ticker_inditex,
                        from = "2022-01-01",
                        to = "2025-12-26",
                        get = "stock.prices")

# 3. Calcular Precio de Inicio y Precio Máximo para etiquetas
precio_inicio <- datos_inditex %>% filter(date == min(date)) %>% pull(adjusted)
fecha_inicio <- datos_inditex %>% filter(date == min(date)) %>% pull(date)

precio_maximo <- datos_inditex %>% filter(adjusted == max(adjusted)) %>% pull(adjusted)
fecha_maximo <- datos_inditex %>% filter(adjusted == max(adjusted)) %>% pull(date)

# 4. Crear el gráfico de Inditex con sombreado y etiquetas
grafico_inditex <- ggplot(datos_inditex, aes(x = date, y = adjusted)) +
  geom_line(color = "#E10051", size = 1) + # Color distintivo de Inditex/Zara
  
  # Sombreado de la parte inferior del gráfico
  geom_area(fill = "#E10051", alpha = 0.2) + 
  
  # Etiqueta del precio de inicio
  geom_point(aes(x = fecha_inicio, y = precio_inicio), color = "darkgreen", size = 3) +
  geom_text(aes(x = fecha_inicio, y = precio_inicio, 
                label = paste0("Inicio: ", round(precio_inicio, 2), "€")),
            vjust = 1.5, hjust = 0.5, color = "darkgreen", fontface = "bold") +
  
  # Etiqueta del precio más alto (Máximo histórico en el periodo)
  geom_point(aes(x = fecha_maximo, y = precio_maximo), color = "darkblue", size = 3) +
  geom_text(aes(x = fecha_maximo, y = precio_maximo, 
                label = paste0("Máximo: ", round(precio_maximo, 2), "€")),
            vjust = -0.5, hjust = 0.5, color = "darkblue", fontface = "bold") +
  
  theme_minimal() +
  labs(title = "Evolución del Precio Ajustado de Inditex (2022-2025)",
       subtitle = "Reflejo del crecimiento del consumo de moda rápida post-COVID",
       x = "Fecha",
       y = "Precio Ajustado en Euros (€)") +
  scale_y_continuous(labels = scales::dollar_format(suffix = "€", prefix = "")) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))

# 5. Convertir a gráfico interactivo (opcional, pero muy útil para el análisis)
ggplotly(grafico_inditex)

#COMPARAR SALAROS ESTANCADOS Y AUMENTO DE PRECIOS Y CONSUMO----
# install.packages("eurostat")
library(eurostat)

# Ejemplo para bajar el coste laboral en Europa
datos_salarios <- get_eurostat("lc_lci_lev", time_format = "num")


datos_salarios_limpio <- datos_salarios %>%
  select(geo, TIME_PERIOD, values) %>%
  filter(TIME_PERIOD >= 2005) %>%
  group_by(geo, TIME_PERIOD) %>%
  summarise(salario_index = mean(values, na.rm = TRUE), .groups = "drop")
#Europa agregada euro y no euro moneda
salarios_ue <- datos_salarios_limpio %>%
  filter(geo %in% c("EU27_2020", "EA20")) 
#grafico salarios estancados en europa
ggplot(salarios_ue, aes(x = TIME_PERIOD, y = salario_index, color = geo)) +
  geom_line(linewidth = 1.2) +
  labs(
    title = "Estancamiento del coste laboral en Europa",
    subtitle = "Índice de coste laboral (2005–actualidad)",
    x = "Año",
    y = "Índice (base Eurostat)",
    color = "Área"
  ) +
  theme_minimal()

#KLARNA instrumento de pago buy now pay later----
getSymbols("KLAR", src = "yahoo", from = "2025-09-10")  # fecha de IPO

# Ver los primeros datos
head(KLAR) 

library(ggplot2)

# Convertir a data.frame para ggplot
klarna_df <- data.frame(
  date = index(KLAR),
  close = as.numeric(Cl(KLAR))
)


klarna_grafico<-ggplot(klarna_df, aes(x = date, y = close)) +
  geom_line(color = "pink", size = 1) +
  labs(title = "Precio de la acción KLAR (Klarna) post-IPO", x ="Evolución Temporal" , 
       y = "Precio cierre ($)") +
  theme_minimal()

ggplotly(klarna_grafico)

#klarna beneficios en millones de euros
klarna_netincome <- data.frame(
  year = c(2022, 2023, 2024, 2025),
  net_income_musd = c(-1038, -249, 3, -224)
)

klarna_netincome
#GRAFICO BARRAS 
library(ggplot2)

ggplot(klarna_netincome, 
       aes(x = factor(year), 
           y = net_income_musd, 
           fill = net_income_musd > 0)) +
  geom_col() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_manual(
    values = c("TRUE" = "green", "FALSE" = "red"),
    labels = c("Pérdida", "Beneficio"),
    name = "Resultado"
  ) +
  labs(
    title = "Net Income de Klarna",
    subtitle = "2022–2025 (2025 = TTM)",
    x = "Año",
    y = "Net Income (millones USD)"
  ) +
  theme_minimal()

#POPMART cotiza en la bolsa de honk kong----
getSymbols("9992.HK", src = "yahoo", from = "2022-12-11", to = Sys.Date())

head(`9992.HK`)

popmart_df <- data.frame(
  date = index(`9992.HK`),
  close = as.numeric(Cl(`9992.HK`))
)

head(popmart_df)

grafico_popmart<-ggplot(popmart_df, aes(x = date, y = close)) +
  geom_line(color = "purple", size = 1) +
  labs(
    title = "Evolución del precio de la acción de Pop Mart (9992.HK)",
    subtitle = "Desde salida a bolsa (diciembre 2020) hasta hoy",
    x = "Fecha",
    y = "Precio de cierre (HKD)"
  ) +
  theme_minimal()

ggplotly(grafico_popmart)



#ORO Y ESTABILIDAD contratos a futuro----
oro_datos <- tq_get("GC=F",
                    from = "2022-01-01",
                    to = "2025-12-26",
                    get = "stock.prices")

grafico_oro <- ggplot(oro_datos, aes(x = date, y = adjusted)) +
  geom_line(color = "#D4AF37", size = 1) +  # Color dorado
  geom_area(fill = "#D4AF37", alpha = 0.1) +
  theme_minimal() +
  labs(
    title = "Evolución del Precio del Oro (2022-2025)",
    subtitle = "Activo refugio ante la inflación y la inestabilidad geopolítica",
    x = "Fecha",
    y = "Precio (USD por onza troy)"
  ) +
  scale_y_continuous(labels = scales::dollar_format(prefix = "$"))

ggplotly(grafico_oro)




