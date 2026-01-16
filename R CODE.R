library(shiny)
library(ggplot2)
library(dplyr)
library(arules)


ui <- fluidPage(
  
  titlePanel("Data Cleaning and Analysis App"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Upload CSV File", accept = c(".csv")),  
      numericInput("clusters", "Enter Number of Clusters (2-4):", value = 0, min = 2, max = 4),
      numericInput("support", "Enter Minimum Support:", value = 0,min=0.001,max=1),  
      numericInput("confidence", "Enter Minimum Confidence:", value = 0,min=0.001,max=1),
      actionButton("submit", "Submit")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Data visualization",
                 plotOutput("visualization_pie"),
                 plotOutput("visualization_bar_age"),
                 plotOutput("visualization_histogram"),
                 plotOutput("visualization_bar_city")
        ),
        
        tabPanel("K-means Clustering",
                 tableOutput("kmeans_result")
        ),
        
        tabPanel("Apriori Rules",
                 tableOutput("apriori_rules")
        )
      )
    )
  )
)


server <- function(input, output, session) {
  
  observeEvent(input$submit, {
    req(input$file)  
    
    # Read dataset from the uploaded file
    dataset <- read.csv(input$file$datapath)
    
    # Data Cleaning
    df_without <- unique(dataset)  
    df_without <- na.omit(df_without)  
    
    # Outliers 
    outlier_count <- boxplot(df_without$count)$out
    df_without_cleaned <- df_without[!df_without$count %in% outlier_count, ]
    boxplot(df_without_cleaned$count, 
            main = "Boxplot of 'count' After Removing Outliers", 
            ylab = "Count", 
            col = "gray", 
            border = "black")
    
    outlier_total <- boxplot(df_without_cleaned$total)$out
    df_without_cleaned <- df_without[!df_without$count %in% outlier_count, ]
    outlier_total
    outlier_rnd <- boxplot(df_without_cleaned$rnd)$out
    df_without_cleaned <- df_without[!df_without$rnd %in% outlier_count, ]
    outlier_rnd
    outlier_age <- boxplot(df_without_cleaned$age)$out
    df_without_cleaned <- df_without[!df_without$age %in% outlier_count, ]
    outlier_age
    
    #visualization 
    # Compare cash and credit totals
    par(mfrow = c(2, 2))
    output$visualization_pie <- renderPlot({
      payment_summary <- aggregate(total ~ paymentType, data = df_without_cleaned, sum)
      pie(payment_summary$total, 
          labels = paste(payment_summary$paymentType, 
                         round(payment_summary$total / sum(payment_summary$total) * 100), "%"), 
          col = c("black", "lightblue"), 
          main = "Proportion of Total Spending: Cash vs Credit")
    })
    
    # Compare each age and sum of total spending
    output$visualization_bar_age <- renderPlot({
      age_summary <- aggregate(total ~ age, data = df_without_cleaned, sum)
      barplot(age_summary$total, 
              names.arg = age_summary$age, 
              col = "lightblue", 
              main = "Total Spending by Age", 
              ylab = "Total Spending", 
              xlab = "Age")
    })
    
    # Distribution of total spending
    output$visualization_histogram <- renderPlot({
      hist(df_without_cleaned$total, 
           breaks = 20, 
           col = "lightblue", 
           main = "Histogram of Total Spending", 
           xlab = "Total Spending", 
           border = "black")
    })
    
    # Show total spending by city and arrange by descending order
    output$visualization_bar_city <- renderPlot({
      city_summary <- aggregate(total ~ city, data = df_without_cleaned, sum)
      city_summary_sorted <- city_summary[order(-city_summary$total), ]
      barplot(city_summary_sorted$total, 
              names.arg = city_summary_sorted$city, 
              col = "lightblue", 
              main = "Total Spending by City (Descending Order)", 
              ylab = "Total Spending", 
              xlab = "City", 
              las = 2,  
              cex.names = 0.7)
    })
    # K-means Clustering
    output$kmeans_result <- renderTable({
      n <- input$clusters
      
      if (n >= 2 && n <= 4) {
        required_columns <- df_without_cleaned[, c("customer", "age", "total")]
        required_columns_clean <- na.omit(required_columns)
        kmeans_result <- kmeans(required_columns_clean[, c("age", "total")], centers = n)
        required_columns_clean$Cluster <- kmeans_result$cluster
        print(required_columns_clean)
      } else {
        print("Enter a valid number of clusters (2-4).") 
      }
    })
    
    
    
    #   Apriori   Rules
    output$apriori_rules <- renderTable({
      min_support <- input$support
      min_confidence <- input$confidence
      if(min_confidence>=0.001&&min_confidence<=1&&min_support>=0.001&min_support<=1){
      transactions <- strsplit(as.character(dataset$items), ",") 
      transactions <- as(transactions, "transactions") 
      rules <- apriori(transactions, parameter = list(support = min_support, confidence = min_confidence))
      rules_df <- as(rules, "data.frame")
      return(rules_df)  
      }else{
        print("ENTER A VALID VALUE (0.001-1)")
      }
    })
    
  })  
  
}

# Run the application 
shinyApp(ui = ui, server = server)
