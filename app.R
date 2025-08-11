library(shiny)
library(tidyverse)
library(DT)
library(bslib) ## theme

ui <- fluidPage(   # Tu peux changer par "darkly", "flatly", etc.
  titlePanel("Gestion d'investissements, rendements et inflation"),
  
  tags$head(
    tags$style(HTML("
      .btn-danger {
        background-color: #d9534f;
        border-color: #d43f3a;
      }
      .btn-primary {
        background-color: #337ab7;
        border-color: #2e6da4;
      }
    "))
  ),
  
  sidebarLayout(
    sidebarPanel(
      h4("Investissements"),
      actionButton("add_invest", "Ajouter un investissement"),
      uiOutput("invest_inputs"),
      hr(),
      
      h4("Rendements"),
      actionButton("add_return", "Ajouter un rendement"),
      uiOutput("return_inputs"),
      hr(),
      
      h4("Inflation"),
      actionButton("add_inflation", "Ajouter une inflation"),
      uiOutput("inflation_inputs"),
      hr(),
      
      # Bouton actualiser
      actionButton("refresh", "Actualiser la liste", class = "btn-primary")
    ),
    
    mainPanel(
      
      withMathJax(
        "
        On doit rentrer le rendement et l'inflation par période.  
        Par exemple, si on investit tous les mois et que l'on a un rendement annuel,  
        alors le rendement par période (ici par mois) est :

        $$ r_{\\text{période}} = \\frac{r_{\\text{annuel}}}{n_{\\text{périodes}}} $$

        où ici \\( n_{\\text{périodes}} = 12 \\) pour un investissement mensuel.
        "
      ),
      
      br(),
      
      # Deux numericInput alignés côte à côte
      
      h4("Calculatrice pour rendement et inflation par période"),
      fluidRow(
        column(4,
               numericInput("calcul1", "Rendement ou inflation total", value = 0.05)
        ),
        column(4,
               numericInput("calcul2", "Nombre de période", value = 12, min = 1)),
        column(4,textOutput("monTexte"))),
      br(),
      
      h4("Tableau récapitulatif par période"),
      DTOutput("DT_table"),
      
      numericInput("période1","Choisir une période",value=1,min=1),
      textOutput("phrase")
    )
   
  ),
  br(),
  br(),
  br()
)

server <- function(input, output, session) {
  
  output$monTexte <- renderText({
    paste("Résultat de",input$calcul1,"/",input$calcul2,"=",input$calcul1/input$calcul2)
    
    
  })
  
  
  
  # Compteurs par type
  invest_count <- reactiveVal(1)
  return_count <- reactiveVal(1)
  inflation_count <- reactiveVal(1)
  
  # === AJOUT ===
  observeEvent(input$add_invest, {
    invest_count(invest_count() + 1)
  })
  observeEvent(input$add_return, {
    return_count(return_count() + 1)
  })
  observeEvent(input$add_inflation, {
    inflation_count(inflation_count() + 1)
  })
  
  # === SUPPRESSION ===
  observeEvent(input$remove_invest, {
    if (invest_count() > 1) invest_count(invest_count() - 1)
  })
  observeEvent(input$remove_return, {
    if (return_count() > 1) return_count(return_count() - 1)
  })
  observeEvent(input$remove_inflation, {
    if (inflation_count() > 1) inflation_count(inflation_count() - 1)
  })
  
  # === UI dynamique pour chaque type ===
  output$invest_inputs <- renderUI({
    tagList(
      lapply(1:invest_count(), function(i) {
        fluidRow(
          column(5,
                 numericInput(paste0("invest_num_", i), label = paste("Investissement", i), value = 1)
          ),
          column(5,
                 numericInput(paste0("invest_rep_", i), label = "Répétitions", value = 1, min = 1)
          ),
          column(2,
                 if (i == invest_count()) actionButton("remove_invest", "-", class = "btn-danger btn-sm")
          )
        )
      })
    )
  })
  
  output$return_inputs <- renderUI({
    tagList(
      lapply(1:return_count(), function(i) {
        fluidRow(
          column(5,
                 numericInput(paste0("return_num_", i), label = paste("Rendement", i), value = 0.05)
          ),
          column(5,
                 numericInput(paste0("return_rep_", i), label = "Répétitions", value = 1, min = 1)
          ),
          column(2,
                 if (i == return_count()) actionButton("remove_return", "-", class = "btn-danger btn-sm")
          )
        )
      })
    )
  })
  
  output$inflation_inputs <- renderUI({
    tagList(
      lapply(1:inflation_count(), function(i) {
        fluidRow(
          column(5,
                 numericInput(paste0("inflation_num_", i), label = paste("Inflation", i), value = 0)
          ),
          column(5,
                 numericInput(paste0("inflation_rep_", i), label = "Répétitions", value = 1, min = 1)
          ),
          column(2,
                 if (i == inflation_count()) actionButton("remove_inflation", "-", class = "btn-danger btn-sm")
          )
        )
      })
    )
  })
  
  # === CALCUL uniquement quand on clique sur "Actualiser" ===
  results_data <- eventReactive(input$refresh, {
    
    Investissements <- lapply(1:invest_count(), function(i) {
      rep(input[[paste0("invest_num_", i)]], input[[paste0("invest_rep_", i)]])
    })
    Investissements_total <- unlist(Investissements)
    Investissements[[length(Investissements) + 1]] <- Investissements_total
    
    Rendements <- lapply(1:return_count(), function(i) {
      rep(input[[paste0("return_num_", i)]], input[[paste0("return_rep_", i)]])
    })
    Rendements_total <- unlist(Rendements)
    Rendements[[length(Rendements) + 1]] <- Rendements_total
    
    Inflations <- lapply(1:inflation_count(), function(i) {
      rep(input[[paste0("inflation_num_", i)]], input[[paste0("inflation_rep_", i)]])
    })
    Inflations_total <- unlist(Inflations)
    Inflations[[length(Inflations) + 1]] <- Inflations_total
    
    
    if (length(Investissements_total) != length(Rendements_total) & length(Investissements_total) != length(Inflations_total)){
      df = data.frame(période = seq(1,length(Investissements_total)),investissement = Investissements_total) |> 
        mutate(exposant = seq(length(Investissements_total),1),Rendements = Rendements[[1]][1],inflation = Inflations[[1]][1])
      
      message = paste("les rendements et inflations ont une longueure différente\ndes investissements donc par default \rendement =",Rendements[[1]][1]," et inflation =", Inflations[[1]][1],sep = " ")
    }
    else if(length(Investissements_total) != length(Rendements_total) & length(Investissements_total) == length(Inflations_total)){
      
      df = data.frame(période = seq(1,length(Investissements_total)),investissement = Investissements_total) |> 
        mutate(exposant = seq(length(Investissements_total),1),Rendements = Rendements[[1]][1],inflation = Inflations_total)
      message = paste("les rendements ont une longueure différente\ndes investissements donc par default \nrendement =",Rendements[[1]][1],sep = " ")
      
      
    }
    
    else if(length(Investissements_total) == length(Rendements_total) & length(Investissements_total) != length(Inflations_total)){
      
      df = data.frame(période = seq(1,length(Investissements_total)),investissement = Investissements_total) |> 
        mutate(exposant = seq(length(Investissements_total),1),Rendements = Rendements_total,inflation = Inflations[[1]][1])
      message = paste("les inflations ont une longueure différente\ndes investissements donc par default \ninflation =",Inflations[[1]][1],sep = " ")
      
      
    } else{
      
      df = data.frame(période = seq(1,length(Investissements_total)),investissement = Investissements_total) |> 
        mutate(exposant = seq(length(Investissements_total),1),Rendements = Rendements_total,inflation = Inflations_total)
      message = paste("les longueures correspondent")
      
    }
    
    df = df |> mutate(gain_inflation = investissement * (1 + Rendements-inflation)^exposant,
                      gain = investissement * (1 + Rendements)^exposant )
    
    
    b = c()
    c = c()
    d = c()
    for (i in 1:nrow(df)) {
      
      if (i == 1) {
        c[i] = df$investissement[i]
        b[i] = df$investissement[i] * (1 + df$Rendements[i] - df$inflation[i])
        d[i] = df$investissement[i] * (1 + df$Rendements[i])
        next
      }
      else{
        c[i] = df$investissement[i] + c[i-1]
        b[i] = (df$investissement[i] + b[i-1]) * ((1 + df$Rendements[i]-df$inflation[i]))
        d[i] = (df$investissement[i] + d[i-1]) * ((1 + df$Rendements[i]))
        
      }
    }
    
    df = df |> 
      mutate(gain_inflation_cummulé_sur_la_période = b,gain_cummulé_sur_la_période= d, investissement_cummulé = c)
    
    gain_totale = df |> summarise(va_totale = sum(gain))
    gain_totale_déflaté  = df |> summarise(va_totale = sum(gain_inflation))
    
    
    
    var = c("gain_inflation","gain","investissement_cummulé","gain_inflation_cummulé_sur_la_période","gain_cummulé_sur_la_période","investissement_cummulé")
    df = df |> mutate(across(all_of(var) ,\(x) round(x,2),.names = "{col}" ))
    
    
    
    
    list(
      Investissements = Investissements,
      Rendements = Rendements,
      Inflations = Inflations,df = df,
      paste(message,"\nIl y a",length(Investissements_total),"périodes"),
      gain_totale = gain_totale, gain_totale_déflaté = gain_totale_déflaté
      
    )
  })
  
  #######7 onserve datatable ######
  
  
  # Afficher le texte entré par l'utilisateur
  output$DT_table <- renderDT({  
    
    df1 = results_data()[[4]] 
    
    
    
    datatable(df1, 
              extensions = c('Buttons', 'FixedColumns','Scroller'), # Ajouter l'extension FixedColumns
              options = list(
                dom = 'Bfrtip', # Afficher les boutons au-dessus de la table
                buttons = list(
                  list(
                    extend = 'copy',
                    text = 'Copier'
                  ),
                  list(
                    extend = 'csv',
                    text = 'Télécharger CSV',
                    filename = 'résultat_finance'
                  ),
                  list(
                    extend = 'excel',
                    text = 'Télécharger Excel',
                    filename = 'résultat_finance'
                  ),
                  list(
                    extend = 'pdf',
                    text = 'Télécharger PDF',
                    filename = 'résultat_finance'
                  )
                ),
                columnDefs = list(list(targets = 0, visible = FALSE)),  # Cacher la colonne des numéros de ligne
                
                # Ajout du scrolling
                scrollX = TRUE, # Barre de défilement horizontal
                scrollY = "300px", # Barre de défilement vertical avec hauteur spécifique
                scrollCollapse = TRUE, # Permet de réduire l'espace vide lorsque la table est plus petite que la hauteur définie
                
                # Fixer les colonnes (en-têtes visibles pendant le défilement horizontal)
                fixedColumns = list(leftColumns = 1)  # Fixe la première colonne. Modifie selon le nombre de colonnes que tu veux fixer
                ,
                pageLength = 250,
                width = "50px",
                colVis = TRUE,
                paging = TRUE,
                class = 'stripe hover compact bordered'
              )
    )
    
  })
  
  
  
  output$phrase <- renderText({
    
    
    df1 = results_data()[[4]] |> as.data.frame()
    
    if (is.integer(input$période1) & input$période1 >0 & input$période1 <= nrow(df1)){
      
      texte = paste("A la fin de la période ",input$période1, " le montant total du capital sera ", df1[input$période1,"gain_cummulé_sur_la_période"],
                    " en ayant investit en tout ", df1[input$période1,"investissement_cummulé"],". Ce qui fait un gain net de ",
                    df1[input$période1,"gain_cummulé_sur_la_période"] - df1[input$période1,"investissement_cummulé"],". En prenant en compte l'inflation, le capital sera ",df1[input$période1,"gain_inflation_cummulé_sur_la_période"],", donc un gain net de ",
                    df1[input$période1,"gain_inflation_cummulé_sur_la_période"] - df1[input$période1,"investissement_cummulé"], sep="")
      
    } else { texte = "Période choisie non valide"}
    
    texte
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
}

shinyApp(ui, server)



