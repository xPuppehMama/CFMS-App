options(shiny.maxRequestSize = 1000*1024^2)
library(shiny)
library(data.table)
library(reshape2)
library(tidyverse)
library(dplyr)
library(shinyWidgets)
library(pheatmap)
library(ggplot2)
library(plotly)
library(shinycssloaders)
library(pheatmap)
library(grid)
source("Scripts/formatMaxQuant.R")

ui <- fluidPage( navbarPage(  
  "Plots:",
  tabPanel("Individual Protein",
           titlePanel("Upload Your CF/MS Data for Analysis"),
           sidebarLayout(
             sidebarPanel(
               fileInput(inputId = "file", label ="Choose a .txt file",
                         multiple = TRUE,
                         buttonLabel = "Browse...",
                         placeholder = "No file selected",
                         accept = c("text",
                                    "text,text/plain",
                                    ".txt")),
               selectInput('replicate1','Indicate file:',
                           choices = c(1:2,"Both"),
                           selected = 1),
               selectInput('proteinchoice1','Protein:', choices = unique(proteinData$Protein)),
               
             ),
             mainPanel(
               shinycssloaders::withSpinner(plotOutput("line")),

             )
           )
  ),
  
  tabPanel("Multiple Proteins",
           sidebarLayout(
             sidebarPanel(
               selectInput('replicate2','Indicate file:',
                           choices = c(1:2,"Both"),
                           selected = 1),
               selectInput('proteinchoice2','Proteins: (Please select multiple)', choices = unique(proteinData$Protein), 
               multiple = TRUE),
             )
             ,
             mainPanel(
               # plotOutput("line")
               shinycssloaders::withSpinner(plotOutput("line2"))
               ))),
  tabPanel("Heatmap of Individual Proteins",
           sidebarLayout(
             sidebarPanel(
               selectInput('replicate3','Indicate file:',
                           choices = c(1:2,"Both"),
                           selected = 1),
               selectInput('proteinchoice3','Protein:', choices = unique(proteinData$Protein)), multiple = TRUE,
             )
             ,
             mainPanel(
               shinycssloaders::withSpinner(plotOutput("heatmap"))
             )))


)
)


# protein is a reactive expression

server <- function(input, output, session) {

  
  # create a loading page
  protein <- reactive({

    proteinTables <- lapply(1:length(input$file$datapath), function(i) {
      # read in file
      p <- formatMaxQuant(input$file$datapath[i])
      
      #add column indicating replicate
      p$Replicate <- i
      
      return(p)
    }
    )
    
    # merge list of tables into one table
    mergedProteins <- do.call("rbind", proteinTables)
    return(mergedProteins)
    
  })
  

  
  output$line <- renderPlot ({
    # input$file is null until file is selected
    req(input$file)
    
    # call
    print("first")
    proteinData <- protein()
    print("second")
    View(proteinData)
    # 
    ### here
    if(input$replicate1=="Both")
      replicate1 <- 1:2
    else
      replicate1 <- as.integer(input$replicate1)


    # # #
    # # # print("third")
    # # #
    # # # subset <- subset(proteinData, proteinData$Replicate %in% replicate) %>%
    # # ##### here
    subset <- proteinData[(proteinData$Replicate %in% replicate1) & (proteinData$Protein==input$proteinchoice1), ]
    
    subset <- subset %>%
      group_by(Sample, Replicate, Protein) %>%
      mutate(Intensity = Intensity/sum(Intensity))
    View(subset)
    
    
    
    
    
    # 
    # 
    # if (input$proteinchoice==proteinData$Protein)
    # subset <- proteinData[(proteinData$Protein==input$proteinchoice1), ]
    # View(subset)
    # 
    plot1 <- ggplot(subset, aes(x=Fraction, y = Intensity, color = Sample)) + geom_line() +
      facet_wrap( ~ Sample) +
      labs(title = input$proteinchoice1) +
      theme_bw()
    print(plot1)
    # 
    # plot1 <- ggplot(data=subset, aes(x=Fraction, y=Intensity, color = Sample)) 
    # plot1 <- plot1 + geom_line()
    plot1
    # # 
    # plot(subset$Fraction, subset$Intensity)
    # 
    # plot(1:5,1:5)
  
    # print("fourth")
    View(proteinData)

    # subset to one protein
    
    # input$type eventually for user to select
    # subset <- proteinData[proteinData$Protein==proteinData$Protein[1] , ]
    
    # replicatePlot <- proteinData[proteinData$Protein==input$replicate %in% replicate, ]
    
    
    # create tab visualizing multiple proteins

    
    # change ggplot theme later on
    # ggplot(data=subset, aes(x=Fraction, y=Intensity, color = Sample) ) + geom_line() +
    #   labs(title="E.coli")
    
    # Heatmap of all the proteins in each sample and each replicate
    
  
    
    
    #final output to be, ~variable you want to transpose, value.var = what you want to fill in 
    
    
    
    # 
    # proteinData <- proteinData %>%
    #   group_by(Replicate, Sample)
    # heatmapall <- dcast(proteinData, Fraction ~ Protein , value.var = "Intensity")
    # View(heatmapall)
    # heatmapall <- as.matrix(heatmapall)
    # pheatmap(heatmapall)
    # heatmapall
    # print(heatmapall)
    
    print("fifth")
    
    
  })
  output$line2 <- renderPlot ({
  # 
    proteinData <- protein()
  #   print("second")
  #   # 
  #   ### here
    if(input$replicate2=="Both")
      replicate2 <- 1:2
    else
      replicate2 <- as.integer(input$replicate2)
  # 
  #   subset <- proteinData[(proteinData$Replicate %in% replicate2), ]
  #   
  #   # if (input$proteinchoice==proteinData$Protein)
  #   subset <- proteinData[(proteinData$Protein %in% input$proteinchoice2), ]
  #   View(subset)
    
    # for plotting both, separate into two data frames 
    
  #   
    subset2 <- proteinData[(proteinData$Replicate %in% replicate2) & (proteinData$Protein %in% input$proteinchoice2), ]
    View(subset2)
    
    subset2 <- subset2 %>%
      group_by(Sample, Replicate, Protein) %>%
      mutate(Intensity = Intensity/sum(Intensity))
    View(subset2)
    
    plot2 <- ggplot(subset2, aes(x=Fraction, y = Intensity, color = Protein)) + geom_line() +
      facet_wrap( ~ Sample) +
      labs(title = input$proteinchoice2) +
      theme_bw()
    print(plot2)
  #   
  })

  output$heatmap <- renderPlot ({
    req(input$file)

    # call
    proteinData <- protein()
    replicate3 <- as.integer(input$replicate3)
    subset3 <- proteinData[(proteinData$Replicate %in% replicate3) & (proteinData$Protein==input$proteinchoice3),] 
    subset3 <- subset3 %>%
      group_by(Sample, Replicate, Protein) %>%
      mutate(Intensity = Intensity/sum(Intensity))
    
    subset3$Sample <- as.character(subset3$Sample)
    subset3$Protein_Sample <- str_c(subset3$Protein,'_',subset3$Sample)
    subset3 <- subset3 %>%
      arrange(Fraction)
    subset3 <- subset3 %>%
      group_by(Sample, Replicate) %>%
      pivot_wider(names_from = Fraction, values_from = Intensity)
    # subset4 <- subset3 %>%
    #   mutate(prot_samp = paste0(Protein, " - ", Sample))
    subset3 = subset(subset3, select = -c(Protein,Sample,Replicate))
    subset3 <- subset3 %>% column_to_rownames(var="Protein_Sample")
    heatmap <- as.matrix(subset3)
    
    
    # CREDIT SOURCE FOR CODE FOR X AND Y AXIS LABELS: https://stackoverflow.com/questions/17538830/x-axis-and-y-axis-labels-in-pheatmap-in-r

    setHook("grid.newpage", function() pushViewport(viewport(x=1,y=1,width=0.9, height=0.9, name="vp", just=c("right","top"))), action="prepend")
    # CREDIT SOURCE FOR CODE FOR HEATMAP FEATURES: https://www.biostars.org/p/351551/
     pheatmap(heatmap, scale = "row", main = input$proteinchoice3, show_rownames=F, cluster_cols=T, cluster_rows=T,
             cex=1, clustering_distance_rows="euclidean", cex=1,
             clustering_distance_cols="euclidean", clustering_method="complete", border_color=FALSE)
    setHook("grid.newpage", NULL, "replace")
    grid.text("Fractions", y=-0.07, gp=gpar(fontsize=16))
    grid.text("Samples", x=-0.07, rot=90, gp=gpar(fontsize=16))
    
    

    

    # 
    # reshape(data = subset3, direction = "wide",
    #         timevar = Fraction,
    #         idvar = Protein,
    #         v.names = Sample)
    # subset3$Sample <- as.character(subset3$Sample)
    # subset3$Fraction <- as.character(subset3$Fraction)
    # 
    # 
    # subset3$Protein_Sample <- str_c(subset3$Protein,'_',subset3$Sample)
    # subset3$Protein_Sample_Fraction <- str_c(subset3$Protein_Sample,'_',subset3$Fraction)
    # View(subset3)
    # 
    # 
    # subset3 = subset(subset3, select = -c(Protein,Sample,Replicate,Protein_Sample))
    # View(subset3)
    # 
    # subset3 <- subset3 %>% remove_rownames %>% column_to_rownames(var="Protein_Sample_Fraction")
    # View(subset3)
    
    # proteinheatmap <- subset3 %>%
    #   pivot_wider(names_from = Fraction, values_from = Intensity)
    # View(proteinheatmap)
    

    # create table with all pairs of sample and replicate

     # SampleRepPairs <- expand.grid(unique(proteinData$Sample), unique(proteinData$Replicate))
     # SampleRepPairs <- as.data.frame(SampleRepPairs)
     # 
     # View(SampleRepPairs)
     # View(proteinData)
     # 
     # print(class(proteinData))
     # print(class(SampleRepPairs))
     # 
     # 
     # SampleRepPairs2 <- apply(SampleRepPairs, 1, function(i) {
     #   (proteinData$Sample==i$Sample) & (proteinData$Replicate==i$Replicate)
     #   return(SampleRepPairs2)
     # }
     # )
     
    
# 
#     replicate3 <- as.integer(input$replicate3)
#     
#      subset3 <- proteinData[(proteinData$Replicate %in% replicate3) & (proteinData$Protein==input$proteinchoice3), ]
#      View(subset)
#      
#      subset3 <- subset3 %>%
#        group_by(Sample, Replicate, Protein) %>%
#        mutate(Intensity = Intensity/sum(Intensity))
#      View(subset3)
#      
#      
#      subset3$Sample <- as.character(subset3$Sample)
#      subset3$Fraction <- as.character(subset3$Fraction)
#      View(subset3)
#      
#      subset3$Protein_Sample <- str_c(subset3$Protein,'_',subset3$Sample)
#      subset3$Protein_Sample_Fraction <- str_c(subset3$Protein_Sample,'_',subset3$Fraction)
#      View(subset3)
#      
#      subset3 = subset(subset3, select = -c(Protein,Sample,Replicate,Protein_Sample))
#      
#      View(subset3)
#      
#      subset3 <- subset3 %>% remove_rownames %>% column_to_rownames(var="Protein_Sample_Fraction")
#      View(subset3)
#      
#      proteinheatmap <- subset3 %>%
#        pivot_wider(names_from = Fraction, values_from = Intensity)
#      View(proteinheatmap)
#      
#      sub1 <- proteinData %>%
#        mutate(prot_samp = paste0(Protein, " - ", Sample)) %>% 
#        pivot_wider(
#          values_from = Intensity,
#          names_from = Fraction
#        ) 
#      sub1 = subset(sub1, select = -c(Protein,Sample,Replicate))
#      sub1 <- sub1 %>%
#        mutate(prot_samp = paste0(prot_samp, " - ", fraction))
#      
#      rownames(sub1) <- sub1$prot_samp
#      View(sub1)
#      
     

    # proteinheatmap <- proteinData %>%
    # group_by(Fraction, Sample, Replicate) %>%
    #   pivot_wider(names_from = Fraction, values_from = Intensity)
    # View(proteinheatmap)
    # 

  })
  
  
  
  
  # 
  # output$heatmap <- renderPlot ({
  #   req(input$file)
  # 
  #   # call
  #   print("first")
  #   proteinData <- protein()

    # ggplot(proteinData, aes(Fraction, Protein,  fill=Intensity)) +
    #   geom_tile(colour = "white", na.rm = TRUE)

    # proteinheatmap <- proteinData %>%
    #   group_by(Fraction, Sample, Replicate) %>%
    #   pivot_wider(names_from = Fraction, values_from = Intensity)
    
    # proteinheatmap <- filter(Sample==as.integer(input$sample))
    # if(input$sample=="1")
    #   proteinheatmap <- proteinheatmap %>%
    #   filter(Sample=="1" & Replicate=="1")
    # View(proteinheatmap)
    
    # if(input$replicate3=="Both")
    #   replicate3 <- 1:2
    # else
    #   replicate3 <- as.integer(input$replicate3)
    # 
    # subset3 <- proteinData[(proteinData$Replicate %in% replicate3) & (proteinData$Protein==input$proteinchoice3), ]
    # View(subset3)
    # 
    # subsetheatmap <- lapply(subset3, combn(unique(subset3$Sample, 2)))
    
    # subsetheatmap <- combn(unique(subset3$Sample), 2)
    
    # subsetheatmap <- unique(subset3[c("Sample","Replicate")])
    # 
    # subsetheatmap <- subset3[c("Sample","Replicate"),]
    # subsetheatmap <- combn(unique(subset3$Sample), 2)
    # 
    # View(subsetheatmap)
    # 
    # 
    # View(subsetheatmap)

    # subsetheatmap <- expand.grid(subset3$Sample, subset3$Replicate)
    
    
    # View(subsetheatmap)
    # subset3 <- CJ(subset3$Sample, subset3$Replicate, unique = TRUE)
    # View(subset3)
    
    # & (proteinData$Sample==input$sample)

    
    # allow user to select protein and replicate and filter
    # lapply over unique pairings of sample and replicate using tidy format
    # then convert to wide format and change proteins into row names
    # lapply over the unique pairings?? just output one heatmap at a time
    # make sure to scale rows, cluster
    
    # move overlay into individual and update multiple
    
    # this app can visualize all sorts of CF/MS data 
    
    # show github, email
    
    # overlay protein using same code but modify it so that it's %in% protein 
    # to select multiple proteins to overlay like a checkbox of sorts?
    # put in the replicates and color code?
    
    
    # sample <- as.integer(input$sample)
    # proteinheatmap[1:14, ]) {
    #   proteinheatmap <- remove_rownames %>% column_to_rownames(var="Protein")
    #   proteinheatmap <- as.matrix(proteinheatmap)
    #   proteinheatmap <- pheatmap(proteinheatmap)
    #   
    # }
    
    # proteinheatmap <- as.data.frame(proteinheatmap)
    # proteinheatmap <- rownames(proteinheatmap) <- proteinheatmap$Protein
    # View(proteinheatmap)
    # proteinheatmap <- remove_rownames %>% column_to_rownames(var="Protein")
    # proteinheatmap <- as.matrix(proteinheatmap)
    # proteinheatmap <- pheatmap(proteinheatmap)
    
      # proteinheatmap <- proteinheatmap[1:14, ]     # for-loop over rows
    
      
      # group_by(Protein) %>%


    # View(proteinheatmap)
    # heatmap <- pheatmap(heatmapall)
    # print(heatmapall)
    # 

    
    
    

      

  
}

# Run the app ----
shinyApp(ui, server)