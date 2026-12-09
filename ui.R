ui <- fluidPage(
  
  titlePanel("Ontario University Explorer"),
  
  sidebarLayout(
    
    sidebarPanel(
      h4("Filters"),
      p("University and program filters will go here.")
    ),
    
    mainPanel(
      h4("University and Program Comparison"),
      p("Visualizations will go here.")
    )
    
  )
  
)