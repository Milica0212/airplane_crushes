
library(shiny)
#install.packages("leaflet")
library(leaflet)
library(dplyr)
#install.packages("readxl")
library(readxl)
library(ggplot2)
library(bslib)
library(DT)

konacnabaza <- read_excel("konacnabaza22222.xlsx")

konacnabaza <- as_tibble(konacnabaza)


konacnabaza$Latitude <-  as.numeric(konacnabaza$Latitude)
konacnabaza$Longitude <-  as.numeric(konacnabaza$Longitude)
konacnabaza=filter(konacnabaza, Latitude != "NA", Longitude!= "NA") # removing NA values

konacnabaza$year<-format(konacnabaza$Date, format="%Y")



ui<- navbarPage("Airplane crushes", theme = bs_theme(version = version_default(),bootswatch = "morph"),
                  tabPanel("Mapa", leafletOutput("Map" ,height=1200 ),
                          absolutePanel( top = 60, right = 20,left = "auto",bottom = "auto", width = 330, height = "auto", 
                                         
                                              )),
                                                              
                tabPanel("Baza podataka i grafici", sidebarLayout(
                  sidebarPanel(
                    textOutput("panel"),
                    selectInput("ulaz","Izaberite komponentu zavisnosti", choices = c("Tip aviona"="TYPE","godine"="year")),
                    radioButtons("dijagram","Izaberite dijagram",choices = c("Barplot","Kruzni dijagram")),
                    checkboxInput(inputId = "show_data",label = "prikazi",value = TRUE)
                  ),
                  
                  mainPanel(
                    tabsetPanel(
                      id="tabset",
                      tabPanel("Aplikacija",plotOutput(outputId = "grafik", height = "300"),
                               
                )
                        
                         
                         ),
                
               DT::dataTableOutput(outputId = "mojabaza",height = "auto",fill = TRUE) 
                
)

) )
)


server <- function(input, output) {
  
  pal<-colorFactor(pal= c("slateblue2", "slateblue","violet","purple","skyblue","aquamarine2","darkseagreen2","skyblue3",
  "violetred"),domain = c("airbus","OTHER","boeing","tupolev", "fokker","antonov","DHC","beechcraft","douglas"))
  
  

    output$Map <-renderLeaflet({
      
      Map<-leaflet(data = konacnabaza, options = leafletOptions(minZoom = 3,maxZoom = 10))
      Map<-addTiles(Map)
      Map<-setMaxBounds(Map, -180,-50,180,40)
      Map<-addCircleMarkers(Map,lng = ~Longitude,lat = ~Latitude, radius = 3, color =~pal(TYPE))
      Map<-addLegend(Map, pal = pal, values = konacnabaza$TYPE,opacity = 1, na.label = "Not a")
    })
    
    output$grafik<-renderPlot({
      if(input$dijagram=="Barplot") {
        ggplot(data=konacnabaza,aes_string(x=input$ulaz))+
          geom_bar(fill="skyblue",color = "darkblue")
      }
      else if(input$dijagram=="Kruzni dijagram") {
        pie <- ggplot(konacnabaza, aes(x = "", fill = factor(!!sym(input$ulaz)))) + 
          geom_bar(width = 1) +
          theme(axis.line = element_blank(), #izbacujemo x-osu i y-osu 
                plot.title = element_text(hjust=0.5))
        pie + coord_polar(theta = "y")
      }
      
      })
      
    
    
    
    
    baza2=konacnabaza[sample(nrow(konacnabaza),200),]
    output$mojabaza<-DT::renderDataTable({
      if(input$show_data){
        datatable(baza2)
      }
    })
}




# Run the application 
shinyApp(ui = ui, server = server)
