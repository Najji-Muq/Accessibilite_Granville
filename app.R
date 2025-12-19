library(shiny)
library(leaflet)
library(sf)
library(leaflet.providers)
library(leaflet.esri)
library(png)
library(DT)
library(dplyr)
library(leaflet)
library(mapview)
library(leafpop)
library(markdown)
library(readr)
library(mapsf)
library(ggplot2)
library(shinythemes)
library(readxl)

# Désactiver la lecture des coordonnées z
options("sf_z_range" = FALSE)


# Lecture du geopackage avec un système de projection Lambert 93
geopackage <- st_read(dsn = "www/data/Normandie.shp", quiet = TRUE) %>% st_transform(4326)
obstacles <- st_read(dsn = "www/data/Obstacles.shp", quiet = TRUE) %>% st_zm() %>% st_transform(4326)
troncon <- st_read(dsn = "www/data/troncons.gpkg", layer = "troncons") %>% st_zm() %>% st_transform(4326)
noeuds <- st_read(dsn = "www/data/noeuds.gpkg", layer = "NOEUDS_CHEMINEMENT") %>% st_zm()  %>% st_transform(4326)
erp <- st_read(dsn = "www/data/ERP.gpkg", layer = "ERP") %>% st_transform(4326)
pmr <- st_read(dsn = "www/data/stationnement_pmr.gpkg", layer = "STATIONNEMENT_PMR") %>% st_transform(4326)
Data <- read.csv("www/data/Obstacles.csv", encoding="UTF-8", sep=";")

# Affichage des infobulles
obstacles$tooltip <- sprintf(
  "<h4>Obstacles</h4>
  Type d'obstacle : %s<br>
  Largeur utile : %s cm<br>
  Longueur de l'obstacle : %s cm",
  obstacles$typeObstac, obstacles$largeurUti, obstacles$longueurOb
) %>% lapply(htmltools::HTML)



# Interface utilisateur (UI)
ui <- fluidPage(theme = shinytheme("cerulean"),title = "PAVE Granville",
                  fluidRow(titlePanel(h1(strong('Plan de mise en accessibilité de la voirie et des espaces publics',style="color:black"))),
                      style = "height: 350px;
                        background-image : url(static/38119_653_WEB-HANDICOM-2000X700px-02-21-NG.jpg);
                        background-size : cover", 
                      align = "center"
                  ),
                  navbarPage(
                    title = "PAVE",tabPanel("Accueil",icon=icon("home"),
                            
                            fluidRow(
                                column(2, img(src="static/accessibilite.jpg", alt = "Image non trouvée", style="padding-top: 40px;width:100%;")),
                                     
                                column(8,
                                       
                                       br(),
                                       h5( p("L'accessibilité est un concept qui vise à rendre les environnements, produits et services accessibles à toutes les personnes, indépendamment de leurs capacités physiques. Il s'agit de supprimer les obstacles et les barrières qui peuvent empêcher certaines personnes de participer à la société."),
                                           
                                           
                                           p("L'importance de l'accessibilité réside dans le fait qu'elle garantit l'égalité des chances et favorise l'inclusion sociale. En rendant les espaces publics, les transports, les bâtiments et les technologies accessibles, nous permettons à toutes les personnes, y compris celles en situation de handicap, de bénéficier des mêmes droits et opportunités que les autres."),
                                           
                                           p("L'accessibilité ne se limite pas seulement aux personnes en situation de handicap, mais elle profite à l'ensemble de la population. Par exemple, une rampe d'accès pour les personnes en fauteuil roulant facilite également la vie des parents avec poussette, des personnes âgées ou des personnes temporairement blessées."),
                                           
                                           p("En favorisant l'accessibilité, nous créons des environnements inclusifs où chacun peut participer à la vie sociale, économique et culturelle. Cela contribue à construire une société plus équitable, respectueuse de la diversité et où les droits fondamentaux de tous sont respectés."),style="text-align:justify;color:black;background-color:lavender;padding:15px;border-radius:10px"),
                                       br(),br(),
                                       
                                       
                                       h5(p("Le plan de mise en accessibilité à la voirie et à l'espace public (PAVE) est un dispositif qui a pour objectif de rendre les espaces publics accessibles à toutes les personnes, quelles que soient leurs capacités physiques ou sensorielles. Il vise à garantir l'égalité des chances et l'inclusion de tous dans la vie quotidienne."),
                                          
                                          p("Le PAVE consiste en une démarche globale et progressive visant à identifier, évaluer et supprimer les obstacles qui entravent l'accessibilité dans les espaces publics tels que les rues, les trottoirs, les places, les parcs, etc. Il prend en compte les besoins spécifiques des personnes à mobilité réduite, des personnes malvoyantes, malentendantes ou ayant d'autres types de limitations fonctionnelles."),
                                          br(),
                                          p("La mise en œuvre d'un PAVE implique généralement plusieurs étapes :"),
                                          br(),
                                          p("Diagnostic : Une évaluation de l'accessibilité des espaces publics est réalisée pour identifier les obstacles existants. Cela peut comprendre des visites sur le terrain, des analyses techniques et des consultations avec les parties concernées."),
                                          p(" Plan d'actions : Sur la base du diagnostic, un plan d'actions est élaboré pour supprimer les obstacles identifiés et améliorer l'accessibilité globale. Ce plan peut inclure des travaux de réaménagement, l'installation d'équipements spécifiques, des mesures d'information et de sensibilisation, etc.  "),
                                          p(" Mise en œuvre : Les actions prévues dans le plan sont mises en œuvre progressivement, en tenant compte des contraintes budgétaires et opérationnelles. Cela peut impliquer la coordination entre différentes entités, telles que les autorités locales, les services techniques, les associations de personnes handicapées, etc. "),
                                          p(" Suivi et évaluation : Un suivi régulier est effectué pour évaluer l'efficacité des actions entreprises et apporter les ajustements nécessaires. Il est important de favoriser les retours des usagers et de maintenir un dialogue ouvert avec les parties concernées afin de répondre aux besoins en constante évolution. "),
                                          p(" En installant en place un PAVE, les espaces publics deviennent plus accessibles, offrant ainsi un environnement inclusif où chacun peut se déplacer en toute autonomie et participer à la vie de la communauté. "),
                                          style="text-align:justify;color:black;background-color:papayawhip;padding:15px;border-radius:10px"
                                        ),
                                       br(),
                                       column(
                                         h3(p("Standard CNIG  :",style="color:black;text-align:start")),
                                         width=6,style="background-color:white;border-radius: 10px"),align ="center",
                                       
                                       
                                       
                                       br(),  br(),  br(),   
                                       h5(p("Les normes du CNIG (Conseil National de l'Information Géographique) jouent un rôle crucial en matière d'accessibilité en fournissant des lignes directrices et des critères techniques pour la conception et la mise en œuvre des aménagements accessibles dans les espaces publics."),
                                          p("Ces normes définissant des recommandations et des spécifications techniques précisent qui permettent d'assurer l'accessibilité des infrastructures géographiques, telles que les voiries, les bâtiments, les espaces publics, etc. Elles sont élaborées en collaboration avec des experts et des parties concernées, afin de garantir une approche cohérente et pertinente."),
                                          br(),p("Le rôle des normes du CNIG en matière d'accessibilité comprend plusieurs aspects :"),br(),
                                          p("Définition des critères techniques : Les normes accessibles du CNIG donnent les critères techniques spécifiques pour différents types d'aménagements afin de les rendre. Par exemple, elles peuvent fournir des informations sur les dimensions appropriées pour les rampes d'accès, les largeurs de trottoirs, les emplacements de stationnement réservés, les caractéristiques des dispositifs de signalisation adaptés aux personnes malvoyantes, etc."),
                                          p("Harmonisation des pratiques : Les normes du CNIG visent à harmoniser les pratiques en matière d'accessibilité à l'échelle nationale. Elles permettent de fournir des lignes directrices accessibles aux communes aux acteurs impliqués dans la conception, la planification et la réalisation des aménagements. Cela favorise une approche cohérente et garantit un niveau élevé d'accessibilité dans l'ensemble du territoire."),
                                          p("Référence pour les réglementations locales : Les normes du CNIG servent souvent de référence pour l'élaboration des réglementations locales et des documents de planification. Elles peuvent être intégrées dans les codes de la construction, les plans d'urbanisme, les règlements de voirie, etc. Cela permet d'assurer une application uniforme des critères d'accessibilité dans toutes les juridictions locales."),
                                          p("En suivant les normes du CNIG, les professionnels de l'aménagement et les décideurs peuvent s'appuyer sur des recommandations techniques solides pour définir des espaces publics accessibles. Cela contribue à garantir une meilleure qualité de vie pour tous, en favorisant l'autonomie, la mobilité et la participation sociale des personnes en situation de handicap."),
                                          p("")
                                          
                                          ,style="text-align:justify;color:black;background-color:lavender;padding:15px;border-radius:10px")
                                    ),
                                
                                   column(2,
                                      br(),
                                      img(src="static/decret-accessibilite-numerique.webp", alt = "Image non trouvée", height = 200, width = 300),
                                      br(),
                                      br(),
                                      p("Pour plus d'informations, veuillez visiter ce site en cliquant ",
                                      a(href="https://www.ecologie.gouv.fr/laccessibilite-voirie-et-des-espaces-publics", "ici",target="_blank"),style="text-align:center;color:black")
                                    )
                            ),

                            p(em("Développé par"),br("Mustapha NAJJI"),style="text-align:center; font-family: times")
    ),

    
    tabPanel(
      "Carte interactive",
      icon = icon("map"),
      mainPanel(
        leafletOutput("map", width = "150%", height = "800px"),
        br()
      )
    ),
    navbarMenu("Carte PMR", icon = icon("chart-line"),
               tabPanel("Moteur",
                        div(
                              h2("Carte Pente"),
                              img(src='static/Carte pentes et dévers.png', width = "100%", alt = "Image non trouvée")
                        ),
                          div(
                              h2("Carte Covisibilité"),
                              img(src='static/Covisibilité.png', width = "100%", alt = "Image non trouvée")
                          ),
                          div(
                              h2("Carte Ressaut"),
                              img(src='static/Carte des ressauts.png', width = "100%", alt = "Image non trouvée")
                          )
                        
               ),
               tabPanel("Visuel",
                        div(
                              h2("Carte de qualité des bandes d’éveil à la vigilance"),
                              img(src='static/Qualité BEV.png', width = "100%", alt = "Image non trouvée")
                        ),
                          div(
                              h2("Cartes des repères tactiles"),
                              img(src='static/repères tactiles.png', width = "100%", alt = "Image non trouvée")
                          ),
                        
                          
                          div(
                              h2("Carte de contrôle des bandes d'éveil à la vigilance"),
                              img(src='static/Controle_BEV.png', width = "100%", alt = "Image non trouvée")
                          ),
                          div(
                              h2("Carte Covisibilité"),
                              img(src='static/Covisibilité.png', width = "100%", alt = "Image non trouvée")
                          )
               ),
               
               tabPanel("Auditif",
                        div(
                            h2("Carte Covisibilité"),
                            img(src='static/Covisibilité.png', width = "100%", alt = "Image non trouvée")
                        )
               ),
               tabPanel("Cognitif ",
                        div(
                            h2("Carte de qualité des bandes d’éveil à la vigilance"),
                            img(src='static/Qualité BEV.png', width = "100%", alt = "Image non trouvée")
                        ),
                          div(
                              h2("Carte Covisibilité"),
                              img(src='static/Covisibilité.png', width = "100%", alt = "Image non trouvée")
                          )
               ),
               
               tabPanel("Autre",
                          div(
                              h2("Carte de conformité reglementaire CNIG"),
                              img(src='static/reglementaire_CNIG.png', width = "100%", alt = "Image non trouvée")
                          ),
                          div(
                              h2("Carte des types d'équipements"),
                              img(src="static/Carte des Types d'Équipements.png", width = "100%", alt = "Image non trouvée")
                          ),
                          div(
                              h2("Carte des bancs"),
                              img(src='static/Bancs.png', width = "100%", alt = "Image non trouvée")
                          )
               )
               
    ),
    tabPanel("Base de données ",icon=icon("database"), 
              h2("Base de données des obstacles"),
              br(), br(), 
              dataTableOutput(outputId = 'table')
    ),
    tabPanel("Exemple de PAVE",icon=icon("book"),
             p(""),
             p("Exemple de plan de mise en accessibilité a la voirie et espace publique de la ville de Rouen, veuillez visiter ce site en ",
             a(href="https://rouen.fr/sites/default/files/cm/2016-02-22/3-2ann.pdf", "cliquant ici",target="_blank"),style="text-align:center;color:black"),
             p("Réussir l’accessibilité des espaces publics (préparation des Jeux Olympiques et Paralympiques de Paris 2024 ) , veuillez visiter ce site en ",
             a(href="https://www.cerema.fr/fr/centre-ressources/boutique/reussir-accessibilite-espaces-publics", "cliquant ici",target="_blank"),style="text-align:center;color:black")
    )
    
  )  
)

server <- function(input, output) {
  # Variables réactives pour activer/désactiver les fonds de carte
  osm_enabled <- reactiveVal(TRUE)
  google_enabled <- reactiveVal(FALSE)

  output$table = renderDataTable(Data)
  
  # Fonction pour ajouter les fonds de carte en fonction des boutons activés
  add_base_layers <- function(map) {
    if (osm_enabled()) {
      map <- map %>% addTiles(group = "OSM")
    }
    if (google_enabled()) {
      # Utilise leaflet.esri pour ajouter le fond de carte Google Satellite
      map <- map %>% addEsriBasemapLayer("Imagery", group = "Google Satellite")
    }
    return(map)
  }
  
  # Création de la carte interactive
  output$map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$OpenStreetMap) %>%
      addProviderTiles("Esri.WorldImagery") %>%
      add_base_layers() %>%
      addCircleMarkers(data = noeuds, color = "blue", radius = 5, group = "noeuds", stroke = FALSE, fillOpacity = 1) %>%
      addPolygons(data = geopackage, group = "granville", color = "red", fillOpacity = 0, weight = 5) %>% 
      addPolygons(data = erp, group = "erp", color = "YELLOW", fillOpacity = 0.75, weight = 2) %>%
      addCircleMarkers(data = pmr, group = "pmr", color = "darkyellow", fillOpacity = 0.8, radius = 4) %>%
      # addCircleMarkers(data = obstacles, group = "obstacles", label = obstacles$tooltip, popup = obstacles$tooltip, color = "red", radius = 4, fillOpacity = 0.8) %>%      label permet d'afficher au survol les infos, popup permet d'afficher au clic les infos
      addCircleMarkers(data = obstacles, group = "obstacles", label = obstacles$tooltip, color = "red", radius = 4, fillOpacity = 0.8) %>%
      addLayersControl(
        baseGroups = c("OSM", "Google Satellite"), 
        overlayGroups = c("obstacles","noeuds", "troncons", "granville", "erp", "pmr"),
        position = "topright"
      ) %>%
      addPolylines(data = troncon, group = "troncons", color = "orange", fillOpacity = 4, weight = 4)
  })
  
}

shinyApp(ui, server)

