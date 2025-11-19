
library(readxl)
library(shiny)
library(leaflet)
library(dplyr)
library(sf)
library(rgdal)

df <- read_excel("C:/Users/manel/Downloads/base IDR 2021 (1).xlsx", skip = 3)
print(names(df))
df <- df[-nrow(df), ]

head(df)

print(dim(df))



# Get the names of all columns
column_names <- colnames(df)
# Print the names of all columns
print("Column names:")
print(column_names)




#PREPROCESSING
# View the updated data frame to verify changes
head(df)

print(df$`Code  délégation`[1:5])

print(df[1:5, 3])
df <- df[, -3]

names(df)[3] <- "code_delegation"
colnames(df)[1:2] <- c("gouvernorat", "delegation")
head(df)
print(dim(df))



#MISSING VALUES
library(zoo)
df$gouvernorat <- zoo::na.locf(df$gouvernorat, na.rm = FALSE)
head(df)

# Calculate total number of missing values in the data frame
total_na <- sum(is.na(df))

# Print the result
print(total_na)



# Remove commas and convert to numeric for all columns
df <- df %>%
  mutate(across(-(1:3), ~ as.numeric(gsub(",", "", .))))


# Remove columns that contain only NA values
df_cleaned <- df %>%
  select(where(~ !all(is.na(.))))
print(dim(df_cleaned))
print(names(df_cleaned))


library(VIM)
# Exclude the first 3 columns
df_to_impute <- df_cleaned[, -c(1:3)]

# Perform KNN Imputation
df_imputed_subset <- kNN(df_to_impute, k = 5)  

# Combine the imputed part back with the first 3 columns
df_imputed <- cbind(df_cleaned[, 1:3], df_imputed_subset)

# Remove additional columns created by kNN function that indicate which values were imputed
df_imputed <- df_imputed[, !grepl("imp", names(df_imputed))]

# View the summary of the imputed data
summary(df_imputed)
print(dim(df_imputed))


# Calculate total number of missing values in the data frame
total_na <- sum(is.na(df_imputed))

# Print the result
print(total_na)


#PCA
library(FactoMineR)
library(factoextra)
library(dplyr)

col_names <- names(df_imputed)
print(col_names)


X1=as.matrix(df_imputed[,7:11])
res.pca1 <- PCA (X1,graph=FALSE)
head(res.pca1$eig)
library(factoextra)
fviz_eig(res.pca1, addlabels = TRUE) +
  ggtitle("Diagramme de l'éboulis : Valeurs propres")
res.pca1$var$coord


# Extract the first two PCA dimensions
pca1_scores <- as.data.frame(res.pca1$ind$coord[, 1:2])


# Check if pca_scores is created correctly and has the expected columns
str(pca1_scores)
head(pca1_scores)

# Assign column names to pca_scores
colnames(pca1_scores) <- c("Accès aux Services Essentiels et Infrastructure", "Infrastructure et Connectivité Routière")

# Combine with the original columns from df_cleaned
df_pca1 <- df_imputed %>%
  select(gouvernorat, delegation,code_delegation) %>%
  bind_cols(pca1_scores)

# View the resulting DataFrame
head(df_pca1)

###############################################


X2=as.matrix(df_imputed[,12:15])
res.pca2 <- PCA (X2,graph=FALSE)
head(res.pca2$eig)
fviz_eig(res.pca2, addlabels = TRUE) +
  ggtitle("Diagramme de l'éboulis : Valeurs propres")
res.pca2$var$coord


# Extract the first two PCA dimensions
pca2_scores <- as.data.frame(res.pca2$ind$coord[, 1:2])



# Assign column names to pca_scores
colnames(pca2_scores) <- c("Capacité Hospitalière", "Disponibilité des Professionnels de Santé et Pharmacies")

# Combine with the original columns from df_cleaned
df_pca2 <- df_imputed %>%
  select(gouvernorat, delegation,code_delegation) %>%
  bind_cols(pca2_scores)

# View the resulting DataFrame
head(df_pca2)
###################################################

X3=as.matrix(df_imputed[,23:30])
res.pca3 <- PCA (X3,graph=FALSE)
head(res.pca3$eig)
library(factoextra)
fviz_eig(res.pca3, addlabels = TRUE) +
  ggtitle("Diagramme de l'éboulis : Valeurs propres")
res.pca3$var$coord

# Extract the first two PCA dimensions
pca3_scores <- as.data.frame(res.pca3$ind$coord[, 1:3])

# Assign column names to pca_scores
colnames(pca3_scores) <- c("Diversité des Services de Loisirs", "Services Sportifs et Récréatifs","Services pour Enfants et Jeunes")

df_pca3 <- df_imputed %>%
  select(gouvernorat, delegation,code_delegation,code_delegation) %>%
  bind_cols(pca3_scores)

# View the resulting DataFrame
head(df_pca3)

#########################

X4=as.matrix(df_imputed[,31:36])
res.pca4 <- PCA (X4,graph=FALSE)
head(res.pca4$eig)
fviz_eig(res.pca4, addlabels = TRUE) +
  ggtitle("Diagramme de l'éboulis : Valeurs propres")
res.pca4$var$coord

# Extract the first two PCA dimensions
pca4_scores <- as.data.frame(res.pca4$ind$coord[, 1:2])

# Assign column names to pca_scores
colnames(pca4_scores) <- c("Indicateurs de Précarité", "Dynamique Migratoire")

df_pca4 <- df_imputed %>%
  select(gouvernorat, delegation,code_delegation,code_delegation) %>%
  bind_cols(pca4_scores)

# View the resulting DataFrame
head(df_pca4)

#########################

X5=as.matrix(df_imputed[,37:39])
res.pca5 <- PCA (X5,graph=FALSE)
head(res.pca5$eig)
library(factoextra)
fviz_eig(res.pca5, addlabels = TRUE) +
  ggtitle("Diagramme de l'éboulis : Valeurs propres")
res.pca5$var$coord

# Extract the first two PCA dimensions
pca5_scores <- as.data.frame(res.pca5$ind$coord[, 1:2])

# Assign column names to pca_scores
colnames(pca5_scores) <- c("Ressources Éducatives","Qualité et Accessibilité Éducative")

# Combine with the original columns from df_cleaned
df_pca5 <- df_imputed %>%
  select(gouvernorat, delegation,code_delegation) %>%
  bind_cols(pca5_scores)

# View the resulting DataFrame
head(df_pca5)

#########################

X6=as.matrix(df_imputed[,40:54])
res.pca6 <- PCA (X6,graph=FALSE)
head(res.pca6$eig)
library(factoextra)
fviz_eig(res.pca6, addlabels = TRUE) +
  ggtitle("Diagramme de l'éboulis : Valeurs propres")
res.pca6$var$coord


# Extract the first two PCA dimensions
pca6_scores <- as.data.frame(res.pca6$ind$coord[, 1:4])

# Assign column names to pca_scores
colnames(pca6_scores) <- c("Activité Économique Globale", "Dynamique de l'Emploi","Opportunités de Placement", "Diversification et Concentration d'Emploi")


# Combine with the original columns from df_cleaned
df_pca6 <- df_imputed %>%
  select(gouvernorat, delegation,code_delegation) %>%
  bind_cols(pca6_scores)

# View the resulting DataFrame
head(df_pca6)






# Create a list of the dataframes
df_list <- list(df_pca1, df_pca2, df_pca3,df_pca4,df_pca5,df_pca6)

# Use Reduce to iteratively merge the dataframes in the list
df_combined <- Reduce(function(x, y) merge(x, y, by = c("gouvernorat", "delegation","code_delegation")), df_list)

# View the resulting dataframe
head(df_combined)



df_final <- df_combined %>%
  select(gouvernorat, where(is.numeric)) %>%  # Select 'gouvernorat' and numeric columns
  group_by(gouvernorat) %>%
  summarise_all(.funs = sum, na.rm = TRUE)
head(df_final)



# Data preparation

#DISTRICT
districts <- c("District 1", "District 2", "District 3", "District 4", "District 5")

states <- list(
  c("Bizerte", "Beja", "Jendouba", "Le Kef"),
  c("Tunis", "Ben Arous", "Mannouba", "Ariana", "Nabeul", "Zaghouan"),
  c("Siliana", "Sousse", "Monastir", "Mahdia", "Kairouan", "Kasserine"),
  c("Sidi Bouzid", "Gafsa", "Tozeur", "Sfax"),
  c("Medenine", "Gabes", "Tataouine", "Kebeli")
)

districts_data <- data.frame(district = districts, states = I(states), stringsAsFactors = FALSE)
head(districts_data)
# Function to map states to districts
map_to_district <- function(state) {
  for (i in 1:nrow(districts_data)) {
    if (state %in% districts_data$states[[i]]) {
      return(districts_data$district[i])
    }
  }
  return(NA)
}

# Assuming df2 is your dataframe containing gouvernorat and variables
df_final <- df_final %>%
  mutate(district = sapply(gouvernorat, map_to_district))
head(df_final)
print(names(df_final))
print(unique(df_final$gouvernorat))

#OFFICE
offices <- c("CGDR", "ODNO", "ODCE", "ODCO", "ODS")
gouvernorats_list <- list(
  c("Bizerte", "Tunis", "Ariana", "Mannouba", "Ben Arous", "Zaghouan", "Nabeul"),   
  c("Jendouba", "Beja", "Le Kef", "Siliana"),                                        
  c("Sousse", "Monastir", "Mahdia","Sfax"),                                                
  c("Kairouan", "Kasserine", "Sidi Bouzid"),                                            
  c("Gabes", "Medenine", "Tataouine","Gafsa", "Tozeur", "Kebeli")                                                                                                
)

# Create a dataframe to map gouvernorats to offices
offices_data <- data.frame(office = offices, gouvernorats = I(gouvernorats_list), stringsAsFactors = FALSE)

# Function to map gouvernorats to offices
map_to_office <- function(gouvernorat) {
  for (i in 1:nrow(offices_data)) {
    if (gouvernorat %in% offices_data$gouvernorats[[i]]) {
      return(offices_data$office[i])
    }
  }
  return(NA)
}

# Assuming df_final is your dataframe containing gouvernorat and variables
df_final <- df_final %>%
  mutate(office = sapply(gouvernorat, map_to_office))

print(names(df_final))


#DIFFERENCE

# Create df_mean1 with means for each district
df_mean1 <- df_final %>%
  group_by(district) %>%  # Group by district
  summarise(across(3:17, ~ mean(.x, na.rm = TRUE)), .groups = 'drop') %>%
  rename(District = district)  # Rename the district column to District
head(df_mean1)

# Create df_mean2 with means for each office
df_mean2 <- df_final %>%
  group_by(office) %>%  # Group by office
  summarise(across(3:17, ~ mean(.x, na.rm = TRUE)), .groups = 'drop') %>%
  rename(Office = office)  # Rename the office column to Office
head(df_mean2)


# Define pairs of districts and offices
pairs <- tibble(
  District = c("District 1", "District 2", "District 3", "District 4", "District 5"),
  Office = c("ODNO","CGDR", "ODCE", "ODCO", "ODS")
)

# Create an empty data frame to store differences
df_diff <- tibble()

# Iterate over each pair of district and office
for (i in seq_along(pairs$District)) {
  district <- pairs$District[i]
  office <- pairs$Office[i]
  
  # Extract means for the current district and office
  district_means <- df_mean1 %>%
    filter(District == district) %>%
    select(-District) %>%
    unlist()
  
  office_means <- df_mean2 %>%
    filter(Office == office) %>%
    select(-Office) %>%
    unlist()
  
  # Ensure both vectors have the same length
  if (length(district_means) == length(office_means)) {
    # Calculate differences
    differences <- district_means - office_means
    
    # Create a row for the differences
    row <- tibble(
      `District-Office` = paste(district, office, sep = " - "),
      !!!setNames(as.list(differences), names(differences))
    )
    
    # Append row to df_diff
    df_diff <- bind_rows(df_diff, row)
  } else {
    warning(paste("Length mismatch for", district, office))
  }
}

# Ensure column names match the variables from df_mean1
colnames(df_diff) <- c("District-Office", colnames(df_mean1)[-1])
head(df_diff)


library(writexl)
# Save df_diff to an Excel file
write_xlsx(df_diff, path = "df_diff.xlsx")
getwd()




# Load necessary libraries
library(shiny)
library(leaflet)
library(dplyr)
library(sf)
library(jsonlite)
library(dplyr)
library(sf)


#IMPORTING THE GEOJSON FILE
geojson_path <- "C:\\Users\\manel\\Downloads\\TN-delegations.geojson"

# Read the GeoJSON file
df_geojson <- st_read(geojson_path)

print(names(df_geojson))
print(unique(df_geojson$gouv_fr))
print(unique(df_final$gouvernorat))
df_geojson$gouv_fr[df_geojson$gouv_fr == "Jandouba"] <- "Jendouba"
df_geojson$gouv_fr[df_geojson$gouv_fr == "Le kef"] <- "Le Kef"
df_geojson$gouv_fr[df_geojson$gouv_fr == "Kebili"] <- "Kebeli"
df_geojson$gouv_fr[df_geojson$gouv_fr == "Mednine"] <- "Medenine"

merged_data <- df_geojson %>%
  left_join(df_final, by = c("gouv_fr" = "gouvernorat"))


#APP
# UI
ui <- fluidPage(
  titlePanel("Choropleth Map"),
  sidebarLayout(
    sidebarPanel(
      uiOutput("variable_ui"),  # Use dynamic UI output
      radioButtons("split_by", "Split By",
                   choices = list("Gouvernorat" = "gouvernorat", "District" = "district", "Office" = "office"),
                   selected = "gouvernorat")
    ),
    mainPanel(
      leafletOutput("map")
    )
  )
)


server <- function(input, output, session) {
  
  # Dynamic UI for variable selection
  output$variable_ui <- renderUI({
    variable_names <- names(df_final)[3:17]
    
    selectInput("variable", "Select Variable",
                choices = setNames(variable_names, variable_names),
                selected = variable_names[1])
  })
  
  # Reactive expression to get the selected variable
  selected_var <- reactive({
    req(input$variable)  # Ensure that input$variable is available
    input$variable
  })
  
  # Reactive expression to get the data to display
  data_to_display <- reactive({
    var_name <- selected_var()
    
    # Ensure the selected variable exists in the data frame
    req(var_name %in% names(df_final))
    
    # Convert the selected variable to numeric if it's not already
    df_final[[var_name]] <- as.numeric(df_final[[var_name]])
    
    
    # Summarise based on split_by input
    if (input$split_by == "gouvernorat") {
      df_grouped <- df_final %>%
        group_by(gouvernorat) %>%
        summarise(value = mean(.data[[var_name]], na.rm = TRUE))
    } else if (input$split_by == "district") {
      df_grouped <- df_final %>%
        group_by(district) %>%
        summarise(value = mean(.data[[var_name]], na.rm = TRUE))
    } else {  # Office
      df_grouped <- df_final %>%
        group_by(office) %>%
        summarise(value = mean(.data[[var_name]], na.rm = TRUE))
    }
    
    df_grouped
  })
  
  # Render the leaflet map
  output$map <- renderLeaflet({
    map_data <- data_to_display()
    
    # Check if map_data is valid
    if (is.null(map_data) || nrow(map_data) == 0) {
      showNotification("No data to display on the map", type = "warning")
      return(NULL)
    }
    
    # Merge map data with GeoJSON data
    geo_data <- merged_data %>%
      left_join(map_data, by = if (input$split_by == "gouvernorat") c("gouv_fr" = "gouvernorat") 
                else if (input$split_by == "district") c("district" = "district") 
                else c("office" = "office"))
    
    # Create a color palette with the correct domain
    palette <- colorNumeric("YlOrRd", domain = na.omit(geo_data$value), na.color = "grey")
    
    leaflet(data = geo_data) %>%
      addTiles() %>%
      addPolygons(
        fillColor = ~palette(value),
        weight = 1,
        opacity = 1,
        color = "white",
        dashArray = "3",
        fillOpacity = 0.7,
        highlightOptions = highlightOptions(
          weight = 5,
          color = "#666",
          dashArray = "",
          fillOpacity = 0.7,
          bringToFront = TRUE
        ),
        label = ~paste(
          if (input$split_by == "gouvernorat") gouv_fr
          else if (input$split_by == "district") district
          else office, "<br>", value
        )
      ) %>%
      addLegend(
        pal = palette,
        values = geo_data$value,
        title = paste("Mean Value of", input$variable),
        position = "bottomright"
      )
  })
}


# Run the application
shinyApp(ui = ui, server = server)

