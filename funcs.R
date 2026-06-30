############################-
### FUNCTIONS ###


## ReduceSpatialClustering ####
ReduceSpatialClustering = function(data, minimum.distance){
  #count rows
  row<-1
  
  #repite la operacion hasta que se cumple la condicion de salida
  repeat{
    #contenido de la fila (para no tirar de toda la tabla en todas las operaciones)
    f<-data[row, ]
    
    #genera los limites de la cuadricula de busqueda
    ymax<-f$lat + minimum.distance
    ymin<-f$lat - minimum.distance
    xmax<-f$lon + minimum.distance
    xmin<-f$lon - minimum.distance
    
    #selecciona de la tabla los datos con coordenadas dentro del rectangulo que no tienen las mismas coordenadas que la fila con la que estamos trabajando, y las elimina de la tabla
    data<-data[!((data$lat <= ymax) & (data$lat >= ymin) & (data$lon <= xmax) & (data$lon >= xmin) & (data$lat != f$lat | data$lon != f$lon)), ]
    
    #estima de filas por procesar
    print(paste("Processed rows: ", row, " out of ", nrow(data), sep=""))
    
    #suma 1 al contador de la fila
    row<-row+1
    
    #condicion de salida cuando llega a la ultima fila
    if(row>=nrow(data))break
  }
  
  return(data)
  
}
##

## Kappa Index ####
CalculateKappa <- function(actual, predicted, threshold) {
  # Convertir els valors predits a valors binaris segons el llindar
  binary_predicted <- ifelse(predicted >= threshold, 1, 0)
  
  # Crear una matriu de confusió
  confusion_matrix <- table(actual, binary_predicted)
  
  # Calcular les sumes marginals
  row_sum <- sum(confusion_matrix)
  col_sum <- apply(confusion_matrix, 2, sum)
  
  # Calcular les freqüències esperades
  expected <- outer(row_sum, col_sum) / sum(row_sum)
  
  # Calcular l'índex de Kappa
  observed_agreement <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
  chance_agreement <- sum(diag(expected)) / sum(expected)
  kappa <- (observed_agreement - chance_agreement) / (1 - chance_agreement)
  
  return(kappa)
}

##


## Calc Area Per Cell ####
# Calcular l'àrea d'una cel·la en km² a una latitud determinada
calc_area_per_cell <- function(lat, res_x, res_y) {
  # Radi de la Terra en km
  earth_radius <- 6371
  
  # Convertir la resolució a radiants
  res_x_rad <- res_x * (pi / 180)
  res_y_rad <- res_y * (pi / 180)
  
  # Calcular l'àrea de la cel·la en km²
  area <- (earth_radius^2) * res_x_rad * res_y_rad * cos(lat * (pi / 180))
  return(area)
}
