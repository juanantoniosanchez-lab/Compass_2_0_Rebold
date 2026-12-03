# auth_helpers.R

library(sodium)
library(dplyr)
library(tibble)

# Define la ruta al fichero de usuarios de forma centralizada
USER_DB_PATH <- "usuarios_seguros.rds"

#' Inicializa la base de datos de usuarios si no existe
initialize_user_db <- function() {
  if (!file.exists(USER_DB_PATH)) {
    default_users <- tibble::tibble(
      usuario = "admin",
      password_hash = sodium::password_store("Ispd_1234"),
      rol = "admin",
      pais = "España",      ## <-- NUEVO CAMPO
      compania = "ISPD",    ## <-- NUEVO CAMPO
      email = "admin@compass.com",
      fecha_creacion = Sys.time()
    )
    saveRDS(default_users, USER_DB_PATH)
    cat("Base de datos de usuarios no encontrada. Se ha creado una nueva con el usuario 'admin'.\n")
  }
}

#' Añade un nuevo usuario a la base de datos
add_user <- function(usuario, password, rol, pais, compania, email) { ## <-- NUEVOS ARGUMENTOS
  if (!file.exists(USER_DB_PATH)) {
    stop("La base de datos de usuarios no ha sido inicializada.")
  }
  
  users <- readRDS(USER_DB_PATH)
  
  if (usuario %in% users$usuario) {
    warning(sprintf("El usuario '%s' ya existe.", usuario))
    return(FALSE)
  }
  
  new_user <- tibble::tibble(
    usuario = usuario,
    password_hash = sodium::password_store(password),
    rol = rol,
    pais = pais,             ## <-- NUEVO CAMPO
    compania = compania,       ## <-- NUEVO CAMPO
    email = email,
    fecha_creacion = Sys.time()
  )
  
  updated_users <- bind_rows(users, new_user)
  saveRDS(updated_users, USER_DB_PATH)
  return(TRUE)
}

#' Verifica las credenciales de un usuario
verify_user <- function(usuario, password) {
  if (!file.exists(USER_DB_PATH)) {
    return(NULL)
  }
  
  users <- readRDS(USER_DB_PATH)
  user_data <- users %>% filter(usuario == !!usuario)
  
  if (nrow(user_data) == 1) {
    if (sodium::password_verify(user_data$password_hash, password)) {
      # --- INICIO DEL CAMBIO ---
      # Ahora devolvemos una lista con más información
      return(list(
        usuario = user_data$usuario, 
        rol = user_data$rol,
        pais = user_data$pais,
        compania = user_data$compania, 
        email = user_data$email
      ))
      # --- FIN DEL CAMBIO ---
    }
  }
  
  return(NULL)
}

#' Obtiene la lista de usuarios para mostrar en la UI (sin hashes)
get_user_list_safe <- function() {
  if (!file.exists(USER_DB_PATH)) {
    return(tibble::tibble(
      usuario = character(0),
      rol = character(0),
      pais = character(0),       ## <-- NUEVO CAMPO
      compania = character(0), ## <-- NUEVO CAMPO
      email = character(0),
      fecha_creacion = as.POSIXct(character(0))
    ))
  }
  
  readRDS(USER_DB_PATH) %>%
    select(-password_hash)
}


#' Elimina un usuario de la base de datos
delete_user <- function(usuario_a_eliminar) {
  if (!file.exists(USER_DB_PATH)) {
    warning("Intento de eliminar usuario, pero la base de datos no existe.")
    return(FALSE)
  }
  
  users <- readRDS(USER_DB_PATH)
  
  if (!usuario_a_eliminar %in% users$usuario) {
    warning(sprintf("Intento de eliminar un usuario que no existe: %s", usuario_a_eliminar))
    return(FALSE)
  }
  
  users_actualizados <- users %>% filter(usuario != usuario_a_eliminar)
  
  saveRDS(users_actualizados, USER_DB_PATH)
  return(TRUE)
}

#' Un administrador resetea la contraseña de un usuario
#'
#' @param usuario_a_resetear El nombre del usuario.
#' @param nueva_pass_temporal La nueva contraseña temporal.
#' @return TRUE si se reseteó con éxito, FALSE en caso contrario.
admin_reset_password <- function(usuario_a_resetear, nueva_pass_temporal) {
  users <- readRDS(USER_DB_PATH)
  
  # 1. Verificar que el usuario existe
  if (!usuario_a_resetear %in% users$usuario) {
    warning(sprintf("Intento de resetear contraseña de un usuario que no existe: %s", usuario_a_resetear))
    return(FALSE)
  }
  
  # 2. Hashear la nueva contraseña temporal
  nuevo_hash <- sodium::password_store(nueva_pass_temporal)
  
  # 3. Actualizar el hash en la base de datos
  users$password_hash[users$usuario == usuario_a_resetear] <- nuevo_hash
  saveRDS(users, USER_DB_PATH)
  
  return(TRUE)
}


#' Cambia la contraseña de un usuario existente
#'
#' @param usuario El nombre del usuario que cambia la contraseña.
#' @param pass_antigua La contraseña actual para verificación.
#' @param pass_nueva La nueva contraseña a establecer.
#' @return Una lista con 'success' (TRUE/FALSE) y 'message' (un mensaje de estado).
change_password <- function(usuario, pass_antigua, pass_nueva) {
  
  users <- readRDS(USER_DB_PATH)
  user_data <- users %>% filter(usuario == !!usuario)
  
  # 1. Verificar que el usuario existe
  if (nrow(user_data) == 0) {
    return(list(success = FALSE, message = "El usuario no existe."))
  }
  
  # 2. Verificar que la contraseña antigua es correcta
  if (!sodium::password_verify(user_data$password_hash, pass_antigua)) {
    return(list(success = FALSE, message = "La contraseña actual es incorrecta."))
  }
  
  # 3. Hashear la nueva contraseña
  nuevo_hash <- sodium::password_store(pass_nueva)
  
  # 4. Actualizar el hash en la base de datos
  users$password_hash[users$usuario == usuario] <- nuevo_hash
  saveRDS(users, USER_DB_PATH)
  
  return(list(success = TRUE, message = "Contraseña actualizada con éxito."))
}