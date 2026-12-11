# 1. Instalar los paquetes de conexión con GitHub (solo la primera vez)
install.packages(c("usethis", "gitcreds"))

# 2. Presentarte ante Git (poné tu nombre y el mismo mail de tu cuenta de GitHub)
usethis::use_git_config(
  user.name = "LC",
  user.email = "lauraandreacardozo2025-cmd"
)

# 3. Iniciar Git en tu proyecto local y hacer el primer guardado (commit)
usethis::use_git()

usethis::create_github_token()

gitcreds::gitcreds_set()

###subir el proyecto
usethis::use_github(private = FALSE)
 