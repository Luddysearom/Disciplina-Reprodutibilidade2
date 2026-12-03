
# Como ler os dados de dentro do projeto
install.packages("here")
getwd()
dir()
library(here)

fight_meta <- read.csv(here::here("Dados", "fights_meta.csv"))
fight_meta <- read.csv("Dados/fights_meta.csv")

# Sempre vai ser necessário rodar isso, quando estiver em um pc novo
# Trata-se da configuração que você manda o git utilizar
# Esses pacotes auxiliam pessoas que desenvovlem pacotes no R, por exemplo. Já que montagem de pacotes exige versionamento, vamos utilizá-los para fazer versionamento na nossa máquina.
# Outra forma de configurar o git é digitando diretamente no terminal
## git config --global user.name "Luddysearom"
## git config -- global user.email "luddysearom@gmail.com"
libs <- c("usethis", "devtoos", "gitcreds")
if (!requireNamespace(libs, quietly = TRUE)){
  install.packages(libs)
}

library(usethis)
use_git_config(user.name = "Luddysearom", user.email = "luddysearom@gmail.com")

create_github_token()

library(gitcreds)
gitcreds::gitcreds_set()

# agora, vamos começar um projeto versionado.