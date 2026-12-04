VANTAGEM NO PRIMEIRO ROUND EM LUTAS DO UFC: HOMENS VS. MULHERES
================================================================

Projeto desenvolvido para a disciplina de Reprodutibilidade do doutorado.


PERGUNTA
--------

Em lutas do UFC que passaram do primeiro round, a vantagem do vencedor no
primeiro round, medida como a diferença de golpes significativos acertados
(vencedor - perdedor), é diferente entre homens e mulheres?


DADOS
-----

Arquivo:          Dados/ufc_data.csv
Fonte:            estatísticas por luta do UFC Stats (http://www.ufcstats.com)
Unidade amostral: uma luta por linha

Colunas:
  Fight_ID                 URL da luta no UFC Stats (identificador único)
  Round                    Round em que a luta terminou
  Winner / Loser           Nome do vencedor e do perdedor
  Gender                   Categoria da luta (Female / Male)
  sig_str_landed_r1_Diff   Golpes significativos acertados no R1:
                           vencedor - perdedor

Para a análise, foram mantidas apenas as lutas que passaram do primeiro round
(Round > 1) e que têm a métrica do R1 disponível (sem NA), totalizando
1568 lutas.


ESTRUTURA DO REPOSITÓRIO
------------------------

Disciplina-Reprodutibilidade2/
  Dados/
    ufc_data.csv                          dados brutos
  R_scripts/
    analises_e_graficos.R                 análise completa (gráfico, modelo,
                                          diagnóstico)
    teste.R                               testes de configuração do git/here
  modelos/
    m_t_sig_str_r1_genero.rds             objeto do modelo ajustado
    m_t_sig_str_r1_genero_resultados.txt  summary, IC 95% e testes dos resíduos
  ibagens/
    boxplot_sig_str_r1_genero.png         boxplot da diferença por sexo
    residuos_dharma_geral.png             diagnóstico geral dos resíduos
    residuos_dharma_genero.png            resíduos por sexo + teste de Levene
  Disciplina-Reprodutibilidade2.Rproj
  LICENSE
  README.txt


MÉTODOS
-------

A variável resposta pode ser negativa e tem caudas pesadas (há lutas com
diferenças extremas), então ela não segue uma distribuição normal. Por isso, a
diferença foi modelada em função do sexo com um modelo linear generalizado
com distribuição t de Student, usando o pacote glmmTMB:

  glmmTMB(sig_str_landed_r1_Diff ~ Gender, family = t_family(),
          data = ufc_data_beyong_r1)

Os pressupostos foram verificados com resíduos simulados (pacote DHARMa):

  - Uniformidade dos resíduos em cada sexo: Kolmogorov-Smirnov,
    p = 0,74 (F) e p = 0,79 (M).
  - Homogeneidade de variância entre os sexos: Levene, p = 0,49.


RESULTADOS
----------

  Termo                            Estimativa   IC 95%           p
  Intercepto (mulheres)                  6,24   4,06 a 8,43      < 0,001
  Efeito de homens (GenderMale)         -2,42   -4,68 a -0,16    0,036

Nas lutas femininas, o vencedor acerta em média ~6,2 golpes significativos a
mais que o perdedor no primeiro round. Nas lutas masculinas, essa vantagem é
~2,4 golpes menor (~3,8 golpes). Ou seja, a vantagem do vencedor no R1 é maior
entre as mulheres.

O boxplot da diferença por sexo está em ibagens/boxplot_sig_str_r1_genero.png.


COMO REPRODUZIR
---------------

1. Clone o repositório:
     git clone https://github.com/Luddysearom/Disciplina-Reprodutibilidade2.git

2. Abra o arquivo Disciplina-Reprodutibilidade2.Rproj no RStudio. Isso garante
   que o here::here() encontre a raiz do projeto.

3. Instale os pacotes necessários:
     install.packages(c("tidyverse", "here", "glmmTMB", "DHARMa"))

4. Rode o script R_scripts/analises_e_graficos.R. Ele lê os dados, gera o
   boxplot, ajusta o modelo e salva os resultados em modelos/ e as figuras em
   ibagens/.

O boxplot usa o argumento staplewidth, que exige ggplot2 >= 3.5.0.


LICENÇA
-------

Distribuído sob a licença MIT. Veja o arquivo LICENSE.
