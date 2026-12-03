# ME315-Credenciamento-PPGE



## Módulo Scimago — Processamento e análise de periódicos científicos

###ADENDO DE SUMA IMPORTANCIA:

Sobre o banco SQLite

O arquivo `ME315_projeto_SQLite_Final_Version.Rmd` utiliza, por padrão, o banco `scimago_2025_matematica_economia.sqlite`, criado durante o desenvolvimento do projeto.

Para executar o R Markdown em outro ambiente, é necessário disponibilizar previamente um banco SQLite com a tabela `sjr_ranking` ou reconstruí-lo a partir dos arquivos CSV originais.

A reconstrução pode ser realizada executando, nesta ordem, `criar_banco_sjr.R` e `importar_sjr_em_lote.R`. Os arquivos CSV devem manter o padrão de nomes esperado pelo script de importação e estar na pasta de trabalho ou em suas subpastas.

Após a importação, o R Markdown pode ser executado normalmente. Caso o banco SQLite tenha outro nome ou esteja em outro diretório, deve-se alterar a variável `banco` no primeiro chunk, mantendo os caminhos consistentes nos scripts de importação.

### Descrição

Esta parte do projeto tem como objetivo construir uma base de dados relacional em SQLite para armazenar, consultar e analisar informações de periódicos científicos disponibilizadas pelo **Scimago Journal Rank (SJR)**.

Foram considerados dados das **27 áreas científicas**, referentes aos anos de **2022 a 2025**, totalizando 108 combinações de área e ano.

O processamento foi dividido em dois arquivos principais:

**1. `importar_sjr_em_lote.R` — Limpeza e importação dos dados**

Script desenvolvido em R, responsável por:

- Localizar e ler os arquivos CSV do Scimago.
- Filtrar exclusivamente registros classificados como `Journal`.
- Tratar valores ausentes e converter os índices SJR para formato numérico.
- Preservar os identificadores dos periódicos, incluindo `Sourceid` e ISSN.
- Verificar duplicações dentro de cada combinação de área e ano.
- Importar os dados tratados para a tabela `sjr_ranking` do SQLite.

O R é utilizado para preparação e carregamento dos dados, enquanto as análises são realizadas em SQL.

**2. `ME315_projeto_SQLite_Final_Version.Rmd` — Análises e modelagem em SQLite**

Arquivo R Markdown que reúne as consultas SQL responsáveis por:

- Validar a integridade e a cobertura da base Scimago.
- Construir rankings dos periódicos por área científica e ano.
- Calcular os percentis a partir das posições dos periódicos nos rankings SJR.
- Identificar a maior pontuação alcançada por cada periódico entre 2022 e 2025.
- Criar as tabelas relacionais `periodicos`, `docentes`, `artigos` e `autorias`.
- Normalizar os ISSNs e estabelecer correspondências entre periódicos e seus identificadores.
- Realizar consultas com `JOIN`, verificações de chaves estrangeiras e testes de integridade.

### Metodologia de cálculo dos percentis

Os periódicos são classificados em ordem decrescente do índice SJR, separadamente para cada combinação de área científica e ano.

Para transformar essa classificação em uma pontuação entre 0 e 1, adotou-se a fórmula:

**Percentil = (N - r + 1) / N**

Onde:

- **N:** número total de periódicos com SJR disponível naquela área científica e naquele ano.
- **r:** posição do periódico no ranking, calculada com a função `RANK()` do SQLite.

**Exemplo:** considerando uma área com 1.000 periódicos, uma revista que ocupa a 100ª posição recebe:

**Percentil = (1000 - 100 + 1) / 1000 = 0,901**

Assim, o periódico recebe uma pontuação de 0,901, equivalente a 90,1% da escala utilizada.

A revista mais bem classificada recebe pontuação 1. Periódicos empatados na classificação recebem o mesmo valor, seguindo o comportamento da função `RANK()`.

Para cada periódico, considera-se posteriormente o maior percentil alcançado entre as diferentes áreas científicas e os anos de 2022 a 2025.

Essa fórmula representa uma convenção metodológica adotada pelo grupo, uma vez que o professor não especificou uma expressão matemática exata para o cálculo dos percentis.

### Modo de uso

**Pré-requisitos:** RStudio ou Posit Cloud, SQLite e os pacotes R `DBI`, `RSQLite`, `rmarkdown` e `knitr`.

1. Abra o projeto no RStudio ou Posit Cloud.
2. Instale os pacotes necessários, caso ainda não estejam disponíveis.
3. Para reconstruir a base, execute `criar_banco_sjr.R`, responsável por preparar a tabela inicial `sjr_ranking`.
4. Coloque os arquivos CSV do Scimago na pasta do projeto ou em suas subpastas.
5. Execute `importar_sjr_em_lote.R` para realizar a limpeza, filtragem e importação dos dados.
6. Abra `analise_scimago.Rmd`, configure o caminho do banco SQLite e execute os chunks na ordem apresentada.

**Para utilizar uma base já importada**, basta disponibilizar o arquivo SQLite completo no projeto e executar o R Markdown. Nesse caso, não é necessário executar novamente a importação.

O R Markdown está configurado para procurar o banco `scimago_2025_matematica_economia.sqlite`. Caso o arquivo possua outro nome ou localização, o caminho deve ser ajustado no primeiro chunk.

O script de importação substitui os registros existentes das combinações de ano e área reimportadas. Portanto, recomenda-se manter uma cópia de segurança do banco antes de executar novamente essa rotina.

### Resultados obtidos

Na base completa utilizada pelo grupo, foram registrados:

- 108 combinações de área científica e ano;
- 31.449 periódicos distintos;
- 52.537 associações entre periódicos e ISSNs;
- 31.448 periódicos com pelo menos um ISSN cadastrado;
- Nenhum ISSN associado a múltiplos periódicos na verificação realizada.

O módulo também disponibiliza as VIEWs `vw_sjr_percentis`, `vw_sjr_melhores` e `vw_issn_unicos`, utilizadas nas consultas de classificação e identificação dos periódicos.

**Observação:** a integração definitiva dessa base completa à aplicação Shiny não foi realizada nesta versão do projeto.



## Módulo Shiny — Sistema de Credenciamento Docente PPGE

### Descrição

Esta parte do projeto consiste no desenvolvimento de uma aplicação web utilizando **R Shiny e SQLite**, destinada à simulação e ao gerenciamento do processo de credenciamento de docentes do PPGE.

A aplicação oferece uma interface para o cadastro de candidatos, análise de publicações científicas, cálculo de pontuações com base em periódicos do Scimago Journal Rank (SJR) e acompanhamento das candidaturas pela comissão avaliadora.

O sistema foi desenvolvido no arquivo `app.R`, que reúne a interface gráfica, as regras de avaliação e as operações de armazenamento em SQLite.

### Funcionalidades implementadas

A aplicação está organizada em três áreas principais.

**1. Nova Candidatura**

Permite ao docente realizar uma solicitação de credenciamento por meio de quatro etapas:

- **Identificação:** preenchimento do nome, e-mail, ano da solicitação e link do Currículo Lattes.
- **Ampliação do período de avaliação:** indicação de condições relacionadas à parentalidade, deficiência, cuidados especiais e licenças médicas.
- **Seleção de artigos:** importação de publicações por meio de um arquivo XML do Lattes ou inclusão manual de artigos.
- **Revisão e envio:** conferência das informações e confirmação da candidatura.

O sistema procura identificar artigos completos publicados em periódicos, verifica a participação do titular entre os autores e seleciona até quatro publicações elegíveis.

**2. Acompanhamento de Candidatura**

Permite consultar uma candidatura cadastrada por meio do protocolo ou e-mail informado.

A interface apresenta:

- Dados da candidatura e período de avaliação.
- Quantidade de artigos computados.
- Pontuação total obtida.
- Resultado da avaliação.
- Detalhamento das pontuações individuais das publicações.

**3. Área Docente e Comissão**

Área com acesso por senha demonstrativa, destinada à consulta das candidaturas e ao planejamento de publicações científicas.

Contém duas funcionalidades principais:

- **Candidatos Inscritos:** apresenta os candidatos cadastrados, suas pontuações e os resultados de avaliação.
- **Onde Publicar?:** permite selecionar áreas temáticas e comparar periódicos conforme os percentis disponíveis na base demonstrativa SJR.

O módulo de planejamento também permite salvar e consultar sugestões de periódicos para artigos que o docente pretende publicar.

### Regras de avaliação implementadas

A aplicação considera, como regra geral, publicações realizadas nos quatro anos anteriores ao ano da solicitação.

O período pode ser ampliado conforme as condições informadas pelo candidato.

Para o cálculo da pontuação, são considerados até quatro artigos elegíveis, respeitando o valor mínimo individual de 0,25.

A pontuação total é calculada pela soma das notas dos artigos selecionados:

**Pontuação total = soma das pontuações dos até 4 melhores artigos elegíveis.**

O critério de aprovação implementado é:

**Pontuação total ≥ 1,25.**

Na versão demonstrativa, a pontuação individual é obtida a partir do ISSN do periódico e dos registros SJR disponíveis no banco do aplicativo.

O código procura inicialmente a classificação correspondente ao ano da publicação. Caso não encontre, utiliza o ano disponível mais próximo.

**Observação metodológica:** esse procedimento difere da regra do módulo Scimago completo, que considera o maior percentil do periódico entre todas as áreas e os quatro anos de referência. Portanto, os resultados da aplicação devem ser interpretados como uma demonstração do funcionamento do sistema.

### Banco de dados SQLite

O aplicativo utiliza o banco de dados:

`ppge_credenciamento_v6.sqlite`

Esse arquivo é criado automaticamente na primeira execução, quando necessário.

As principais tabelas utilizadas são:

- `periodicos_sjr`: armazena informações demonstrativas dos periódicos e suas classificações.
- `lattes_repositorio`: armazena registros demonstrativos de produções acadêmicas.
- `participantes`: registra informações sobre os candidatos.
- `producoes`: armazena os artigos associados às candidaturas.
- `planejamento_docente`: registra as sugestões de periódicos salvas na área docente.

O banco é inicializado com um conjunto reduzido de dados demonstrativos, permitindo testar as funcionalidades sem depender da base Scimago completa.

### Modo de uso

**Pré-requisitos:** RStudio ou Posit Cloud e os pacotes R `shiny`, `bslib`, `DBI`, `RSQLite`, `dplyr`, `DT`, `bsicons` e `xml2`.

**Instalação dos pacotes:**

```r
install.packages(c(
  "shiny",
  "bslib",
  "DBI",
  "RSQLite",
  "dplyr",
  "DT",
  "bsicons",
  "xml2"
))
```

**Execução:**

1. Abra um projeto no RStudio ou Posit Cloud.
2. Coloque o arquivo `app.R` na pasta principal do projeto.
3. Instale os pacotes necessários.
4. Certifique-se de que `library(shiny)` está incluído no início do arquivo.
5. Execute o comando:

```r
shiny::runApp(".")
```

6. Utilize as abas da aplicação para testar as funcionalidades disponíveis.

Na primeira execução, o sistema inicializa automaticamente seu banco SQLite demonstrativo.

### Testando o aplicativo

Para testar o módulo de candidatura:

1. Acesse a aba **Nova Candidatura**.
2. Utilize um dos perfis demonstrativos ou preencha os dados manualmente.
3. Informe as condições de ampliação do período, caso aplicáveis.
4. Na seleção de artigos, envie um XML do Currículo Lattes ou cadastre publicações manualmente.
5. Revise os dados e confirme a submissão.
6. Utilize o protocolo gerado para consultar o resultado na aba **Acompanhar Candidatura**.

A importação automatizada exige um arquivo XML exportado do Currículo Lattes. O fornecimento apenas do link público não realiza a extração das publicações.

Para testar a área da comissão, acesse **Área Docente & Comissão** e utilize a senha demonstrativa indicada na própria interface.

### Limitações da versão apresentada

A aplicação utiliza um conjunto de dados demonstrativos e não está diretamente integrada à base completa do Scimago desenvolvida no módulo SQLite.

Os dois módulos foram disponibilizados no mesmo repositório para documentar tanto o processamento dos dados científicos quanto a implementação da interface web.

A autenticação apresentada possui finalidade demonstrativa e não deve ser utilizada para proteger informações institucionais reais.

Além disso, o armazenamento local em SQLite no ambiente de hospedagem pode não garantir a persistência dos registros após reinicializações do aplicativo.

O sistema constitui, portanto, um **protótipo acadêmico de credenciamento docente**, com funcionalidades de cadastro, avaliação, consulta e planejamento de publicações científicas.

