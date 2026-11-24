
# Pacote tjsp

## Baixando e lendo decisões de primeiro e segundo grau.

O objetivo deste pacote é disponibilizar ferramentas a acadêmicos,
jornalistas e organizações não governamentais para coletar e organizar
decisões judiciais de primeira e de segunda instância do Tribunal de
Justiça de São Paulo.

## Instalação

Este pacote não será incluído no cran. Você deverá fazer uso da versão
em desenvolvimento. Há pelo menos duas razões para não incluir no cran:

1 - Pacotes para web scraping estão em constante desenvolvimento.
Pǻginas web são repentinamente alteradas ou mesmo inteiramente
substituídas, o que pode obrigar o desenvolvedor a reescrever o pacote
do zero;

2 - Os usuários do pacote serão em sua maioria brasileiros, e mesmo que
não lusófonos venham a utilizá-lo, a familiaridade com a lingua
portuguesa e com o direito brasileiro é indispensável;

Portanto, instale versão em desenvolvimento:
[GitHub](https://github.com/) com:

``` r
install.packages("remotes")
remotes::install_github("jjesusfilho/tjsp")
```

## Utilização

As funções do pacote podem ser agrupadas em três. Um grupo de funções
que inicia com o verbo baixar, as quais baixam para um diretório
indicado pelo usuário, as decisões de primeira e de segunda instância em
formato html.

O segundo grupo inicia com o verbo ler, as quais leem as informações
contidas nos htmls e as dispôem numa tabela. Todas as funções de leitura
são paralelizadas, de modo que o tempo de leitura dependerá da
configuração de sua máquina.

O terceiro grupo é formado por funções auxiliares no trabalho de
transformação dos dados lidos pelo grupo anterior.

Há quatro siglas que você deve tomar com conta antes de baixar os dados
processuais. A sigla `cjpg` significa consulta de julgados de primeiro
grau, ela basicamente baixa dados do [banco de
sentenças](http://esaj.tjsp.jus.br/cjpg/). A sigla `cjsg` signfica
consulta consulta de julgados de segundo grau e baixa os [julgados de
segundo grau](https://esaj.tjsp.jus.br/cjsg/consultaCompleta.do). A
sigla `cpopg` significa consulta processual de primeiro grau e baixa a
[consulta processual de primeiro
grau](https://esaj.tjsp.jus.br/cpopg/open.do). Por fim, a sigla `cposg`
significa consulta processual de segundo grau e baixa a [consulta
processual de segundo grau](https://esaj.tjsp.jus.br/cposg/open.do).

### Baixando jurisprudência

As decisões de segunda instância podem ser consultadas livremente por
meio da [página jurisprudência do
TJSP](https://esaj.tjsp.jus.br/cjsg/consultaCompleta.do?f=1). Por
exemplo, para realizar uma busca livre sobre o tema feminicídio, faça o
seguinte:

``` r
library(tjsp)
dir.create("feminicidio")
tjsp_baixar_cjsg(livre="feminicídio", diretorio="feminicidio")
```

Ela baixará no diretório indicado ou no atual, os htmls com os metadados
das decisões. Atenção, faça a busca no TJ antes para verificar quantas
páginas serão baixadas. A depender do tema, esse processo pode tomar
horas.

Depois disso, você pode pedir para ler tais decisões:

``` r
tabela <- tjsp_ler_cjsg(diretorio = "feminicidio")
```

### Baixando sentenças de primeiro grau (CJPG)

**Autentique-se antes de baixar do CJPG.** O CJPG só exibe parte das decisões a usuários autenticados. Em 23/11/2026, a busca pelos assuntos de crimes contra a ordem tributária com decisões de 2023 devolveu 2.051 decisões com login e 1.619 sem login, cerca de 20% a menos.

O login de `tjsp_autenticar()` vale para o portal do e-SAJ, mas não chega sozinho ao CJPG, que precisa do seu próprio tíquete do servidor de autenticação (CAS). A função `tjsp_baixar_cjpg()` pede esse tíquete automaticamente quando há login e avisa quando a sessão está anônima:

```r
tjsp_autenticar(metodo = "certificado")
dir.create("cjpg")
tjsp_baixar_cjpg(assunto = 3614, inicio = "01/01/2023", fim = "31/12/2023", diretorio = "cjpg")
tabela <- tjsp_ler_cjpg(diretorio = "cjpg")
```

Para outras consultas (cjsg, cpopg, cposg), o tíquete pode ser pedido com `tjsp_autenticar_servico("cpopg")`, por exemplo.

Dois cuidados:

- Não confie no texto "Identificar-se" da página para saber se está logado: a identificação é montada por um script à parte, e o HTML traz esse texto mesmo com login. Compare o total de resultados com o da mesma busca no navegador logado.
- Respostas vazias são comuns no CJPG ("nenhum resultado" depois de cerca de 30 segundos, ou página sem decisões). A função repete a busca e cada página com pausas crescentes (argumentos `tentativas` e `pausa`), não grava página vazia e devolve as páginas que faltaram, para baixá-las de novo com `paginas`. Com login, cada busca leva de 5 a 10 segundos.

### Baixando informações detalhadas dos processos

O passo seguinte é realizar a busca e baixar os htmls dos processos
individualmente considerados.

Para baixar informações processuais o ESAJ exige autenticação em duas
etapas,i.e., além de usuário e senha, você tem de ter o pacote tjsp a
obter um token enviado para seu email.

No momento, é possível obter o token do gmail e do outlook (personal e
business). Para tanto, você deve seguir as instruções dos pacotes
[gmailr](https://github.com/r-lib/gmailr) ou do pacote
[Microsoft365R](https://github.com/Azure/Microsoft365R) para autorizar o
acesso automático ao seu email e extração do token.

Feito isso, basta você chamar a função `tjsp_autencticar`:

``` r
tjsp_autenticar(username = "seu_cpf",password = "sua_senha", email_provider= "gmail") ## ou outlook.
```

Alternativamente, se você possui certificado digital A1 (arquivo `.pfx`
ou `.p12`), pode autenticar diretamente com ele, sem precisar do token
por email:

``` r
tjsp_autenticar(metodo = "certificado", certificado = "caminho/do/certificado.pfx")
```

A senha do certificado pode ser informada no argumento
`senha_certificado`, na variável de ambiente `SENHACERTIFICADO`, ou será
solicitada interativamente.

Para não precisar informar o caminho do certificado em toda sessão, você
pode instalá-lo uma única vez em um diretório padrão do sistema (via
[rappdirs](https://github.com/r-lib/rappdirs), que funciona tanto em Mac
quanto em Linux e Windows):

``` r
tjsp_instalar_certificado("caminho/do/certificado.pfx")
```

Essa função copia o certificado para o diretório de dados padrão da
aplicação (por exemplo, `~/Library/Application Support/tjsp` no Mac,
`~/.local/share/tjsp` no Linux ou `%APPDATA%\tjsp` no Windows) e
registra esse caminho na variável de ambiente `CERTIFICADOTJSP` no seu
`.Renviron`. A partir da próxima sessão do R, basta chamar:

``` r
tjsp_autenticar(metodo = "certificado")
```

sem precisar informar `certificado` novamente.

Depois disso, basta seguir com o download dos dados.

``` r
tjsp_baixar_cposg(tabela$processo)
```

### Consultando pela API mobile do TJSP (api.tjsp.jus.br)

Além da raspagem do e-SAJ web, o pacote também consulta diretamente a
API REST que o app **TJSP Mobile** consome
(`https://api.tjsp.jus.br/processo`, o mesmo backend `cpopgmobile` do
e-SAJ). As funções `tjsp_api_*` cobrem dois níveis de acesso:

- **Busca pública**, sem login e sem captcha, por número, CPF/CNPJ de
  parte, nome de parte/advogado, OAB, precatório ou CDA:

``` r
tjsp_api_buscar_processo("0416873-22.1998.8.26.0053")
tjsp_api_buscar_documento("00000000000191")
tjsp_api_buscar_nome("Fulano de Tal", tipo = "advogado")
tjsp_api_buscar_oab("123456", "SP")
```

- **Detalhes autenticados** (partes, movimentação, pasta digital),
  liberados apenas nos processos em que o usuário logado está habilitado
  nos autos. A autenticação é mais simples que a do e-SAJ web: só CPF e
  senha, **sem token por email** (as mesmas variáveis
  `LOGINADV`/`PASSWORDADV`, ou os argumentos `cpf`/`senha`). Esta API
  **não aceita certificado digital A1** – o contrato de `sajcas/login`
  só aceita usuário e senha.

``` r
tjsp_api_autenticar(cpf = "seu_cpf", senha = "sua_senha")

tjsp_api_dados_basicos("0416873-22.1998.8.26.0053")
tjsp_api_partes("0416873-22.1998.8.26.0053")
tjsp_api_movimentacao("0416873-22.1998.8.26.0053")
```

Para peças e volumes da pasta digital, liste ou baixe diretamente como
PDF (as páginas são baixadas individualmente e juntadas com `qpdf`):

``` r
tjsp_api_pasta_digital("0416873-22.1998.8.26.0053")
tjsp_api_baixar_documento_por_titulo("0416873-22.1998.8.26.0053", "petição", "inicial.pdf")
tjsp_api_baixar_pasta_digital("0416873-22.1998.8.26.0053", diretorio = "pasta_digital")
```

### Lendo os processos de segunda instância.

A leitura dos processos de segunda instância se dá em três etapas.
Primeiramente, lemos os metadados:

``` r
dados <- tjsp_ler_dados_cposg(diretorio = ".")
```

Em seguida, lemos as informações acerca das partes dos processos:

``` r
partes <- tjsp_ler_partes(diretorio = ".")
```

Ao final passamos para a leitura do andamento dos processos.

``` r
andamento <- tjsp_ler_movimentacao(diretorio = ".")
```

Eventualmente, você não está interessada em ler todo o andamento, mas
somente a data da entrada do processo em segunda instância para mais
tarde calcular o tempo entre a entrada e a decisão. Há uma função para
isso:

``` r
entrada <- tjsp_ler_entrada(diretorio = ".")
```

Por fim, você pode ler o dispositivo da decisão:

``` r
decisao <- tjsp_ler_dispositivo(diretorio = ".")
```

### Baixando decisões de primeiro grau

As decisões de primeiro grau obedecem a mesma lógica das decisões de
segundo grau com algumas diferenças. Verifique a ajuda para entender
como operam.

## Aviso legal (Disclaimer)

O pacote tjsp não mantêm nem atualiza os dados do TJSP/ESAJ, não altera
nem transforma os dados durante a coleta. Algumas funções, tais como
classificar_recurso, classificar_sentença, numero e votacao criam novas
variáveis a partir das existentes e devem ser usadas por conta e risco
de quem utiliza o pacote. Elas não estão isentas de erro e seus
resultados devem ser validados. O autor do pacote não assume qualquer
responsabilidade sobre o seu uso e resultados.

## Considerações éticas

1 - Este pacote foi criado por colaboradores voluntários. Você também é
convidado a contribuir. Se encontrar uma falha, não hesite em criar um
“issue”, mas também procure fazer um esforço para corrigir você mesma(o)
o erro e dar um “pull request”;

2 - O pacote é destinado principalmente ao público acadêmico,
jornalistas e membros de organizações sem fins econômicos.

3 - Use o pacote com parcimônia. Não bombardeie a página do TJSP, pois a
navegação de milhares de usuários poderá ser afetada. Você realmente
precisa baixar tantas decisões? Precisa ser durante o dia, não pode ser
à noite? Propositalmente, não incluímos opções de requisições
assincrônicas ou paralelas.

4 - Todas as funções de requisição possuem um argumento opcional chamado
“usuario”. Ele pode ser usado para você identificar-se ao provedor do
serviço, fornecendo o seu contato. Essa tem sido uma prática considerada
ética por web scrapers.

6 - Idealmente, o TJSP deveria disponibilizar uma Web API ou no mínimo
um web service para facilitar o acesso a grandes volumes de decisões via
comunicação máquina-máquina. Isso não custa tanto e não estaríamos
criando esse raspador, como seguramente há muitos outros especialmente
privados trabalhando nesse momento para fins comerciais. No entanto, o
TJSP não proíbe expressamente o uso de raspadores, você pode conferir o
que estou dizendo acessando o robots.txt do TJSP. Isso porém não quer
dizer que seu IP não será bloqueado caso você decida reduzir o tempo
entre requisições.

7 - Use os dados baixados para agregar valor, como por exemplo, para
realizar análises ou publicar papers, fazer inferências, elaborar
recomendações aos poderes públicos etc. Baixar esses dados para
reproduzi-los em sua página web é tirar proveito do trabalho alheio,
mesmo sendo esses dados públicos.
